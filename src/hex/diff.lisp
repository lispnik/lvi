;;;; hex/diff.lisp — comparing two files in the hex view
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :hexdiff lines two buffers up. The comparison is a list of segments, each
;;;; a run of bytes in one buffer and the run it corresponds to in the other:
;;;; the same in both, changed, or present in only one (the other run is then
;;;; empty). So bytes inserted in one file do not make everything after them
;;;; differ: the comparison finds where the files agree again and carries on.
;;;;
;;;; It walks both files together. Where they stop agreeing it looks ahead in
;;;; both, in windows that grow, for the nearest place where a few bytes of one
;;;; occur in the other, and checks that they go on agreeing from there. If
;;;; nothing is found within the largest window, that much of both is called
;;;; changed and the walk goes on.

(in-package #:lvi)

(defstruct (dseg (:constructor make-dseg (a b alen blen same)))
  a b alen blen same)

(defstruct hexdiff
  a b                 ; the two buffers
  text-a text-b       ; the ropes SEGMENTS was computed for
  (segments #()))

;;; A segment seen from one side: the A side, or the other.
(declaim (inline seg-start seg-length seg-other-start seg-other-length))
(defun seg-start (seg a-side) (if a-side (dseg-a seg) (dseg-b seg)))
(defun seg-length (seg a-side) (if a-side (dseg-alen seg) (dseg-blen seg)))
(defun seg-other-start (seg a-side) (if a-side (dseg-b seg) (dseg-a seg)))
(defun seg-other-length (seg a-side) (if a-side (dseg-blen seg) (dseg-alen seg)))

(defparameter +diff-gram+ 7 "Bytes that must match for a place to be tried as where two files agree again.")
(defparameter +diff-confirm+ 16 "Bytes that must then match for it to be taken.")
(defparameter *diff-windows* '(256 4096 65536) "How far ahead to look, in turn.")
(defparameter *diff-max-segments* 200000)

(defun common-run (sa ia sb ib)
  "How many characters strings SA from IA and SB from IB have in common."
  (declare (type text sa sb) (type fixnum ia ib) (optimize speed))
  (let ((n (min (- (length sa) ia) (- (length sb) ib))))
    (declare (type fixnum n))
    (dotimes (k n n)
      (unless (char= (schar sa (+ ia k)) (schar sb (+ ib k)))
        (return k)))))

(defvar *diff-compared* 0 "Bytes compared so far; the tests watch it.")

(defun rope-common-run (ra i ea rb j eb)
  "How many characters RA from I (up to EA) and RB from J (up to EB) have in common."
  (let ((n 0))
    (loop
      (let ((len (min 65536 (- ea i n) (- eb j n))))
        (when (<= len 0) (return n))
        (let* ((sa (rope-substring ra (+ i n) (+ i n len)))
               (sb (rope-substring rb (+ j n) (+ j n len)))
               (k (common-run sa 0 sb 0)))
          (incf *diff-compared* len)
          (incf n k)
          (when (< k len) (return n)))))))

(defun range-common-suffix (ra i ea rb j eb)
  "How many characters the ranges [I,EA) of RA and [J,EB) of RB have in common at their ends."
  (let ((n 0))
    (loop
      (let ((len (min 65536 (- ea i n) (- eb j n))))
        (when (<= len 0) (return n))
        (let* ((sa (rope-substring ra (- ea n len) (- ea n)))
               (sb (rope-substring rb (- eb n len) (- eb n)))
               (m (mismatch sa sb :from-end t))
               (k (if m (- len m) len)))
          (incf *diff-compared* len)
          (incf n k)
          (when (< k len) (return n)))))))

(defun gram-key (s i)
  "The +DIFF-GRAM+ byte characters of S at I as one integer."
  (declare (type text s) (type fixnum i) (optimize speed))
  (let ((key 0))
    (declare (type (unsigned-byte 56) key))
    (dotimes (k 7 key)
      (setf key (logior (ldb (byte 56 0) (ash key 8)) (logand (char-code (schar s (+ i k))) #xFF))))))

(defun diff-resync (ra i ea rb j eb)
  "After a mismatch at I in RA and J in RB: (values da db), how far to skip in
each to where they agree again, or NIL."
  (dolist (window *diff-windows*)
    (let* ((sa (rope-substring ra i (min ea (+ i window +diff-confirm+))))
           (sb (rope-substring rb j (min eb (+ j window +diff-confirm+))))
           (table (make-hash-table))
           (best nil) (best-da 0) (best-db 0))
      (loop for db from (- (min window (length sb)) +diff-gram+) downto 0
            do (when (<= (+ db +diff-gram+) (length sb))
                 (setf (gethash (gram-key sb db) table) db)))
      (loop for da from 0 to (- (min window (length sa)) +diff-gram+)
            while (or (null best) (< da best))
            do (let ((db (gethash (gram-key sa da) table)))
                 (when (and db (or (null best) (< (+ da db) best)) (plusp (+ da db)))
                   ;; It must go on agreeing: for a while, or to the end of either.
                   (let ((run (common-run sa da sb db)))
                     (when (or (>= run +diff-confirm+)
                               (and (= (+ i da run) ea) (= (+ da run) (length sa)))
                               (and (= (+ j db run) eb) (= (+ db run) (length sb))))
                       (setf best (+ da db) best-da da best-db db))))))
      (when best (return (values best-da best-db)))
      (when (and (>= (+ i window) ea) (>= (+ j window) eb)) (return nil)))))

(defun segment-adder (segs)
  "A function that appends a segment to the vector SEGS, joining it to the last if they are the same kind."
  (lambda (a b alen blen same)
    (when (or (plusp alen) (plusp blen))
      (let ((last (and (plusp (length segs)) (aref segs (1- (length segs))))))
        (if (and last (eq (and same t) (and (dseg-same last) t)))
            (setf (dseg-alen last) (+ (dseg-alen last) alen)
                  (dseg-blen last) (+ (dseg-blen last) blen))
            (vector-push-extend (make-dseg a b alen blen (and same t)) segs))))))

(defun diff-range (ra i ea rb j eb add &optional (limit *diff-max-segments*))
  "Line up [I,EA) of RA with [J,EB) of RB, calling ADD with each segment."
  (let* ((suffix (if (and (zerop i) (zerop j) (= ea (rope-chars ra)) (= eb (rope-chars rb)))
                     ;; Whole ropes: leaves they share are not read.
                     (rope-common-suffix ra rb)
                     (range-common-suffix ra i ea rb j eb)))
         (ea (- ea suffix)) (eb (- eb suffix))
         (largest (first (last *diff-windows*)))
         (made 0))
    (loop
      (let ((run (rope-common-run ra i ea rb j eb)))
        (funcall add i j run run t)
        (incf i run)
        (incf j run))
      (cond ((and (= i ea) (= j eb)) (return))
            ((or (= i ea) (= j eb) (>= (incf made) limit))
             (funcall add i j (- ea i) (- eb j) nil)
             (return))
            (t
             (multiple-value-bind (da db) (diff-resync ra i ea rb j eb)
               (unless da
                 (setf da (min largest (- ea i)) db (min largest (- eb j))))
               (funcall add i j da db nil)
               (incf i da)
               (incf j db)))))
    (funcall add ea eb suffix suffix t)))

(defun diff-ropes (ra rb)
  "The segments that line up byte ropes RA and RB, as a vector."
  (let ((segs (make-array 16 :adjustable t :fill-pointer 0)))
    (diff-range ra 0 (rope-chars ra) rb 0 (rope-chars rb) (segment-adder segs))
    (coerce segs 'simple-vector)))

(defun diff-update (segs a-side old new other)
  "SEGS line up OLD, on the A side or not, with OTHER. Return the segments for
NEW, which is OLD after an edit: what lies wholly before and after the edit is
kept, and only the part between is compared again."
  (let ((p (rope-mismatch old new)))
    (when (null p) (return-from diff-update segs))
    (let* ((old-length (rope-chars old)) (new-length (rope-chars new))
           (delta (- new-length old-length))
           (s (min (rope-common-suffix old new) (- (min old-length new-length) p)))
           (tail (- old-length s))          ; where the unchanged end begins, in OLD
           (n (length segs))
           ;; Segments [0,k1) end at or before the edit; [k2,n) begin at or after its end.
           (k1 (or (position-if-not (lambda (seg)
                                      (let ((start (seg-start seg a-side)) (len (seg-length seg a-side)))
                                        (and (<= (+ start len) p) (or (plusp len) (< start p)))))
                                    segs)
                   n))
           (k2 (max k1 (let ((k n))
                         (loop while (and (> k k1)
                                          (let* ((seg (svref segs (1- k)))
                                                 (start (seg-start seg a-side)))
                                            (and (>= start tail)
                                                 (or (plusp (seg-length seg a-side)) (> start tail)))))
                               do (decf k))
                         k)))
           (out (make-array (+ n 8) :adjustable t :fill-pointer 0))
           (add (segment-adder out)))
      (flet ((end-of (k side)            ; where segment K-1 ends: where the middle begins
               (if (zerop k)
                   0
                   (let ((seg (svref segs (1- k))))
                     (+ (seg-start seg side) (seg-length seg side)))))
             (start-of (k side whole)    ; where segment K begins: where the middle ends
               (if (= k n) whole (seg-start (svref segs k) side)))
             (put (x y xlen ylen same)   ; X is this side's offset, Y the other's
               (if a-side
                   (funcall add x y xlen ylen same)
                   (funcall add y x ylen xlen same))))
        (loop for k below k1
              for seg = (svref segs k)
              do (funcall add (dseg-a seg) (dseg-b seg) (dseg-alen seg) (dseg-blen seg) (dseg-same seg)))
        (let ((x0 (end-of k1 a-side)) (y0 (end-of k1 (not a-side)))
              (x1 (start-of k2 a-side old-length))
              (y1 (start-of k2 (not a-side) (rope-chars other)))
              (after nil))
          ;; A matching run that the edit falls inside still matches up to the
          ;; edit, and again from where the edit ends.
          (when (< k1 k2)
            (let ((first (svref segs k1)) (last (svref segs (1- k2))))
              (when (and (dseg-same first) (< (seg-start first a-side) p))
                (let ((kept (- p (seg-start first a-side))))
                  (put x0 y0 kept kept t)
                  (incf x0 kept)
                  (incf y0 kept)))
              (when (and (dseg-same last) (> (+ (seg-start last a-side) (seg-length last a-side)) tail))
                (let ((kept (- (+ (seg-start last a-side) (seg-length last a-side)) (max tail x0))))
                  (when (plusp kept)
                    (decf x1 kept)
                    (decf y1 kept)
                    (setf after kept))))))
          (if a-side
              (diff-range new x0 (+ x1 delta) other y0 y1 add)
              (diff-range other y0 y1 new x0 (+ x1 delta) add))
          (when after (put (+ x1 delta) y1 after after t)))
        (loop for k from k2 below n
              for seg = (svref segs k)
              do (funcall add
                          (+ (dseg-a seg) (if a-side delta 0))
                          (+ (dseg-b seg) (if a-side 0 delta))
                          (dseg-alen seg) (dseg-blen seg) (dseg-same seg))))
      (coerce out 'simple-vector))))

;;; The comparison a buffer is in

(defun hex-diff-segments (b)
  "(values segments a-side-p) for buffer B if it is being compared, brought up
to date with both buffers' bytes."
  (let ((d (buffer-hex-diff b)))
    (when d
      (let ((ta (buffer-text (hexdiff-a d))) (tb (buffer-text (hexdiff-b d)))
            (oa (hexdiff-text-a d)) (ob (hexdiff-text-b d)))
        (cond ((and (eq ta oa) (eq tb ob)))
              ((or (null oa) (null ob))
               (setf (hexdiff-segments d) (diff-ropes ta tb)))
              (t
               ;; Edited since: only the part around each edit is compared again.
               (unless (eq ta oa)
                 (setf (hexdiff-segments d) (diff-update (hexdiff-segments d) t oa ta ob)))
               (unless (eq tb ob)
                 (setf (hexdiff-segments d) (diff-update (hexdiff-segments d) nil ob tb ta)))))
        (setf (hexdiff-text-a d) ta
              (hexdiff-text-b d) tb))
      (values (hexdiff-segments d) (eq b (hexdiff-a d))))))

(defun seg-index-at (segs a-side offset)
  "Index of the last segment that starts at or before OFFSET on this side."
  (let ((lo 0) (hi (length segs)))
    (loop while (< lo hi) do
      (let ((mid (floor (+ lo hi) 2)))
        (if (<= (seg-start (svref segs mid) a-side) offset)
            (setf lo (1+ mid))
            (setf hi mid))))
    (max 0 (1- lo))))

(defun hex-diff-row (b start end)
  "A bit for each byte of [START,END) of B: 1 if it differs from the buffer B is
compared with. NIL if B is not being compared."
  (multiple-value-bind (segs a-side) (hex-diff-segments b)
    (when (and segs (< start end))
      (let ((bits (make-array (- end start) :element-type 'bit :initial-element 0)))
        (when (plusp (length segs))
          (loop for k from (seg-index-at segs a-side start) below (length segs)
                for seg = (svref segs k)
                for s = (seg-start seg a-side)
                while (< s end)
                do (unless (dseg-same seg)
                     (loop for o from (max s start) below (min end (+ s (seg-length seg a-side)))
                           do (setf (sbit bits (- o start)) 1)))))
        bits))))

(defun hex-diff-other-offset (b offset)
  "The offset in the buffer B is compared with that corresponds to OFFSET in B."
  (multiple-value-bind (segs a-side) (hex-diff-segments b)
    (if (or (null segs) (zerop (length segs)))
        offset
        (let* ((seg (svref segs (seg-index-at segs a-side offset)))
               (into (- offset (seg-start seg a-side))))
          (+ (seg-other-start seg a-side)
             (if (dseg-same seg)
                 into
                 (max 0 (min into (1- (seg-other-length seg a-side))))))))))

(defun hex-sync-peer (ed)
  "Keep the window on the buffer being compared at the corresponding place, on the same row."
  (let* ((b (editor-buffer ed))
         (peer (and (hex-buffer-p b) (buffer-hex-peer b))))
    (when peer
      (let ((w (find peer (other-windows ed) :key #'win-buffer)))
        (when w
          (let* ((geo (hex-geometry ed))
                 (cols (hexgeo-cols geo))
                 (off (cursor-offset ed))
                 (other (min (hex-diff-other-offset b off) (buffer-length peer)))
                 (shift (mod (- cols (mod (buffer-hex-origin peer) cols)) cols))
                 (row (floor (+ other shift) cols))
                 (screen-row (- (hex-row-of geo off) (window-top ed))))
            (multiple-value-bind (l c) (offset-pos peer other)
              (setf (win-line w) l
                    (win-col w) c
                    (win-top w) (max 0 (- row screen-row))))))))))

(defun hex-diff-or-error (ed)
  (let ((b (require-hex ed)))
    (unless (buffer-hex-diff b) (vi-error "Not comparing: use :hexdiff FILE"))
    b))

(defhex hex-next-difference ("]c") (ed count)
  "To the next place where the two files of :hexdiff differ."
  (let* ((b (hex-diff-or-error ed)) (off (cursor-offset ed)))
    (multiple-value-bind (segs a-side) (hex-diff-segments b)
      (dotimes (i (or count 1))
        (let ((next (find-if (lambda (seg)
                               (and (not (dseg-same seg)) (> (seg-start seg a-side) off)))
                             segs :start (if (plusp (length segs)) (seg-index-at segs a-side off) 0))))
          (unless next (vi-error "No more differences"))
          (setf off (seg-start next a-side)))))
    (set-jump-mark ed)
    (hex-goto ed off)))

(defhex hex-previous-difference ("[c") (ed count)
  "To the previous place where the two files of :hexdiff differ."
  (let* ((b (hex-diff-or-error ed)) (off (cursor-offset ed)))
    (multiple-value-bind (segs a-side) (hex-diff-segments b)
      (dotimes (i (or count 1))
        (let ((previous (find-if (lambda (seg)
                                   (and (not (dseg-same seg)) (< (seg-start seg a-side) off)
                                        ;; Not the difference the cursor is inside.
                                        (<= (+ (seg-start seg a-side) (seg-length seg a-side)) off)))
                                 segs :from-end t)))
          (unless previous
            ;; From inside a difference, its own start is the previous place.
            (setf previous (find-if (lambda (seg)
                                      (and (not (dseg-same seg)) (< (seg-start seg a-side) off)))
                                    segs :from-end t)))
          (unless previous (vi-error "No earlier differences"))
          (setf off (seg-start previous a-side)))))
    (set-jump-mark ed)
    (hex-goto ed off)))

(defun hex-diff-summary (b)
  "Text counting the differences between B and the buffer it is compared with."
  (multiple-value-bind (segs a-side) (hex-diff-segments b)
    (let ((changed 0) (here 0) (there 0) (places 0))
      (loop for seg across segs
            unless (dseg-same seg)
              do (incf places)
                 (let ((mine (seg-length seg a-side)) (theirs (seg-other-length seg a-side)))
                   (cond ((zerop theirs) (incf here mine))
                         ((zerop mine) (incf there theirs))
                         (t (incf changed (max mine theirs))))))
      (if (zerop places)
          "The files are identical"
          (format nil "~D difference~:P: ~D byte~:P changed, ~D only here, ~D only in the other; ]c and [c move between them"
                  places changed here there)))))

(defun end-hex-diff (b)
  (let ((d (buffer-hex-diff b)))
    (when d
      (dolist (x (list (hexdiff-a d) (hexdiff-b d)))
        (setf (buffer-hex-diff x) nil (buffer-hex-peer x) nil)))))

(defex "hexdiff" (:complete :file :args "file" :range :none :bang t) (ed inv)
  "Hex view: compare the buffer with a file, in two windows side by side.
The files are lined up again after bytes that one has and the other lacks, so
only what differs is marked. ]c and [c go to the next and previous difference,
and the two windows stay on the same bytes. ! ends the comparison."
  (let* ((a (require-hex ed))
         (name (file-arg ed (exinv-args inv))))
    (when (exinv-bang inv)
      (end-hex-diff a)
      (return-from ex (set-message ed "No longer comparing")))
    (unless name (ex-error "Usage: hexdiff FILE (hexdiff! stops comparing)"))
    (end-hex-diff a)
    (split-window ed :side)
    (handler-case
        (progn (edit-file ed name)
               (when (eq (editor-buffer ed) a) (vi-error "That is this file"))
               (switch-buffer-mode ed t))
      (vi-error (e)
        (close-window ed)
        (error e)))
    (let* ((b (editor-buffer ed))
           (d (make-hexdiff :a a :b b)))
      (end-hex-diff b)
      (setf (buffer-hex-peer a) b
            (buffer-hex-peer b) a
            (buffer-hex-diff a) d
            (buffer-hex-diff b) d)
      (let* ((segs (handler-bind ((interrupted
                                    ;; Half a comparison would be finished, slowly, by the next redraw.
                                    (lambda (e) (declare (ignore e)) (end-hex-diff a))))
                     (hex-diff-segments b)))
             (first (find-if-not #'dseg-same segs)))
        (hex-goto ed (if first (dseg-b first) 0))
        (set-message ed "~A" (hex-diff-summary b)))
      (hex-sync-peer ed))))
