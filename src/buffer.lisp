;;;; buffer.lisp — buffer text, line/offset mapping, marks
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The buffer holds lines joined by #\Newline with no trailing newline, so
;;;; an empty buffer is one empty line and LINE-COUNT is newlines + 1. The final
;;;; newline of a file is added back on write.

(in-package #:lvi)

(defstruct (tracker (:constructor make-tracker (offset &optional left)))
  "An offset that moves with edits. Invalidated when its whole line is deleted.
A LEFT tracker stays put when text is inserted exactly at it."
  (offset 0 :type fixnum)
  (valid t)
  (left nil))

(defclass buffer ()
  ((text :initform +empty-rope+ :accessor buffer-text)
   (pathname :initform nil :initarg :pathname :accessor buffer-pathname)
   (saved-text :initform +empty-rope+ :accessor buffer-saved-text)
   (marks :initform (make-hash-table) :reader buffer-marks)
   (trackers :initform '() :accessor buffer-trackers)
   (tracker-sets :initform '() :accessor buffer-tracker-sets)
   (undo-list :initform '() :accessor buffer-undo-list)
   (redo-list :initform '() :accessor buffer-redo-list)
   (line-ending :initform :lf :accessor buffer-line-ending)
   (missing-eol :initform nil :accessor buffer-missing-eol)
   (binary :initform nil :accessor buffer-binary
           :documentation "True if the file had bytes that are not UTF-8 text; it is written back byte for byte.")
   (mtime :initform nil :accessor buffer-mtime)
   (hex :initform nil :accessor buffer-hex
        :documentation "True in byte mode: each character is one byte of the file (see byteview.lisp).")
   (hex-pane :initform :hex :accessor buffer-hex-pane :documentation ":hex or :text, where the cursor is.")
   (hex-nibble :initform 0 :accessor buffer-hex-nibble :documentation "1 while the second digit of a byte is awaited.")
   (hex-state :initform nil :accessor buffer-hex-state :documentation ":insert or :replace while bytes are typed.")
   (hex-anchor :initform nil :accessor buffer-hex-anchor :documentation "Offset where a hex selection began.")
   (hex-origin :initform 0 :accessor buffer-hex-origin :documentation "An offset that starts a row.")
   (hex-peer :initform nil :accessor buffer-hex-peer :documentation "The buffer this one is compared with.")
   (hex-diff :initform nil :accessor buffer-hex-diff
             :documentation "The comparison (hex/diff.lisp) this buffer and its peer are in.")
   (hex-bookmarks :initform '() :accessor buffer-hex-bookmarks :documentation "((name . tracker) ...)")
   (hex-search :initform nil :accessor buffer-hex-search :documentation "(pattern . forward) of the last search.")
   (hex-change-cache :initform nil :accessor buffer-hex-change-cache)
   (hex-highlight :initform nil :accessor buffer-hex-highlight
                  :documentation "(start . end) of bytes marked for a result being looked at.")
   (view-memo :initform (make-hash-table :test 'eq) :reader buffer-view-memo
              :documentation "Ropes already turned into the other view (see byteview.lisp).")
   (no-spill :initform nil :accessor buffer-no-spill
             :documentation "True once moving text to a scratch file has failed.")
   (sources :initform '() :accessor buffer-sources
            :documentation "The private file copies its file leaves read from (see filerope.lisp).")
   (kind :initform :file :accessor buffer-kind
         :documentation ":file, :repl, :list, :help, :history or :hexlist")
   (syntax-cache :initform nil :accessor buffer-syntax-cache)
   (number :initform nil :accessor buffer-number
           :documentation "Position in the editor's buffer list, once it is in it.")
   (lisp :initform nil :accessor buffer-lisp
         :documentation "Value of the 'lisp' option while this buffer is not current.")
   (swap-path :initform nil :accessor buffer-swap-path)
   (swap-root :initform nil :accessor buffer-swap-root)
   (swap-changes :initform 0 :accessor buffer-swap-changes)
   (seen-root :initform nil :accessor buffer-seen-root)
   (saved-cursor :initform nil :accessor buffer-saved-cursor)
   (cache-root :initform nil)
   (cache-line :initform -1)
   (cache-string :initform "")))

(defun make-buffer (&optional (string ""))
  (let ((b (make-instance 'buffer)))
    (set-buffer-string b string)
    b))

(defun set-buffer-string (b string)
  "Replace all text, clearing undo history and marks; the result counts as saved."
  (set-buffer-rope b (string-to-rope string)))

(defun set-buffer-rope (b r)
  (progn
    (setf (buffer-text b) r
          (buffer-saved-text b) r
          (buffer-undo-list b) '()
          (buffer-redo-list b) '()
          (buffer-trackers b) '()
          (buffer-tracker-sets b) '())
    (clrhash (buffer-marks b))
    (clrhash (buffer-view-memo b))
    b))

(defun buffer-modified-p (b)
  (and (eq (buffer-kind b) :file)
       (not (eq (buffer-text b) (buffer-saved-text b)))))

(defun mark-buffer-saved (b)
  (setf (buffer-saved-text b) (buffer-text b)))

(defun buffer-length (b) (rope-chars (buffer-text b)))
(defun line-count (b) (1+ (rope-lines (buffer-text b))))
(defun last-line (b) (rope-lines (buffer-text b)))
(defun line-start (b n) (rope-line-start (buffer-text b) n))

(defun line-end (b n)
  "Offset just past the last character of line N (its newline, or the buffer end)."
  (if (>= n (last-line b))
      (buffer-length b)
      (1- (line-start b (1+ n)))))

(defun line-text (b n)
  "Text of line N without its newline. Do not modify the result."
  (with-slots (text cache-root cache-line cache-string) b
    (if (and (eq cache-root text) (= cache-line n))
        cache-string
        (let ((s (rope-substring text (line-start b n) (line-end b n))))
          (setf cache-root text cache-line n cache-string s)
          s))))

(defun line-length (b n) (- (line-end b n) (line-start b n)))
(defun offset-line (b off) (rope-line-of (buffer-text b) off))
(defun pos-offset (b line col) (+ (line-start b line) col))

(defun offset-pos (b off)
  (let ((l (offset-line b off)))
    (values l (- off (line-start b l)))))

(defun buffer-substring (b start end) (rope-substring (buffer-text b) start end))
(defun buffer-string (b) (rope-string (buffer-text b)))
(defun buffer-char (b off) (rope-char (buffer-text b) off))

(defun lines-text (b l1 l2)
  "Lines L1..L2 inclusive joined by newlines."
  (buffer-substring b (line-start b l1) (line-end b l2)))

;;; Sequential line access

(defconstant +line-chunk+ 65536)

(defun map-lines (b fn start end)
  "Call FN with (line text) for lines START..END in order, reading the rope in
large chunks. Stops and returns the first non-NIL value FN returns. The lines
are those of the text when MAP-LINES was called, whatever FN does to the buffer."
  (let* ((r (buffer-text b))
         (total (rope-chars r))
         (end (min end (last-line b)))
         (line start))
    (when (> start end) (return-from map-lines nil))
    (let ((off (line-start b start)))
      (loop
        (let* ((chunk-end (min total (+ off +line-chunk+)))
               (chunk (rope-substring r off chunk-end))
               (pos 0))
          (loop
            (let ((nl (position #\Newline chunk :start pos)))
              (cond
                (nl
                 (let ((v (funcall fn line (subseq chunk pos nl))))
                   (when v (return-from map-lines v)))
                 (incf line)
                 (setf pos (1+ nl))
                 (when (> line end) (return-from map-lines nil)))
                ((= chunk-end total)
                 (return-from map-lines (funcall fn line (subseq chunk pos))))
                ((zerop pos)
                 ;; A line longer than a chunk: read it whole.
                 ;; Measured on R, which stays the text even if FN edits the buffer.
                 (let ((le (if (>= line (rope-lines r))
                               total
                               (1- (rope-line-start r (1+ line))))))
                   (let ((v (funcall fn line (rope-substring r off le))))
                     (when v (return-from map-lines v)))
                   (incf line)
                   (when (> line end) (return-from map-lines nil))
                   (setf off (1+ le))
                   (return)))
                (t (incf off pos) (return))))))))))

(defun map-lines-backward (b fn start end)
  "Call FN with (line text) for lines START down to END. Stops on non-NIL."
  (let* ((r (buffer-text b))
         (line start))
    (loop while (>= line end) do
      (let* ((first (max end (- line 400)))
             (chunk (rope-substring r (line-start b first) (line-end b line)))
             (lines (split-lines chunk)))
        (loop for text in (reverse lines)
              for l downfrom line
              do (let ((v (funcall fn l text)))
                   (when v (return-from map-lines-backward v))))
        (setf line (1- first))))
    nil))

;;; Trackers and marks

;;; Tracker sets: many sorted offsets (one per :g line) adjusted in O(log n)
;;; per edit with a Fenwick tree of deltas, instead of touching each tracker.

(defstruct (tracker-set (:constructor %make-tracker-set))
  (base (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (tree (make-array 1 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (valid (make-array 0 :element-type 'bit) :type simple-bit-vector))

(defun make-tracker-set (offsets)
  "OFFSETS must be ascending."
  (let ((n (length offsets)))
    (%make-tracker-set :base (coerce offsets '(simple-array fixnum (*)))
                       :tree (make-array (1+ n) :element-type 'fixnum :initial-element 0)
                       :valid (make-array n :element-type 'bit :initial-element 1))))

(defun ts-size (ts) (length (tracker-set-base ts)))

(defun ts-tree-add (ts i delta)
  (let* ((tree (tracker-set-tree ts)) (n (1- (length tree))))
    (loop for x = (1+ i) then (+ x (logand x (- x)))
          while (<= x n) do (incf (aref tree x) delta))))

(defun ts-range-add (ts i j delta)
  "Add DELTA to the offsets of entries [I, J)."
  (when (and (< i j) (/= delta 0))
    (ts-tree-add ts i delta)
    (when (< j (ts-size ts)) (ts-tree-add ts j (- delta)))))

(defun ts-offset (ts k)
  (let ((tree (tracker-set-tree ts)) (sum 0))
    (loop for x = (1+ k) then (- x (logand x (- x)))
          while (> x 0) do (incf sum (aref tree x)))
    (+ (aref (tracker-set-base ts) k) sum)))

(defun ts-valid-p (ts k) (= 1 (sbit (tracker-set-valid ts) k)))

(defun ts-lower-bound (ts x)
  "First index whose offset is >= X."
  (let ((lo 0) (hi (ts-size ts)))
    (loop while (< lo hi) do
      (let ((mid (floor (+ lo hi) 2)))
        (if (< (ts-offset ts mid) x) (setf lo (1+ mid)) (setf hi mid))))
    lo))

(defun ts-adjust (ts old start end delta)
  (let* ((n (ts-size ts))
         (lo (ts-lower-bound ts start))
         (p (ts-lower-bound ts end)))
    (when (< start end)
      (loop for k from lo below n
            for m = (ts-offset ts k)
            while (<= m end)
            do (when (and (ts-valid-p ts k) (line-deleted-p old start end m))
                 (setf (sbit (tracker-set-valid ts) k) 0))))
    (loop for k from lo below p
          for m = (ts-offset ts k)
          when (> m start) do (ts-range-add ts k (1+ k) (- start m)))
    (ts-range-add ts p n delta)))

(defun add-tracker-set (b offsets)
  (let ((ts (make-tracker-set offsets)))
    (push ts (buffer-tracker-sets b))
    ts))

(defun remove-tracker-set (b ts)
  (setf (buffer-tracker-sets b) (remove ts (buffer-tracker-sets b))))

(defun add-tracker (b offset &optional left)
  (let ((tr (make-tracker offset left)))
    (push tr (buffer-trackers b))
    tr))

(defun remove-trackers (b trackers)
  (setf (buffer-trackers b) (set-difference (buffer-trackers b) trackers)))

(defun line-deleted-p (old start end m)
  "True if deleting [START,END) from rope OLD removes the whole line holding M."
  (let* ((line (rope-line-of old m))
         (ls (rope-line-start old line))
         (le (if (>= line (rope-lines old))
                 (rope-chars old)
                 (1- (rope-line-start old (1+ line)))))
         (last (>= line (rope-lines old))))
    (or (and (<= start ls) (>= end (1+ le)))
        (and last (> ls 0) (<= start (1- ls)) (>= end le)))))

(defun buffer-replace (b start end string)
  "Replace characters [START,END) with STRING. All edits go through here."
  (let* ((old (buffer-text b))
         (delta (- (length string) (- end start))))
    (dolist (tr (buffer-trackers b))
      (when (tracker-valid tr)
        (let ((m (tracker-offset tr)))
          (cond ((and (< start end) (<= start m end) (line-deleted-p old start end m))
                 (setf (tracker-valid tr) nil))
                ((and (= m start end) (tracker-left tr)))
                ((>= m end) (setf (tracker-offset tr) (+ m delta)))
                ((> m start) (setf (tracker-offset tr) start))))))
    (dolist (ts (buffer-tracker-sets b))
      (ts-adjust ts old start end delta))
    (setf (buffer-text b) (rope-insert (rope-delete old start end) start string))
    (maybe-spill-buffer b)
    (set-mark b #\. start)
    (set-mark b #\[ start)
    (set-mark b #\] (max start (1- (+ start (length string)))))
    (values)))

(defun set-mark (b char offset)
  (let ((tr (gethash char (buffer-marks b))))
    (if tr
        (setf (tracker-offset tr) offset (tracker-valid tr) t)
        (setf (gethash char (buffer-marks b)) (add-tracker b offset)))))

(defun get-mark (b char)
  "Offset of mark CHAR, clamped to the buffer, or NIL if unset or deleted."
  (let ((tr (gethash char (buffer-marks b))))
    (and tr (tracker-valid tr)
         (max 0 (min (tracker-offset tr) (buffer-length b))))))

;;; Undo

(defvar *in-change-group* nil)
(defvar *undo-touched* nil)

(defun buffer-view-tag (b)
  "What kind of text B's rope is: (:hex), or (:text line-ending missing-eol binary)."
  (if (buffer-hex b)
      '(:hex)
      (list :text (buffer-line-ending b) (buffer-missing-eol b) (buffer-binary b))))

(defun record-undo (b old-text line col)
  ;; An undo step is (rope line col view): the view says how to read the rope
  ;; if the buffer has since changed between text and hex.
  (push (list old-text line col (buffer-view-tag b)) (buffer-undo-list b))
  (let ((levels (option :undolevels)))
    (when (> (length (buffer-undo-list b)) (max 1 levels))
      (setf (buffer-undo-list b) (subseq (buffer-undo-list b) 0 (max 1 levels)))))
  (setf (buffer-redo-list b) '()))
