;;;; rope.lisp — persistent AVL-balanced rope
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Every node caches its character count and newline count, so offset and
;;;; line lookups are O(log n). Nodes are never mutated: each edit returns a
;;;; new root sharing all untouched subtrees, which makes undo a list of roots.
;;;;
;;;; A leaf holds its text, or names a byte range of a file (see filerope.lisp)
;;;; that is decoded when the text is asked for. Only LEAF-TEXT knows the
;;;; difference, so a large file costs memory only for the parts that changed.

(in-package #:lvi)

(defconstant +leaf-max+ 2048
  "Largest leaf produced by concatenation; string-to-rope makes leaves of half to full size.")

(deftype text () '(simple-array character (*)))

(declaim (inline count-newlines))
(defun count-newlines (s start end)
  (declare (type text s) (type fixnum start end) (optimize speed (safety 0)))
  (let ((n 0))
    (declare (type fixnum n))
    (loop for i of-type fixnum from start below end
          when (char= (schar s i) #\Newline) do (incf n))
    n))

(defun nth-newline-position (s n)
  "Index of the Nth (1-based) newline in S."
  (declare (type text s) (type fixnum n) (optimize speed (safety 0)))
  (let ((seen 0))
    (declare (type fixnum seen))
    (loop for i of-type fixnum from 0 below (length s)
          when (char= (schar s i) #\Newline)
            do (incf seen)
               (when (= seen n) (return-from nth-newline-position i)))
    (error "Leaf has fewer than ~D newlines" n)))

(defstruct (rope (:constructor nil) (:copier nil))
  (chars 0 :type fixnum :read-only t)
  (lines 0 :type fixnum :read-only t)
  ;; How many of CHARS are held in memory rather than in a file.
  (mem 0 :type fixnum :read-only t))

(defstruct (leaf (:include rope)
                 (:conc-name %leaf-)
                 (:constructor %make-leaf (text chars lines &aux (mem chars)))
                 (:constructor %make-file-leaf (source start bytes chars lines))
                 (:copier nil))
  (text nil :type (or null text) :read-only t)
  ;; For a file leaf: TEXT is NIL and the text is BYTES bytes at START in SOURCE.
  (source nil :read-only t)
  (start 0 :type fixnum :read-only t)
  (bytes 0 :type fixnum :read-only t))

(declaim (ftype (function (t) text) file-leaf-text))

(declaim (inline leaf-text file-leaf-p))
(defun leaf-text (leaf)
  (or (%leaf-text leaf) (file-leaf-text leaf)))

(defun file-leaf-p (node)
  (and (leaf-p node) (null (%leaf-text node))))

(defstruct (branch (:include rope)
                   (:constructor %make-branch (left right chars lines height mem))
                   (:copier nil))
  (left nil :type rope :read-only t)
  (right nil :type rope :read-only t)
  (height 1 :type fixnum :read-only t))

(defmethod print-object ((r rope) stream)
  (print-unreadable-object (r stream :type t :identity t)
    (format stream "~D chars, ~D newlines" (rope-chars r) (rope-lines r))))

(defun make-leaf (string)
  (let ((s (if (typep string 'text) string (coerce string 'text))))
    (%make-leaf s (length s) (count-newlines s 0 (length s)))))

(defparameter +empty-rope+ (make-leaf ""))

(declaim (inline rope-empty-p height))
(defun rope-empty-p (r) (zerop (rope-chars r)))
(defun height (r) (if (branch-p r) (branch-height r) 0))

(defun mk (l r)
  (%make-branch l r
                (+ (rope-chars l) (rope-chars r))
                (+ (rope-lines l) (rope-lines r))
                (1+ (max (height l) (height r)))
                (+ (rope-mem l) (rope-mem r))))

(defun balance (l r)
  "Join L and R, whose heights differ by at most 2, with AVL rotations."
  (let ((hl (height l)) (hr (height r)))
    (cond ((> hl (1+ hr))
           (let ((ll (branch-left l)) (lr (branch-right l)))
             (if (>= (height ll) (height lr))
                 (mk ll (mk lr r))
                 (mk (mk ll (branch-left lr)) (mk (branch-right lr) r)))))
          ((> hr (1+ hl))
           (let ((rl (branch-left r)) (rr (branch-right r)))
             (if (>= (height rr) (height rl))
                 (mk (mk l rl) rr)
                 (mk (mk l (branch-left rl)) (mk (branch-right rl) rr)))))
          (t (mk l r)))))

(defun rope-concat (l r)
  (cond ((rope-empty-p l) r)
        ((rope-empty-p r) l)
        ((and (leaf-p l) (leaf-p r)
              (<= (+ (rope-chars l) (rope-chars r)) +leaf-max+))
         (let ((s (concatenate 'text (leaf-text l) (leaf-text r))))
           (%make-leaf s (length s) (+ (rope-lines l) (rope-lines r)))))
        (t
         (let ((hl (height l)) (hr (height r)))
           (cond ((> hl (1+ hr))
                  (balance (branch-left l) (rope-concat (branch-right l) r)))
                 ((> hr (1+ hl))
                  (balance (rope-concat l (branch-left r)) (branch-right r)))
                 (t (mk l r)))))))

(defun string-to-rope (string &optional (start 0) (end (length string)))
  (labels ((build (s e)
             (if (<= (- e s) +leaf-max+)
                 (make-leaf (subseq string s e))
                 (let ((mid (floor (+ s e) 2)))
                   (mk (build s mid) (build mid e))))))
    (if (= start end) +empty-rope+ (build start end))))

(defun rope-split (r k)
  "Return two ropes: the first K characters of R and the rest."
  (cond ((<= k 0) (values +empty-rope+ r))
        ((>= k (rope-chars r)) (values r +empty-rope+))
        ((file-leaf-p r) (split-file-leaf r k))
        ((leaf-p r)
         (let ((s (leaf-text r)))
           (values (make-leaf (subseq s 0 k)) (make-leaf (subseq s k)))))
        (t
         (let* ((l (branch-left r)) (lc (rope-chars l)))
           (if (<= k lc)
               (multiple-value-bind (a b) (rope-split l k)
                 (values a (rope-concat b (branch-right r))))
               (multiple-value-bind (a b) (rope-split (branch-right r) (- k lc))
                 (values (rope-concat l a) b)))))))

(defun rope-insert (r k string)
  (if (zerop (length string))
      r
      (multiple-value-bind (a b) (rope-split r k)
        (rope-concat (rope-concat a (string-to-rope string)) b))))

(defun rope-delete (r start end)
  (if (>= start end)
      r
      (multiple-value-bind (x c) (rope-split r end)
        (rope-concat (nth-value 0 (rope-split x start)) c))))

(defun rope-substring (r start end)
  (let* ((start (max 0 start))
         (end (min end (rope-chars r)))
         (out (make-string (max 0 (- end start))))
         (pos 0))
    (labels ((walk (n off)
               (let ((nend (+ off (rope-chars n))))
                 (when (and (< start nend) (> end off))
                   (if (leaf-p n)
                       (let ((s (max start off)) (e (min end nend)))
                         (replace out (leaf-text n) :start1 pos
                                                    :start2 (- s off) :end2 (- e off))
                         (incf pos (- e s)))
                       (let ((l (branch-left n)))
                         (walk l off)
                         (walk (branch-right n) (+ off (rope-chars l)))))))))
      (when (< start end) (walk r 0)))
    out))

(defun rope-string (r)
  (rope-substring r 0 (rope-chars r)))

(defun same-file-range-p (a b)
  "True if A and B are file leaves over the same bytes."
  (and (file-leaf-p a) (file-leaf-p b)
       (eq (%leaf-source a) (%leaf-source b))
       (= (%leaf-start a) (%leaf-start b))
       (= (%leaf-bytes a) (%leaf-bytes b))))

(defun map-rope-leaves (fn r)
  "Call FN on each non-empty leaf of R in order."
  (labels ((walk (n)
             (cond ((branch-p n) (walk (branch-left n)) (walk (branch-right n)))
                   ((plusp (rope-chars n)) (funcall fn n)))))
    (walk r)))

(defun leaves-to-rope (leaves)
  "A balanced rope over the vector LEAVES."
  (labels ((build (s e)
             (if (= (- e s) 1)
                 (aref leaves s)
                 (let ((mid (floor (+ s e) 2)))
                   (mk (build s mid) (build mid e))))))
    (if (zerop (length leaves)) +empty-rope+ (build 0 (length leaves)))))

(defun rope-mismatch (a b)
  "Offset of the first character at which ropes A and B differ, or NIL if they
hold the same text. Leaves the two share are skipped without being compared."
  (unless (eq a b)
    (let ((sa (list a)) (sb (list b)) (la nil) (lb nil) (pa 0) (pb 0) (off 0))
      (declare (type fixnum pa pb off))
      (flet ((next-leaf (stack)
               (loop
                 (let ((n (pop stack)))
                   (cond ((null n) (return (values nil nil)))
                         ((leaf-p n) (unless (zerop (rope-chars n)) (return (values n stack))))
                         (t (push (branch-right n) stack)
                            (push (branch-left n) stack)))))))
        (loop
          (when (or (null la) (= pa (rope-chars la)))
            (multiple-value-setq (la sa) (next-leaf sa))
            (setf pa 0))
          (when (or (null lb) (= pb (rope-chars lb)))
            (multiple-value-setq (lb sb) (next-leaf sb))
            (setf pb 0))
          (cond ((and (null la) (null lb)) (return nil))
                ((or (null la) (null lb)) (return off))
                ((and (= pa pb) (or (eq la lb) (same-file-range-p la lb)))
                 (incf off (- (rope-chars la) pa))
                 (setf pa (rope-chars la) pb pa))
                (t (let* ((n (min (- (rope-chars la) pa) (- (rope-chars lb) pb)))
                          (m (mismatch (leaf-text la) (leaf-text lb)
                                       :start1 pa :end1 (+ pa n) :start2 pb :end2 (+ pb n))))
                     (when m (return (+ off (- m pa))))
                     (incf off n) (incf pa n) (incf pb n)))))))))

(defun rope-common-suffix (a b)
  "How many characters ropes A and B share at their ends. Shared leaves are not read."
  (let ((sa (list a)) (sb (list b)) (la nil) (lb nil) (ra 0) (rb 0) (n 0))
    (flet ((previous-leaf (stack)
             (loop
               (let ((x (pop stack)))
                 (cond ((null x) (return (values nil nil)))
                       ((leaf-p x) (unless (zerop (rope-chars x)) (return (values x stack))))
                       (t (push (branch-left x) stack)
                          (push (branch-right x) stack)))))))
      (loop
        (when (zerop ra)
          (multiple-value-setq (la sa) (previous-leaf sa))
          (setf ra (if la (rope-chars la) 0)))
        (when (zerop rb)
          (multiple-value-setq (lb sb) (previous-leaf sb))
          (setf rb (if lb (rope-chars lb) 0)))
        (cond ((or (null la) (null lb)) (return n))
              ((and (= ra rb) (= ra (rope-chars la)) (= rb (rope-chars lb))
                    (or (eq la lb) (same-file-range-p la lb)))
               (incf n ra)
               (setf ra 0 rb 0))
              (t
               (let* ((k (min ra rb))
                      (m (mismatch (leaf-text la) (leaf-text lb)
                                   :start1 (- ra k) :end1 ra :start2 (- rb k) :end2 rb
                                   :from-end t)))
                 (when m (return (+ n (- ra m))))
                 (incf n k)
                 (decf ra k)
                 (decf rb k))))))))

(defun rope-char (r i)
  (loop
    (if (leaf-p r)
        (return (schar (leaf-text r) i))
        (let ((lc (rope-chars (branch-left r))))
          (if (< i lc)
              (setf r (branch-left r))
              (setf i (- i lc) r (branch-right r)))))))

(defun rope-line-start (r line)
  "Offset of the first character of LINE (0-based)."
  (cond ((<= line 0) 0)
        ((> line (rope-lines r))
         (error "Line ~D out of range (~D newlines)" line (rope-lines r)))
        (t
         (let ((n line) (off 0))
           (loop
             (if (leaf-p r)
                 (return (+ off (nth-newline-position (leaf-text r) n) 1))
                 (let ((l (branch-left r)))
                   (if (<= n (rope-lines l))
                       (setf r l)
                       (setf n (- n (rope-lines l))
                             off (+ off (rope-chars l))
                             r (branch-right r))))))))))

(defun rope-line-of (r off)
  "Number of newlines before offset OFF, i.e. the 0-based line containing OFF."
  (let ((lines 0))
    (loop
      (if (leaf-p r)
          (return (+ lines (count-newlines (leaf-text r) 0 (min off (rope-chars r)))))
          (let ((l (branch-left r)))
            (if (<= off (rope-chars l))
                (setf r l)
                (setf lines (+ lines (rope-lines l))
                      off (- off (rope-chars l))
                      r (branch-right r))))))))

(defun rope-valid-p (r)
  "Check cached counts and the AVL invariant. Used by the test suite."
  (labels ((check (n)
             (if (leaf-p n)
                 (and (= (rope-chars n) (length (leaf-text n)))
                      (= (rope-mem n) (if (file-leaf-p n) 0 (rope-chars n)))
                      (= (rope-lines n) (count #\Newline (leaf-text n)))
                      (typep (leaf-text n) 'text)
                      0)
                 (let ((hl (check (branch-left n)))
                       (hr (check (branch-right n))))
                   (and hl hr
                        (<= (abs (- hl hr)) 2)
                        (= (rope-chars n) (+ (rope-chars (branch-left n))
                                             (rope-chars (branch-right n))))
                        (= (rope-lines n) (+ (rope-lines (branch-left n))
                                             (rope-lines (branch-right n))))
                        (= (rope-mem n) (+ (rope-mem (branch-left n)) (rope-mem (branch-right n))))
                        (= (branch-height n) (1+ (max hl hr)))
                        (branch-height n))))))
    (and (check r) t)))
