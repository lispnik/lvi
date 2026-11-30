;;;; block.lisp — blockwise visual mode, block registers and block put
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A block is lines L1..L2 and screen columns [V1, V2]. Each line contributes
;;;; the characters whose screen span starts inside the block, so tabs and wide
;;;; characters are handled by screen column, as vim does.

(in-package #:lvi)

(defun block-cols (s v1 v2 eol)
  "Character columns [start, end) of line text S that fall in screen columns V1..V2."
  (let* ((len (length s))
         (sc (col-at-vcol s v1))
         (ec (if eol len (min len (1+ (col-at-vcol s v2))))))
    (values sc (max sc ec))))

(defun block-spans (b region)
  "List of (line start-col end-col), top to bottom."
  (loop for l from (region-start-line region) to (region-end-line region)
        collect (multiple-value-bind (sc ec)
                    (block-cols (line-text b l) (region-vstart region) (region-vend region)
                                (region-eol region))
                  (list l sc ec))))

(defun char-vcol-span (s col)
  "Screen columns [start, end] covered by character COL of S (a past-the-end column is one cell)."
  (let ((v (vcol-of s col)))
    (values v (if (< col (length s)) (+ v (max 0 (1- (char-width (char s col) v)))) v))))

(defun block-visual-region (ed)
  (let* ((b (editor-buffer ed))
         (sl (car (visual-start ed))) (sc (cdr (visual-start ed)))
         (cl (cursor-line ed)) (cc (cursor-col ed)))
    (multiple-value-bind (sv1 sv2) (char-vcol-span (line-text b sl) sc)
      (multiple-value-bind (cv1 cv2) (char-vcol-span (line-text b cl) cc)
        (let ((l1 (min sl cl)) (l2 (max sl cl)))
          (make-region :start (line-start b l1) :end (line-end b l2) :kind :block
                       :start-line l1 :end-line l2
                       :vstart (min sv1 cv1) :vend (max sv2 cv2)
                       :eol (= (want-col ed) most-positive-fixnum)))))))

(defun block-eol-region (region)
  (let ((r (copy-region region)))
    (setf (region-eol r) t)
    r))

;;; Operations

(defun delete-block (ed region)
  (let ((b (editor-buffer ed))
        (spans (block-spans (editor-buffer ed) region)))
    (dolist (span (reverse spans))
      (destructuring-bind (l sc ec) span
        (when (< sc ec)
          (let ((ls (line-start b l)))
            (buffer-replace b (+ ls sc) (+ ls ec) "")))))
    (set-cursor ed (region-start-line region) (second (first spans)))))

(defun transform-block (ed region fn)
  (let ((b (editor-buffer ed))
        (spans (block-spans (editor-buffer ed) region)))
    (loop for (l sc ec) in spans
          when (< sc ec)
            do (let* ((ls (line-start b l))
                      (old (subseq (line-text b l) sc ec))
                      (new (map 'string fn old)))
                 (unless (string= old new)
                   (buffer-replace b (+ ls sc) (+ ls ec) new))))
    (set-cursor ed (region-start-line region) (second (first spans)))))

(defun pad-line-to-vcol (b line v)
  "Append spaces to LINE until its display width reaches V. Returns the insert column."
  (let* ((s (line-text b line))
         (w (string-display-width s)))
    (when (< w v)
      (buffer-replace b (line-end b line) (line-end b line)
                      (make-string (- v w) :initial-element #\Space)))
    (col-at-vcol (line-text b line) v)))

(defun replicate-insert (ed line1 line2 text vcol &key pad eol)
  "Insert TEXT on lines LINE1..LINE2 at screen column VCOL (or line end with EOL).
Short lines are padded when PAD, otherwise skipped."
  (let ((b (editor-buffer ed)))
    (loop for l from line1 to line2
          for s = (line-text b l)
          do (cond (eol (buffer-replace b (line-end b l) (line-end b l) text))
                   ((>= (string-display-width s) vcol)
                    (let ((c (col-at-vcol s vcol)))
                      (buffer-replace b (+ (line-start b l) c) (+ (line-start b l) c) text)))
                   (pad
                    (let ((c (pad-line-to-vcol b l vcol)))
                      (buffer-replace b (+ (line-start b l) c) (+ (line-start b l) c) text)))))))

(defun block-insert (ed region where)
  "Block I (WHERE :before) or A (WHERE :after): insert on the first line, then
repeat the typed text on the other lines."
  (let* ((b (editor-buffer ed))
         (l1 (region-start-line region))
         (l2 (region-end-line region))
         (eol (and (eq where :after) (region-eol region)))
         (vcol (if (eq where :before) (region-vstart region) (1+ (region-vend region)))))
    (setf (editor-mode ed) :insert)
    (if eol
        (setf (cursor-line ed) l1 (cursor-col ed) (line-length b l1))
        (setf (cursor-line ed) l1 (cursor-col ed) (pad-line-to-vcol b l1 vcol)))
    (let ((col (cursor-col ed)))
      (run-insert ed)
      (let ((text (editor-last-insert ed)))
        (when (and (plusp (length text)) (not (find #\Newline text)) (< l1 l2))
          (replicate-insert ed (1+ l1) l2 text vcol :pad (eq where :after) :eol eol)))
      (set-cursor ed l1 col))))

(defun change-block (ed region register)
  (let* ((b (editor-buffer ed))
         (spans (block-spans b region))
         (vcol (region-vstart region))
         (l1 (region-start-line region))
         (has-text (mapcar (lambda (s) (< (second s) (third s))) spans)))
    (yank-region ed region register :delete)
    (delete-block ed region)
    (setf (editor-mode ed) :insert)
    (setf (cursor-line ed) l1 (cursor-col ed) (pad-line-to-vcol b l1 vcol))
    (let ((col (cursor-col ed)))
      (run-insert ed)
      (let ((text (editor-last-insert ed)))
        (when (and (plusp (length text)) (not (find #\Newline text)))
          (loop for l from (1+ l1) to (region-end-line region)
                for had in (rest has-text)
                when (or had (region-eol region))
                  do (replicate-insert ed l l text vcol :pad t))))
      (set-cursor ed l1 col))))

(defun replace-block (ed region char)
  (transform-block ed region (lambda (ch) (declare (ignore ch)) char)))

;;; Blockwise put

(defun put-block (ed r count after)
  "Insert the rectangle in register R at the cursor column on successive lines."
  (let* ((b (editor-buffer ed))
         (count (or count 1))
         (pieces (split-lines (reg-text r)))
         (width (reduce #'max pieces :key #'string-display-width :initial-value 0))
         (padded (mapcar (lambda (p)
                           (repeat-string (concatenate 'string p
                                                       (make-string (- width (string-display-width p))
                                                                    :initial-element #\Space))
                                          count))
                         pieces))
         (l0 (cursor-line ed))
         (s0 (line-text b l0))
         (col (if (and after (< (cursor-col ed) (length s0))) (1+ (cursor-col ed)) (cursor-col ed)))
         (v (vcol-of s0 col)))
    (loop for piece in padded
          for l from l0
          do (when (> l (last-line b))
               (buffer-replace b (buffer-length b) (buffer-length b) (string #\Newline)))
             (let* ((s (line-text b l))
                    (c (pad-line-to-vcol b l v))
                    (at-end (>= c (length (line-text b l))))
                    (text (if at-end (string-right-trim " " piece) piece)))
               (declare (ignorable s))
               (buffer-replace b (+ (line-start b l) c) (+ (line-start b l) c) text)))
    (set-cursor ed l0 col)))

;;; Visual commands specific to blocks

(defvisual visual-block-insert ("I") () (ed region cmd)
  "Insert text before the selection; in a block, the same text before it on every line."
  (setf (visual-mode ed) nil)
  (if (region-block-p region)
      (block-insert ed region :before)
      (progn (goto-offset ed (region-start region))
             (when (region-linewise-p region)
               (goto-line-first-nonblank ed (region-start-line region)))
             (start-insert ed (cursor-col ed) (make-cmd)))))

(defvisual visual-block-append ("A") () (ed region cmd)
  "Insert text after the selection; in a block, the same text after it on every line."
  (setf (visual-mode ed) nil)
  (if (region-block-p region)
      (block-insert ed region :after)
      (let ((b (editor-buffer ed)))
        (if (region-linewise-p region)
            (start-insert ed (line-length b (region-end-line region))
                          (progn (set-cursor ed (region-end-line region) 0) (make-cmd)))
            (multiple-value-bind (l c) (offset-pos b (region-end region))
              (setf (cursor-line ed) l)
              (start-insert ed c (make-cmd)))))))
