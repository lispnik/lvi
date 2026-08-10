;;;; src/motion.lisp — cursor motions, as pure functions.
;;;;
;;;; Every motion here takes a buffer and a position and returns (values LINE
;;;; COL).  None of them touch the editor, mutate anything, or care what mode
;;;; the editor is in -- the caller applies the result and CLAMP-CURSOR sorts
;;;; out whether the landing column is legal.  That makes the whole file
;;;; testable one call at a time, which matters because word motion is where
;;;; the bugs live.

(in-package #:lvi)

;;; --- Character classes -----------------------------------------------------

(defun char-class (ch)
  "Classify CH as :WORD, :PUNCT or :SPACE for the purposes of W and B.

Word characters are alphanumerics and the underscore; whitespace is space and
tab; everything else -- punctuation, brackets, operators -- forms its own runs,
which is why vi treats \"foo.bar\" as three words rather than one."
  (cond ((or (alphanumericp ch) (char= ch #\_)) :word)
        ((or (char= ch #\Space) (char= ch #\Tab)) :space)
        (t :punct)))

(defun char-at (buffer line col)
  "Return the character at LINE, COL of BUFFER, or NIL when there is none."
  (let ((text (buffer-line buffer line)))
    (when (and (>= col 0) (< col (length text)))
      (char text col))))

(defun class-at (buffer line col)
  "Return the character class at LINE, COL of BUFFER.

An empty line has no character, and reports :EMPTY.  Word motion treats an
empty line as a word in its own right -- vi stops on blank lines -- so :EMPTY
must be distinct from both :SPACE and the real classes."
  (let ((ch (char-at buffer line col)))
    (if ch (char-class ch) :empty)))

;;; --- Single-position stepping ----------------------------------------------

;;; Like every other motion in this file these return (values LINE COL), and
;;; signal "there is nowhere to go" with (values NIL NIL).

(defun advance (buffer line col)
  "Return the position after LINE, COL in buffer order, or NIL at end of buffer.

An empty line occupies exactly one position, at column zero, so that word
motion can land on it."
  (let ((length (buffer-line-length buffer line)))
    (cond ((< (1+ col) length) (values line (1+ col)))
          ((< line (buffer-last-line buffer)) (values (1+ line) 0))
          (t (values nil nil)))))

(defun retreat (buffer line col)
  "Return the position before LINE, COL in buffer order, or NIL at buffer start."
  (cond ((> col 0) (values line (1- col)))
        ((> line 0) (values (1- line)
                            (max 0 (1- (buffer-line-length buffer (1- line))))))
        (t (values nil nil))))

;;; --- Simple motions --------------------------------------------------------
;;;
;;; These may return an out-of-range column on purpose: L at the end of a line
;;; and H at column zero both rely on CLAMP-CURSOR to refuse the move, which
;;; keeps the "you cannot walk off the end of a line" rule in exactly one place.

(defun motion-left (buffer line col)
  "Move one column left.  Does not wrap to the previous line."
  (declare (ignore buffer))
  (values line (1- col)))

(defun motion-right (buffer line col)
  "Move one column right.  Does not wrap to the next line."
  (declare (ignore buffer))
  (values line (1+ col)))

(defun motion-up (buffer line col goal)
  "Move to the line above, at the sticky column GOAL.

COL is ignored: it is GOAL, not the current column, that decides where the
cursor lands, so that moving through short lines does not permanently forget a
column the user was holding."
  (declare (ignore col))
  (let ((new-line (max 0 (1- line))))
    (values new-line (min goal (max 0 (1- (buffer-line-length buffer new-line)))))))

(defun motion-down (buffer line col goal)
  "Move to the line below, at the sticky column GOAL."
  (declare (ignore col))
  (let ((new-line (min (buffer-last-line buffer) (1+ line))))
    (values new-line (min goal (max 0 (1- (buffer-line-length buffer new-line)))))))

(defun motion-line-start (buffer line col)
  "Move to column zero of the current line."
  (declare (ignore buffer col))
  (values line 0))

(defun motion-line-end (buffer line col)
  "Move to the last character of the current line."
  (declare (ignore col))
  (values line (max 0 (1- (buffer-line-length buffer line)))))

(defun first-non-blank (buffer line)
  "Return the column of the first non-whitespace character of LINE.

An all-blank line reports its last column, which is where vi leaves the cursor."
  (let* ((text (buffer-line buffer line))
         (position (position-if-not (lambda (ch) (member ch '(#\Space #\Tab)))
                                    text)))
    (or position (max 0 (1- (length text))))))

(defun motion-buffer-start (buffer line col)
  "Move to the first non-blank character of the first line -- vi's GG."
  (declare (ignore line col))
  (values 0 (first-non-blank buffer 0)))

(defun motion-buffer-end (buffer line col)
  "Move to the first non-blank character of the last line -- vi's G."
  (declare (ignore line col))
  (let ((last (buffer-last-line buffer)))
    (values last (first-non-blank buffer last))))

;;; --- Word motion -----------------------------------------------------------
;;;
;;; The rules, stated once so the tests have something to check against:
;;;
;;;   * A word is a maximal run of :WORD characters or a maximal run of :PUNCT
;;;     characters.  A run never spans a line break -- the newline counts as
;;;     whitespace, which is why W on the last character of a line lands on the
;;;     first character of the next line rather than skipping its first word.
;;;   * An empty line is a word.  Both W and B stop on one.
;;;   * W at the end of the buffer and B at the start of it stay put rather
;;;     than failing.

(defun motion-word-forward (buffer line col)
  "Move to the start of the next word -- vi's W."
  (let ((class (class-at buffer line col))
        (l line)
        (c col))
    (case class
      ((:word :punct)
       ;; Step off the current word by consuming the rest of its run, stopping
       ;; at the line break even when the next line continues the same class.
       (loop
         (multiple-value-bind (next-line next-col) (advance buffer l c)
           (cond ((null next-line)
                  (return-from motion-word-forward (values l c)))
                 ((and (= next-line l) (eq (class-at buffer next-line next-col) class))
                  (setf l next-line c next-col))
                 (t
                  (setf l next-line c next-col)
                  (return))))))
      (:empty
       ;; A blank line is one word wide, so one step leaves it.
       (multiple-value-bind (next-line next-col) (advance buffer l c)
         (if next-line
             (setf l next-line c next-col)
             (return-from motion-word-forward (values l c))))))
    ;; Whatever we were on, skip any whitespace now under the cursor.  This runs
    ;; across line breaks, but stops on a blank line because :EMPTY is not
    ;; :SPACE.
    (loop while (eq (class-at buffer l c) :space)
          do (multiple-value-bind (next-line next-col) (advance buffer l c)
               (if next-line
                   (setf l next-line c next-col)
                   (return))))
    (values l c)))

(defun motion-word-back (buffer line col)
  "Move to the start of the previous word -- vi's B."
  (multiple-value-bind (start-line start-col) (retreat buffer line col)
    (when (null start-line)
      (return-from motion-word-back (values line col)))
    (let ((l start-line)
          (c start-col))
      ;; Back over any whitespace between us and the previous word.
      (loop while (eq (class-at buffer l c) :space)
            do (multiple-value-bind (prev-line prev-col) (retreat buffer l c)
                 (if prev-line
                     (setf l prev-line c prev-col)
                     (return))))
      (when (member (class-at buffer l c) '(:empty :space))
        ;; A blank line is a word; whitespace here means we hit the start of the
        ;; buffer, and there is nowhere further back to go.
        (return-from motion-word-back (values l c)))
      ;; Now walk back to the first character of this run, again never crossing
      ;; a line break.
      (let ((class (class-at buffer l c)))
        (loop
          (multiple-value-bind (prev-line prev-col) (retreat buffer l c)
            (when (or (null prev-line)
                      (/= prev-line l)
                      (not (eq (class-at buffer prev-line prev-col) class)))
              (return))
            (setf l prev-line c prev-col))))
      (values l c))))
