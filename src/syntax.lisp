;;;; syntax.lisp — Lisp syntax highlighting
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Highlighting is lexical. The only state carried from one line to the next
;;;; is a fixnum: 0 in code, -1 inside a string, N > 0 inside N nested #| |#
;;;; comments. Each buffer caches the state at the start of every line it has
;;;; lexed; after an edit the cache is cut back to the first line that changed
;;;; and refilled lazily, so only lines down to the bottom of the window are
;;;; ever lexed.

(in-package #:lvi)

;;; Display attributes (indexes into *ATTR-SGR*, see display.lisp)
(defconstant +attr-comment+ 7)
(defconstant +attr-string+ 8)
(defconstant +attr-keyword+ 9)
(defconstant +attr-form+ 10)
(defconstant +attr-definition+ 11)
(defconstant +attr-match+ 12)
;; Not syntax, but numbered with the rest (see display.lisp).
(defconstant +attr-inactive-status+ 13)
(defconstant +attr-changed+ 14)

(defparameter *syntax-max-chars* 8000000
  "Buffers longer than this are not highlighted.")
(defparameter *syntax-max-line* 10000
  "Lines longer than this are not lexed.")

(defparameter *lisp-special-words*
  '("if" "cond" "and" "or" "not" "setf" "setq" "psetf" "psetq" "incf" "decf" "push" "pop"
    "loop" "return" "return-from" "go" "throw" "error" "warn" "signal" "assert" "check-type"
    "declare" "declaim" "proclaim" "the" "function" "quote" "progv" "locally" "in-package"
    "multiple-value-setq" "multiple-value-call" "multiple-value-prog1" "values" "apply" "funcall")
  "Operators highlighted like the 'lispwords' forms.")

(defun lisp-aware-p (b)
  "True if B is lexed as Lisp, so strings and comments can be told from code."
  (and (option :lisp)
       (eq (buffer-kind b) :file)
       (<= (buffer-length b) *syntax-max-chars*)))

(defun syntax-active-p (b)
  "True if B is displayed with syntax highlighting."
  (and (option :syntax) (lisp-aware-p b)))

(defun lisp-token-end (s j)
  "Index just past the symbol or number in S that starts at J."
  (let ((n (length s)))
    (loop while (and (< j n) (not (lisp-delimiter-p (char s j))))
          do (let ((ch (char s j)))
               (cond ((char= ch #\\) (incf j 2))
                     ((char= ch #\|)
                      (setf j (1+ (or (position #\| s :start (1+ j)) n))))
                     (t (incf j)))))
    (min j n)))

(defvar *lisp-form-table* (cons nil nil)
  "(lispwords-value . hash table of highlighted operator names).")

(defun lisp-form-table ()
  (let ((words (option :lispwords)))
    (unless (eq (car *lisp-form-table*) words)
      (let ((table (make-hash-table :test 'equal)))
        (dolist (w (split-sequence-commas words)) (setf (gethash w table) t))
        (dolist (w *lisp-special-words*) (setf (gethash w table) t))
        (setf *lisp-form-table* (cons words table))))
    (cdr *lisp-form-table*)))

(defun strip-package-prefix (name)
  (let ((colon (position #\: name :from-end t)))
    (if colon (subseq name (1+ colon)) name)))

(defun lisp-form-word-p (name table)
  "NAME is the lowercase operator name without its package prefix."
  (or (gethash name table)
      (string-prefix-p "def" name)
      (string-prefix-p "with-" name)
      (string-prefix-p "do-" name)))

(defun lisp-lex-line (s state &optional attrs)
  "Lex line S starting in STATE and return the state at the start of the next
line. When ATTRS (a fixnum vector as long as S) is given, the attribute of each
highlighted character is stored in it."
  (declare (type string s) (type fixnum state))
  (let ((n (length s))
        (i 0)
        (expect nil)                    ; :form after an open paren, :name after a def form
        (table (and attrs (lisp-form-table))))
    (declare (type fixnum n i))
    (when (> n *syntax-max-line*) (return-from lisp-lex-line state))
    (labels ((paint (start end attr)
               (when attrs (fill attrs attr :start start :end (min end n))))
             (next-is (ch) (and (< (1+ i) n) (char= (char s (1+ i)) ch)))
             (token-end (j) (lisp-token-end s j)))
      (loop while (< i n) do
        (cond
          ((= state -1)
           (let ((start i))
             (loop while (< i n) do
               (let ((ch (char s i)))
                 (cond ((char= ch #\\) (incf i 2))
                       ((char= ch #\") (incf i) (setf state 0) (return))
                       (t (incf i)))))
             (setf i (min i n))
             (paint start i +attr-string+)))
          ((plusp state)
           (let ((start i))
             (loop while (and (< i n) (plusp state)) do
               (let ((ch (char s i)))
                 (cond ((and (char= ch #\|) (next-is #\#)) (decf state) (incf i 2))
                       ((and (char= ch #\#) (next-is #\|)) (incf state) (incf i 2))
                       (t (incf i)))))
             (paint start i +attr-comment+)))
          (t
           (let ((ch (char s i)))
             (cond
               ((char= ch #\;) (paint i n +attr-comment+) (setf i n))
               ((blankp ch) (incf i))
               ((and (char= ch #\#) (next-is #\|))
                (paint i (+ i 2) +attr-comment+)
                (incf i 2)
                (setf state 1))
               ((char= ch #\")
                (paint i (1+ i) +attr-string+)
                (incf i)
                (setf state -1 expect nil))
               ((char= ch #\() (incf i) (setf expect :form))
               ((char= ch #\)) (incf i) (setf expect nil))
               ((find ch "'`,@") (incf i))
               ((and (char= ch #\#) (next-is #\\))
                ;; A character literal: #\( and #\" must not open anything.
                (let ((end (token-end (min n (+ i 3)))))
                  (paint i end +attr-string+)
                  (setf i end expect nil)))
               ((and (char= ch #\#) (not (next-is #\:)))
                ;; Skip the dispatch character (#' #+ #. ...), but let #( open a list.
                (incf i)
                (when (and (< i n) (not (find (char s i) "(\"|"))) (incf i)))
               (t
                (let* ((start i)
                       (end (max (1+ i) (token-end i))))
                  (cond
                    ((or (char= ch #\:) (char= ch #\#) (char= ch #\&))
                     (paint start end +attr-keyword+)
                     (setf expect nil))
                    ((eq expect :form)
                     (setf expect nil)
                     (when attrs
                       (let ((name (strip-package-prefix (string-downcase (subseq s start end)))))
                         (when (lisp-form-word-p name table)
                           (paint start end +attr-form+)
                           (when (string-prefix-p "def" name) (setf expect :name))))))
                    ((eq expect :name)
                     (paint start end +attr-definition+)
                     (setf expect nil))
                    (t (setf expect nil)))
                  (setf i end)))))))))
    state))

;;; Per-buffer cache of line start states

(defstruct syncache
  (root nil)
  (states (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0)))

(defun syntax-state-at (b line)
  "Lexer state at the start of LINE."
  (let* ((cache (or (buffer-syntax-cache b)
                    (setf (buffer-syntax-cache b) (make-syncache))))
         (states (syncache-states cache))
         (root (buffer-text b)))
    (unless (eq (syncache-root cache) root)
      (let ((old (syncache-root cache)))
        (if old
            ;; Everything before the first changed character lexes the same.
            (let ((m (rope-mismatch old root)))
              (when m
                (setf (fill-pointer states)
                      (min (fill-pointer states) (1+ (rope-line-of root m))))))
            (setf (fill-pointer states) 0)))
      (setf (syncache-root cache) root))
    (when (zerop (fill-pointer states)) (vector-push-extend 0 states))
    (let ((known (1- (fill-pointer states))))
      (when (< known line)
        (let ((state (aref states known)))
          (map-lines b (lambda (l text)
                         (declare (ignore l))
                         (setf state (lisp-lex-line text state))
                         (vector-push-extend state states)
                         nil)
                     known (1- line)))))
    (aref states (min line (1- (fill-pointer states))))))

(defun lisp-line-attrs (b line string)
  "A vector giving the attribute of each character of STRING (the text of
LINE), or NIL when the buffer is not lexed as Lisp."
  (when (and (lisp-aware-p b) (plusp (length string)))
    (let ((attrs (make-array (length string) :element-type 'fixnum :initial-element 0)))
      (lisp-lex-line string (syntax-state-at b line) attrs)
      attrs)))

(defun syntax-line-attrs (b line string)
  "Like LISP-LINE-ATTRS, but NIL when highlighting is switched off."
  (and (option :syntax) (lisp-line-attrs b line string)))

(defun syntax-literal-p (attrs i)
  "True if character I lies in a string, character literal or comment."
  (and attrs
       (let ((a (aref attrs i)))
         (or (= a +attr-comment+) (= a +attr-string+)))))
