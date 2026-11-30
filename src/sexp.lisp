;;;; sexp.lisp — moving and selecting by s-expression
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; With 'lisp' set, ( and ) move over s-expressions and { and } over
;;;; top-level forms, as in vi. [( and ]) leave the enclosing list, ]( enters
;;;; the next one. ie/ae select the element at the cursor, iF/aF the top-level
;;;; form. Everything here tells code from strings and comments with the lexer
;;;; in syntax.lisp, whether or not highlighting is switched on.
;;;;
;;;; An element is an atom, a string or a list together with its prefix
;;;; characters (' ` , ,@ #' #+ ...). A line starting with an open paren in
;;;; column 0 starts a top-level form.

(in-package #:lvi)

(defparameter +open-brackets+ "([{")
(defparameter +close-brackets+ ")]}")

(defun lisp-structure-p (ed)
  "True if the structural motions apply to the current buffer."
  (and (option :lisp) (member (buffer-kind (editor-buffer ed)) '(:file :repl))))

;;; A scanner: one line of text and its attributes at a time

(defstruct (lscan (:constructor make-lscan (buffer)))
  buffer (line -1) (text "") attrs)

(defun lscan-at (sc l)
  "Load line L. Returns its text."
  (unless (= l (lscan-line sc))
    (let* ((b (lscan-buffer sc))
           (s (line-text b l)))
      (setf (lscan-line sc) l
            (lscan-text sc) s
            (lscan-attrs sc) (lisp-line-attrs b l s))))
  (lscan-text sc))

(defun lscan-code-p (sc l c)
  "True if the character at L, C is code, not part of a string or comment."
  (lscan-at sc l)
  (not (syntax-literal-p (lscan-attrs sc) c)))

(defun lscan-bracket (sc l c brackets)
  "The character at L, C if it is one of BRACKETS in code."
  (let ((s (lscan-at sc l)))
    (and (< -1 c (length s))
         (find (char s c) brackets)
         (lscan-code-p sc l c)
         (char s c))))

(defun sx-skip-forward (sc l c)
  "First position at or after L, C that is neither blank nor in a comment, or NIL at the end."
  (let ((last (last-line (lscan-buffer sc))))
    (loop
      (let ((s (lscan-at sc l)))
        (cond ((>= c (length s))
               (when (>= l last) (return nil))
               (setf l (1+ l) c 0))
              ((blankp (char s c)) (incf c))
              ((let ((attrs (lscan-attrs sc)))
                 (and attrs (= (aref attrs c) +attr-comment+)))
               (incf c))
              ;; Without attributes (a REPL buffer) a semicolon still starts a comment.
              ((and (null (lscan-attrs sc)) (char= (char s c) #\;)) (setf c (length s)))
              (t (return (values l c))))))))

(defun sx-string-end (sc l c)
  "Position of the quote closing the string that opens at L, C."
  (let ((b (lscan-buffer sc)))
    (incf c)
    (loop
      (let ((s (lscan-at sc l)))
        (cond ((>= c (length s))
               (when (>= l (last-line b))
                 (return (values l (max 0 (1- (length s))))))
               (setf l (1+ l) c 0))
              ((char= (char s c) #\\) (incf c 2))
              ((char= (char s c) #\") (return (values l c)))
              (t (incf c)))))))

(defun sx-element-end (sc l c)
  "Position of the last character of the element that starts at L, C."
  (let* ((b (lscan-buffer sc))
         (s (lscan-at sc l))
         (n (length s))
         (ch (char s c)))
    (flet ((continues-at (j)
             ;; A prefix is followed directly by what it applies to.
             (and (< j n) (not (blankp (char s j))) (not (find (char s j) +close-brackets+)))))
      (cond
        ((and (char= ch #\") (or (null (lscan-attrs sc)) (not (lscan-code-p sc l c))))
         (sx-string-end sc l c))
        ((lscan-bracket sc l c +open-brackets+)
         (multiple-value-bind (ml mc) (find-matching-bracket b l c)
           (if ml (values ml mc) (eof-pos b))))
        ((find ch "'`,@")
         (if (continues-at (1+ c)) (sx-element-end sc l (1+ c)) (values l c)))
        ((and (char= ch #\#) (< (1+ c) n) (char= (char s (1+ c)) #\\))
         (values l (1- (max (min n (+ c 3)) (lisp-token-end s (min n (+ c 3)))))))
        ((and (char= ch #\#) (< (1+ c) n) (not (find (char s (1+ c)) ":|")))
         ;; #' #+ #. #p #( #1= ... : skip any digits and the dispatch character.
         (let ((j (1+ c)))
           (loop while (and (< j n) (digit-char-p (char s j))) do (incf j))
           (unless (and (< j n) (find (char s j) "(\"")) (incf j))
           (if (continues-at j) (sx-element-end sc l j) (values l (min (1- j) (1- n))))))
        (t (values l (1- (max (1+ c) (lisp-token-end s c)))))))))

(defun sx-enclosing-open (sc l c)
  "Position of the open bracket of the list containing L, C, or NIL at top level.
The search stops at an open paren in column 0."
  (let ((depth 0))
    (loop for line from l downto 0
          do (let ((s (lscan-at sc line)))
               (loop for col from (if (= line l) (min (1- c) (1- (length s))) (1- (length s))) downto 0
                     do (cond ((lscan-bracket sc line col +close-brackets+) (incf depth))
                              ((lscan-bracket sc line col +open-brackets+)
                               (if (zerop depth)
                                   (return-from sx-enclosing-open (values line col))
                                   (decf depth))
                               (when (zerop col) (return-from sx-enclosing-open nil)))))))
    nil))

(defun sx-toplevel-line (sc l)
  "The nearest line at or above L that starts a top-level form, or 0."
  (loop for line from l downto 0
        when (lscan-bracket sc line 0 "(") return line
        finally (return 0)))

(defun sx-map-elements (sc l c fn)
  "Call FN with (start-line start-col end-line end-col) for each element from
L, C on. Stops when FN returns true, returning that; at the bracket that closes
the list, returns NIL and the bracket's position."
  (loop
    (multiple-value-bind (sl scol) (sx-skip-forward sc l c)
      (unless sl (return (values nil nil nil)))
      (when (lscan-bracket sc sl scol +close-brackets+)
        (return (values nil sl scol)))
      (multiple-value-bind (el ec) (sx-element-end sc sl scol)
        (let ((r (funcall fn sl scol el ec)))
          (when r (return r)))
        (setf l el c (1+ ec))))))

(defun pos< (l1 c1 l2 c2) (or (< l1 l2) (and (= l1 l2) (< c1 c2))))
(defun pos<= (l1 c1 l2 c2) (or (< l1 l2) (and (= l1 l2) (<= c1 c2))))

(defun sx-container-start (sc l c)
  "Where the elements of the list containing L, C begin: (values line col open-line open-col).
At top level they begin at the form that starts at or above L, and there is no open bracket."
  (multiple-value-bind (ol oc) (sx-enclosing-open sc l c)
    (if ol
        (values ol (1+ oc) ol oc)
        (values (sx-toplevel-line sc l) 0 nil nil))))

;;; Motions

(defun sexp-forward (b l c)
  "Start of the next element, or the bracket closing the list when there is none."
  (let ((sc (make-lscan b)))
    (multiple-value-bind (il ic) (sx-container-start sc l c)
      (multiple-value-bind (found cl cc)
          (sx-map-elements sc il ic (lambda (sl scol el ec)
                                      (declare (ignore el ec))
                                      (and (pos< l c sl scol) (list sl scol))))
        (cond (found (values (first found) (second found)))
              (cl (values cl cc))
              (t (motion-failed)))))))

(defun sexp-backward (b l c)
  "Start of the element before L, C, or the bracket opening the list when there is none."
  (let ((sc (make-lscan b)))
    (multiple-value-bind (il ic ol oc) (sx-container-start sc l c)
      (loop
        (let ((prev nil))
          (sx-map-elements sc il ic (lambda (sl scol el ec)
                                      (declare (ignore el ec))
                                      (if (pos< sl scol l c)
                                          (progn (setf prev (list sl scol)) nil)
                                          t)))
          (cond (prev (return (values (first prev) (second prev))))
                (ol (return (values ol oc)))
                ((zerop il) (motion-failed))
                ;; At top level before the first element found: start a form earlier.
                (t (setf il (sx-toplevel-line sc (1- il)) ic 0))))))))

(defun toplevel-form-forward (b l)
  (let ((sc (make-lscan b)))
    (loop for line from (1+ l) to (last-line b)
          when (lscan-bracket sc line 0 "(") return (values line 0)
          finally (return (eof-pos b)))))

(defun toplevel-form-backward (b l c)
  (let ((sc (make-lscan b)))
    (loop for line from (if (plusp c) l (1- l)) downto 0
          when (lscan-bracket sc line 0 "(") return (values line 0)
          finally (return (values 0 0)))))

(defmacro define-lisp-motion (name key (b line col) doc &body lisp-body)
  "Rebind the motion on KEY: with 'lisp' set it runs LISP-BODY COUNT times, else
what it did before. DOC is its documentation string."
  (let ((old (gensym "OLD")))
    `(let ((,old (motion-fn (find-motion ,key))))
       (defmotion ,name (,key) (:jump t) (ed ,line ,col count char)
         ,doc
         (if (lisp-structure-p ed)
             (let ((,b (editor-buffer ed)))
               (dotimes (i (or count 1))
                 (multiple-value-setq (,line ,col) (progn ,@lisp-body)))
               (values ,line ,col))
             (funcall ,old ed ,line ,col count char))))))

(define-lisp-motion sentence-or-sexp-forward ")" (b line col)
  "Forward to the start of the next sentence; with 'lisp', of the next element.
With 'lisp' set an element is an atom, string or list with its prefix ('x #'f
,@body), and after the last one the motion goes to the bracket closing the list."
  (sexp-forward b line col))
(define-lisp-motion sentence-or-sexp-backward "(" (b line col)
  "Back to the start of the sentence; with 'lisp', of the element.
With 'lisp' set it goes to the start of the element under the cursor, then
of the one before, then to the bracket opening the list."
  (sexp-backward b line col))
(define-lisp-motion paragraph-or-form-forward "}" (b line col)
  "Forward to the blank line after the paragraph; with 'lisp', to the next top-level form.
A top-level form begins with an open bracket in the first column."
  (toplevel-form-forward b line))
(define-lisp-motion paragraph-or-form-backward "{" (b line col)
  "Back to the blank line before the paragraph; with 'lisp', to the start of the top-level form.
From the start of a top-level form it goes to the one before."
  (toplevel-form-backward b line col))

(defun enclosing-open-or-lose (sc l c)
  (multiple-value-bind (ol oc) (sx-enclosing-open sc l c)
    (unless ol (motion-failed))
    (values ol oc)))

(defmotion list-start ("[(") (:jump t) (ed line col count)
  "To the bracket that opens the list the cursor is in; a count goes out that many lists."
  (let ((sc (make-lscan (editor-buffer ed))))
    (dotimes (i (or count 1))
      (multiple-value-setq (line col) (enclosing-open-or-lose sc line col)))
    (values line col)))

(defmotion list-end ("])") (:jump t) (ed line col count)
  "To the bracket that closes the list the cursor is in; a count goes out that many lists."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b))
         (count (or count 1)))
    ;; On an open bracket the first list left is its own.
    (if (lscan-bracket sc line col +open-brackets+)
        (decf count)
        (progn (multiple-value-setq (line col) (enclosing-open-or-lose sc line col))
               (decf count)))
    (dotimes (i count)
      (multiple-value-setq (line col) (enclosing-open-or-lose sc line col)))
    (multiple-value-bind (ml mc) (find-matching-bracket b line col)
      (unless ml (motion-failed))
      (values ml mc))))

(defmotion list-enter ("](") (:jump t) (ed line col count)
  "Into the list under the cursor, or the next one: to its first element."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b)))
    (dotimes (i (or count 1))
      ;; The list under the cursor, or else the next one in this list.
      (unless (lscan-bracket sc line col +open-brackets+)
        (loop
          (multiple-value-bind (nl nc) (next-pos b line col)
            (unless nl (motion-failed))
            (setf line nl col nc)
            (cond ((lscan-bracket sc line col +open-brackets+) (return))
                  ((lscan-bracket sc line col +close-brackets+) (motion-failed))))))
      (multiple-value-bind (il ic) (sx-skip-forward sc line (1+ col))
        (unless il (motion-failed))
        (setf line il col ic)))
    (values line col)))

;;; Text objects

(defun element-object (ed line col count around)
  "The element at the cursor (or the next one, from white space), COUNT of them."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b))
         (count (or count 1))
         (first nil) (last nil))
    ;; On a closing bracket, the element is the list it closes.
    (when (lscan-bracket sc line col +close-brackets+)
      (multiple-value-bind (ml mc) (find-matching-bracket b line col)
        (when ml (setf line ml col mc))))
    (multiple-value-bind (il ic) (sx-container-start sc line col)
      (sx-map-elements sc il ic
                       (lambda (sl scol el ec)
                         (when (or first (pos<= line col el ec))
                           (unless first (setf first (list sl scol)))
                           (setf last (list el ec))
                           (zerop (decf count))))))
    (unless first (motion-failed))
    (let ((start (pos-offset b (first first) (second first)))
          (end (1+ (pos-offset b (first last) (second last)))))
      (when around
        (let ((trailing (loop for off from end below (line-end b (first last))
                              while (blankp (buffer-char b off))
                              finally (return off))))
          (if (> trailing end)
              (setf end trailing)
              (loop while (and (> start (line-start b (first first)))
                               (blankp (buffer-char b (1- start))))
                    do (decf start)))))
      (make-char-region b start end))))

(deftextobject inner-element ("ie") (ed line col count)
  "The Lisp element under the cursor, or the next one: an atom, string or list with its prefix.
A count takes that many elements."
  (element-object ed line col count nil))
(deftextobject an-element ("ae") (ed line col count)
  "The Lisp element under the cursor with the blanks after it, or else those before it."
  (element-object ed line col count t))

(defun top-form-object (ed line col around)
  "The top-level form at the cursor, or the next one from between forms."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b))
         (form (sx-map-elements sc (sx-toplevel-line sc line) 0
                                (lambda (sl scol el ec)
                                  (and (pos<= line col el ec) (list sl scol el ec))))))
    (unless form (motion-failed))
    (destructuring-bind (sl scol el ec) form
      (if around
          (let ((end el))
            (loop while (and (< end (last-line b)) (string-blank-p (line-text b (1+ end))))
                  do (incf end))
            (make-line-region b sl end))
          (make-char-region b (pos-offset b sl scol) (1+ (pos-offset b el ec)))))))

(deftextobject inner-top-form ("iF") (ed line col count)
  "The top-level form the cursor is in, from its open bracket to its close."
  (top-form-object ed line col nil))
(deftextobject a-top-form ("aF") (ed line col count)
  "The lines of the top-level form the cursor is in, with the blank lines after it."
  (top-form-object ed line col t))

;;; Bracket text objects that ignore brackets in strings and comments

(defun find-enclosing-code (b off open close count)
  "Like FIND-ENCLOSING for a cursor in code, counting only brackets in code.
Returns NIL when the buffer is not Lisp or the cursor is in a string or comment."
  (when (lisp-aware-p b)
    (multiple-value-bind (l c) (offset-pos b off)
      (let ((sc (make-lscan b))
            (count (or count 1)))
        (when (or (>= c (length (lscan-at sc l))) (lscan-code-p sc l c))
          (let ((ol l) (oc c)
                (found (if (lscan-bracket sc l c (string open)) 1 0)))
            (loop while (< found count) do
              (let ((depth 0) (hit nil))
                (loop for line from ol downto 0
                      until hit
                      do (let ((s (lscan-at sc line)))
                           (loop for col from (if (= line ol) (min (1- oc) (1- (length s))) (1- (length s)))
                                 downto 0
                                 do (cond ((lscan-bracket sc line col (string close)) (incf depth))
                                          ((lscan-bracket sc line col (string open))
                                           (if (zerop depth)
                                               (progn (setf hit (list line col)) (return))
                                               (decf depth)))))))
                (unless hit (motion-failed))
                (setf ol (first hit) oc (second hit))
                (incf found)))
            (multiple-value-bind (ml mc) (find-matching-bracket b ol oc)
              (unless ml (motion-failed))
              (values (pos-offset b ol oc) (pos-offset b ml mc)))))))))
