;;;; sform.lisp — searching and rewriting Lisp code by its structure
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;;   :sgrep (if ?c ?x nil)                    find every form of that shape
;;;;   :sreplace (if ?c ?x nil) => (when ?c ?x) rewrite them
;;;;
;;;; A pattern is Lisp code. It matches a form with the same elements, however
;;;; the form is spaced, broken over lines or commented. In a pattern:
;;;;
;;;;   ?name      matches any one element; the same name again must match the same text
;;;;   ?name...   matches any number of elements, none included (the rest of a body)
;;;;   ?_  ?_...  match without being remembered
;;;;
;;;; Symbols match without regard to case; strings and characters exactly.
;;;; The code is not read by the Lisp reader, so nothing is interned or
;;;; evaluated, and what a variable matched is put back as it was written.
;;;; Forms inside a rewritten form are rewritten too.

(in-package #:lvi)

(defstruct (sform (:constructor make-sform (kind start body end &optional children)))
  "An element of Lisp text: START..END in the string, BODY where it begins after
its prefix ('x #'f ,@body). KIND is :atom or :list."
  kind start body end children)

;;; Reading the structure of a string

(defun sform-skip (s i end)
  "Index of the next character of S from I that is not white space or comment."
  (loop
    (cond ((>= i end) (return end))
          ((member (char s i) '(#\Space #\Tab #\Newline #\Return #\Page)) (incf i))
          ((char= (char s i) #\;)
           (setf i (or (position #\Newline s :start i :end end) end)))
          ((and (char= (char s i) #\#) (< (1+ i) end) (char= (char s (1+ i)) #\|))
           (let ((depth 1) (j (+ i 2)))
             (loop while (and (< j end) (plusp depth)) do
               (cond ((and (char= (char s j) #\|) (< (1+ j) end) (char= (char s (1+ j)) #\#))
                      (decf depth) (incf j 2))
                     ((and (char= (char s j) #\#) (< (1+ j) end) (char= (char s (1+ j)) #\|))
                      (incf depth) (incf j 2))
                     (t (incf j))))
             (setf i j)))
          (t (return i)))))

(defun sform-atom-end (s i end)
  (loop while (and (< i end)
                   (not (find (char s i) " ()[]{}\";'`,"))
                   (not (member (char s i) '(#\Tab #\Newline #\Return #\Page))))
        do (incf i (if (and (char= (char s i) #\\) (< (1+ i) end)) 2 1)))
  (min i end))

(defun parse-sform (s i end)
  "Read one element of S at I, which is not white space. Returns the element and the index after it."
  (let ((start i))
    ;; Prefixes: quote, backquote, comma, comma-at, and #' or # before a list.
    (loop
      (cond ((>= i end) (return))
            ((find (char s i) "'`") (incf i))
            ((char= (char s i) #\,)
             (incf i)
             (when (and (< i end) (char= (char s i) #\@)) (incf i)))
            ((and (char= (char s i) #\#) (< (1+ i) end) (find (char s (1+ i)) "'("))
             (incf i (if (char= (char s (1+ i)) #\') 2 1)))
            (t (return))))
    (when (>= i end)
      (return-from parse-sform (values (make-sform :atom start start end) end)))
    (let ((ch (char s i)))
      (cond
        ((find ch "([{")
         (let ((children '()) (j (1+ i)))
           (loop
             (setf j (sform-skip s j end))
             (cond ((>= j end) (return))
                   ((find (char s j) ")]}") (incf j) (return))
                   (t (multiple-value-bind (child next) (parse-sform s j end)
                        (push child children)
                        (setf j next)))))
           (values (make-sform :list start i j (nreverse children)) j)))
        ((char= ch #\")
         (let ((j (1+ i)))
           (loop while (and (< j end) (char/= (char s j) #\"))
                 do (incf j (if (char= (char s j) #\\) 2 1)))
           (let ((j (min end (1+ j))))
             (values (make-sform :atom start i j) j))))
        ((and (char= ch #\#) (< (1+ i) end) (char= (char s (1+ i)) #\\))
         (let ((j (sform-atom-end s (min end (+ i 3)) end)))
           (values (make-sform :atom start i j) j)))
        ((find ch ")]}")
         ;; A bracket that closes nothing is an atom of its own.
         (values (make-sform :atom start i (1+ i)) (1+ i)))
        (t (let ((j (max (1+ i) (sform-atom-end s i end))))
             (values (make-sform :atom start i j) j)))))))

(defun parse-sforms (s &optional (start 0) (end (length s)))
  "The elements of S, in order."
  (let ((forms '()) (i start))
    (loop
      (setf i (sform-skip s i end))
      (when (>= i end) (return))
      (multiple-value-bind (form next) (parse-sform s i end)
        (push form forms)
        (setf i next)))
    (nreverse forms)))

;;; Patterns

(defun sform-text (s f) (subseq s (sform-start f) (sform-end f)))
(defun sform-prefix (s f) (subseq s (sform-start f) (sform-body f)))
(defun sform-body-text (s f) (subseq s (sform-body f) (sform-end f)))

(defun pattern-variable (s f)
  "If element F of pattern S is a variable: (values name rest-p), NAME NIL for ?_."
  (when (eq (sform-kind f) :atom)
    (let ((text (sform-body-text s f)))
      (when (and (> (length text) 1) (char= (char text 0) #\?))
        (let* ((rest (and (> (length text) 4) (string= "..." text :start2 (- (length text) 3))))
               (name (subseq text 1 (if rest (- (length text) 3) (length text)))))
          (values (if (string= name "_") nil (string-downcase name)) rest t))))))

(defun squeeze-blanks (text)
  (cl-ppcre:regex-replace-all "\\s+" text " "))

(defun atom-text-equal (a b)
  (if (and (plusp (length a)) (or (char= (char a 0) #\") (string-prefix-p "#\\" a)))
      (string= a b)
      (string-equal a b)))

(defun sform-match (ps p s f bindings)
  "Match element P of pattern string PS against element F of string S.
Returns the bindings, an alist of name -> list of elements, or :fail."
  (multiple-value-bind (name rest variable) (pattern-variable ps p)
    (declare (ignore rest))
    (cond
      ((not (string= (sform-prefix ps p) (sform-prefix s f))) :fail)
      (variable (bind-variable name (list (strip-prefix f)) s bindings))
      ((eq (sform-kind p) :atom)
       (if (and (eq (sform-kind f) :atom)
                (atom-text-equal (sform-body-text ps p) (sform-body-text s f)))
           bindings
           :fail))
      ((eq (sform-kind f) :list)
       (sform-match-sequence ps (sform-children p) s (sform-children f) bindings))
      (t :fail))))

(defun strip-prefix (f)
  "F without its prefix, which the pattern spelled out."
  (if (= (sform-start f) (sform-body f))
      f
      (make-sform (sform-kind f) (sform-body f) (sform-body f) (sform-end f) (sform-children f))))

(defun elements-text (s elements)
  (if elements
      (squeeze-blanks (subseq s (sform-start (first elements)) (sform-end (car (last elements)))))
      ""))

(defun bind-variable (name elements s bindings)
  (let ((old (and name (assoc name bindings :test #'string=))))
    (cond ((null name) bindings)
          ((null old) (acons name elements bindings))
          ((string= (elements-text s (cdr old)) (elements-text s elements)) bindings)
          (t :fail))))

(defun sform-match-sequence (ps patterns s forms bindings)
  (cond
    ((null patterns) (if (null forms) bindings :fail))
    (t
     (multiple-value-bind (name rest variable) (pattern-variable ps (first patterns))
       (if (and variable rest)
           ;; As few elements as lets what follows match.
           (loop for k from 0 to (length forms)
                 do (let ((b (bind-variable name (subseq forms 0 k) s bindings)))
                      (unless (eq b :fail)
                        (let ((r (sform-match-sequence ps (rest patterns) s (nthcdr k forms) b)))
                          (unless (eq r :fail) (return r)))))
                 finally (return :fail))
           (if (null forms)
               :fail
               (let ((b (sform-match ps (first patterns) s (first forms) bindings)))
                 (if (eq b :fail)
                     :fail
                     (sform-match-sequence ps (rest patterns) s (rest forms) b)))))))))

(defun parse-pattern (text what)
  "The one element TEXT holds."
  (let ((forms (parse-sforms text)))
    (unless (and forms (null (rest forms)))
      (ex-error "~A must be one form: ~A" what (if forms "wrap several in a list" "none given")))
    (first forms)))

(defun map-sforms (fn forms)
  "Call FN on every element of FORMS and of the lists in them, outermost first."
  (dolist (f forms)
    (funcall fn f)
    (map-sforms fn (sform-children f))))

;;; Rewriting

(defun column-in (s i)
  "The column of index I in string S."
  (- i (let ((nl (position #\Newline s :end i :from-end t))) (if nl (1+ nl) 0))))

(defun shift-continuation-lines (text delta)
  "TEXT with the indentation of every line after the first changed by DELTA columns."
  (if (or (zerop delta) (not (find #\Newline text)))
      text
      (let ((lines (split-lines text)))
        (join-lines
         (cons (first lines)
               (mapcar (lambda (line)
                         (let ((lead (leading-blank-count line)))
                           (cond ((string-blank-p line) line)
                                 ((plusp delta)
                                  (concatenate 'string (make-string delta :initial-element #\Space) line))
                                 (t (subseq line (min lead (- delta)))))))
                       (rest lines)))))))

(defstruct rewriter
  source          ; the text being rewritten
  pattern-text pattern
  template-text template-variables   ; ((start end name rest) ...) in order
  (count 0)
  (breaks 0))     ; elements put on a line of their own, marked for indenting

;; An element that began a line in the form matched begins one in the
;; replacement too. It is written between these marks, and once the text is in
;; the buffer INDENT-MARKED-ELEMENTS gives it the indentation of its new place.
(defparameter +mark-start+ (code-char #xE000))
(defparameter +mark-end+ (code-char #xE001))

(defun begins-line-p (s i)
  "True if only blanks lie between index I of S and the start of its line, which is not the first."
  (let ((nl (position #\Newline s :end i :from-end t)))
    (and nl (every #'blankp (subseq s (1+ nl) i)))))

(defun template-variables (text template)
  (let ((variables '()))
    (map-sforms (lambda (f)
                  (multiple-value-bind (name rest variable) (pattern-variable text f)
                    (when variable
                      (unless name (ex-error "?_ stands for nothing in a replacement"))
                      (push (list (sform-body f) (sform-end f) name rest) variables))))
                (list template))
    (sort variables #'< :key #'first)))

(defun rewrite-sform (rw f)
  "The text of element F with every match in it rewritten, as if it began where it does now."
  (let* ((s (rewriter-source rw))
         (bindings (sform-match (rewriter-pattern-text rw) (rewriter-pattern rw) s f '())))
    (cond
      ((not (eq bindings :fail))
       (incf (rewriter-count rw))
       (instantiate-template rw bindings (column-in s (sform-start f))))
      ((sform-children f) (rewrite-children rw f (sform-start f) (sform-end f)))
      (t (sform-text s f)))))

(defun rewrite-children (rw f start end)
  "Text START..END of the source, which lies in list F, with F's elements rewritten."
  (let ((s (rewriter-source rw)))
    (with-output-to-string (out)
      (let ((pos start))
        (dolist (child (sform-children f))
          (when (and (>= (sform-start child) start) (<= (sform-end child) end))
            (write-string s out :start pos :end (sform-start child))
            (write-string (rewrite-sform rw child) out)
            (setf pos (sform-end child))))
        (write-string s out :start pos :end end)))))

(defun rewrite-elements (rw elements)
  "The text from the first of ELEMENTS, which follow one another, to the last, rewritten."
  (let ((s (rewriter-source rw)))
    (with-output-to-string (out)
      (loop for (e next) on elements
            do (write-string (rewrite-sform rw e) out)
               (when next (write-string s out :start (sform-end e) :end (sform-start next)))))))

(defun instantiate-template (rw bindings column)
  "The replacement with its variables filled in, for a form that began at COLUMN."
  (let* ((text (rewriter-template-text rw))
         (s (rewriter-source rw))
         (out (make-string-output-stream))
         (so-far "")
         (pos 0))
    (flet ((put (string)
             (write-string string out)
             (setf so-far (concatenate 'string so-far string))))
      (dolist (v (rewriter-template-variables rw))
        (destructuring-bind (start end name rest) v
          (declare (ignore rest))
          (let ((elements (cdr (or (assoc name bindings :test #'string=)
                                   (ex-error "?~A is in the replacement but not in the pattern" name))))
                (literal (subseq text pos start)))
            (cond
              ((and elements (plusp (length literal))
                    (blankp (char literal (1- (length literal))))
                    (begins-line-p s (sform-start (first elements))))
               (incf (rewriter-breaks rw))
               (put (string-right-trim '(#\Space #\Tab) literal))
               (put (format nil "~%~A~C~A~C"
                            (make-string (column-in s (sform-start (first elements)))
                                         :initial-element #\Space)
                            +mark-start+ (rewrite-elements rw elements) +mark-end+)))
              (elements
               (put literal)
               (let ((here (if (find #\Newline so-far)
                               (column-in so-far (length so-far))
                               (+ column (length so-far)))))
                 (put (shift-continuation-lines
                       (rewrite-elements rw elements)
                       (- here (column-in s (sform-start (first elements))))))))
              ;; Nothing matched: the blanks before the variable go too.
              (t (put (string-right-trim '(#\Space #\Tab #\Newline) literal))))
            (setf pos end))))
      (put (subseq text pos)))
    (get-output-stream-string out)))

(defun find-mark (b char from-line)
  "(values line col) of the first CHAR at or below FROM-LINE."
  (let ((found (map-lines b (lambda (l text)
                              (let ((c (position char text)))
                                (and c (cons l c))))
                          from-line (last-line b))))
    (and found (values (car found) (cdr found)))))

(defun indent-marked-elements (b from-line count)
  "Take the marks out of the COUNT elements marked at or below FROM-LINE, top
to bottom, and move each element's lines to where the line it begins belongs."
  (dotimes (i count)
    (multiple-value-bind (l c) (find-mark b +mark-start+ from-line)
      (unless l (return))
      ;; The end mark of this element: the first that closes more than is open.
      (let* ((start (pos-offset b l c))
             (end (let ((depth 0))
                    (loop for off from (1+ start) below (buffer-length b)
                          for ch = (buffer-char b off)
                          do (cond ((char= ch +mark-start+) (incf depth))
                                   ((char= ch +mark-end+)
                                    (when (zerop depth) (return off))
                                    (decf depth)))
                          finally (return nil)))))
        (when end (buffer-replace b end (1+ end) ""))
        (buffer-replace b start (1+ start) "")
        (let* ((last (if end (offset-line b (1- end)) l))
               (st (make-lstate)))
          (loop for k from (if (plusp l) (toplevel-start b (1- l)) 0) below l
                do (lisp-scan-line st k (line-text b k)))
          (let ((indent (lisp-line-indent st)))
            (when indent
              (let ((delta (- indent (indent-width (line-text b l)))))
                (unless (zerop delta)
                  (loop for k from l to last
                        for text = (line-text b k)
                        unless (string-blank-p text)
                          do (set-line-indent b k (max 0 (+ (indent-width text) delta)))))))))))))

;;; Commands

(defun sform-range-text (ed inv)
  "(values text start-offset) of the lines the command acts on."
  (let* ((b (editor-buffer ed))
         (l1 (exinv-line1 inv)) (l2 (exinv-line2 inv)))
    (when (large-rope-p (buffer-text b)) (ex-error "The file is too large to read as Lisp"))
    (values (lines-text b l1 l2) (line-start b l1))))

(defun sform-matches (pattern-text text)
  "The elements of TEXT that match the pattern, outermost first, in order."
  (let ((pattern (parse-pattern pattern-text "The pattern"))
        (matches '()))
    (map-sforms (lambda (f)
                  (poll-interrupt)
                  (unless (eq :fail (sform-match pattern-text pattern text f '()))
                    (push f matches)))
                (parse-sforms text))
    (nreverse matches)))

(defex "sgrep" (:abbrev "sg" :args "pattern" :bang t :bar nil :default :all) (ed inv)
  "Find the Lisp forms shaped like a pattern, in the buffer or a range.
A pattern is Lisp code: ?x matches any one element (the same name again, the
same text), ?x... any number of elements, ?_ and ?_... either without being
remembered. Spacing, line breaks and comments do not matter; symbols match
without regard to case. The matches become the match list (:cnext, :clist),
and the cursor goes to the first; ! lists them."
  (let ((pattern (trim-blanks (exinv-args inv)))
        (b (editor-buffer ed)))
    (when (string= pattern "") (ex-error "Usage: sgrep pattern, such as (if ?test ?then nil)"))
    (multiple-value-bind (text start) (sform-range-text ed inv)
      (let ((matches (or (sform-matches pattern text)
                         (ex-error "No form matches ~A" pattern)))
            (path (and (buffer-pathname b) (absolute-namestring (buffer-pathname b)))))
        (show-locations
         ed
         (loop for f in matches
               collect (multiple-value-bind (l c) (offset-pos b (+ start (sform-start f)))
                         (make-loc :label (trim-blanks (first (split-lines (sform-text text f))))
                                   :buffer b :path path :line l :col c)))
         (format nil "~D form~:P like ~A" (length matches) pattern)
         (exinv-bang inv))))))

(defun split-rewrite-arguments (args)
  (let ((arrow (or (search " => " args)
                   (ex-error "Usage: sreplace pattern => replacement"))))
    (values (trim-blanks (subseq args 0 arrow)) (trim-blanks (subseq args (+ arrow 4))))))

(defex "sreplace" (:abbrev "srep" :args "pattern => replacement" :bar nil :default :all) (ed inv)
  "Rewrite the Lisp forms shaped like a pattern: (if ?c ?x nil) => (when ?c ?x).
The pattern is as for :sgrep, and the replacement names its variables. What a
variable matched is put back as it was written. Forms inside a rewritten
form are rewritten too, and an element that began a line still begins one, at
the indentation of its new place. It is one undo step."
  (multiple-value-bind (pattern-text template-text) (split-rewrite-arguments (exinv-args inv))
    (multiple-value-bind (text start) (sform-range-text ed inv)
      (let* ((b (editor-buffer ed))
             (template (parse-pattern template-text "The replacement"))
             (rw (make-rewriter :source text
                                :pattern-text pattern-text
                                :pattern (parse-pattern pattern-text "The pattern")
                                :template-text template-text
                                :template-variables (template-variables template-text template)))
             (first-change nil))
        ;; One top-level form at a time, last first so offsets before it hold.
        (dolist (f (reverse (parse-sforms text)))
          (check-interrupt)
          (setf (rewriter-breaks rw) 0)
          (let ((before (rewriter-count rw))
                (new (rewrite-sform rw f)))
            (when (> (rewriter-count rw) before)
              (buffer-replace b (+ start (sform-start f)) (+ start (sform-end f)) new)
              (indent-marked-elements b (offset-line b (+ start (sform-start f))) (rewriter-breaks rw))
              (setf first-change (+ start (sform-start f))))))
        (when (zerop (rewriter-count rw)) (ex-error "No form matches ~A" pattern-text))
        (goto-offset ed first-change)
        (set-message ed "~D form~:P rewritten" (rewriter-count rw))))))
