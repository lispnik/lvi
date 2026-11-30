;;;; reformat.lisp — = (reindent) and gq (format text)
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; = uses 'equalprg' when set, the Lisp indenter when 'lisp' is set (it is set
;;;; automatically for Lisp files), and otherwise a bracket-based indenter.

(in-package #:lvi)

;;; Lisp indentation

(defstruct lframe
  col           ; screen column of the open paren
  line          ; line it is on
  (count 0)     ; elements seen so far
  first         ; operator name (lowercase string), or :list :atom :string :quote
  first-col
  second-col)   ; column of the second element if it is on the paren's line

(defstruct lstate (stack '()) in-string (block-depth 0))

(defun lisp-delimiter-p (ch)
  (or (blankp ch) (find ch "()\";'`,")))

(defun lisp-body-form-p (name)
  (let* ((colon (position #\: name :from-end t))
         (name (if colon (subseq name (1+ colon)) name)))
    (or (string-prefix-p "def" name)
        (string-prefix-p "with-" name)
        (string-prefix-p "do-" name)
        (member name (split-sequence-commas (option :lispwords)) :test #'string=))))

(defun split-sequence-commas (s)
  (loop with start = 0
        for pos = (position #\, s :start start)
        collect (string-downcase (trim-blanks (subseq s start pos)))
        while pos do (setf start (1+ pos))))

(defun lisp-scan-line (st line s)
  "Advance the parse state ST over line text S (line number LINE)."
  (let* ((n (length s))
         (vcols (let ((v (make-array (1+ n))) (col 0))
                  (dotimes (i n) (setf (aref v i) col) (incf col (char-width (char s i) col)))
                  (setf (aref v n) col)
                  v))
         (i 0)
         (prefix nil))
    (labels ((next-is (ch) (and (< (1+ i) n) (char= (char s (1+ i)) ch)))
             (note (col kind name)
               (let ((f (first (lstate-stack st))))
                 (when f
                   (incf (lframe-count f))
                   (case (lframe-count f)
                     (1 (setf (lframe-first f) (or name kind) (lframe-first-col f) col))
                     (2 (when (= line (lframe-line f)) (setf (lframe-second-col f) col)))))))
             (element (kind name)
               (unless prefix (note (aref vcols i) kind name))
               (setf prefix nil)))
      (loop while (< i n) do
        (let ((ch (char s i)))
          (cond
            ((lstate-in-string st)
             (cond ((char= ch #\\) (incf i 2))
                   ((char= ch #\") (setf (lstate-in-string st) nil) (incf i))
                   (t (incf i))))
            ((plusp (lstate-block-depth st))
             (cond ((and (char= ch #\|) (next-is #\#)) (decf (lstate-block-depth st)) (incf i 2))
                   ((and (char= ch #\#) (next-is #\|)) (incf (lstate-block-depth st)) (incf i 2))
                   (t (incf i))))
            ((char= ch #\;) (return))
            ((blankp ch) (incf i))
            ((and (char= ch #\#) (next-is #\|)) (incf (lstate-block-depth st)) (incf i 2))
            ((char= ch #\")
             (element :string nil)
             (setf (lstate-in-string st) t)
             (incf i))
            ((char= ch #\()
             (element :list nil)
             (push (make-lframe :col (aref vcols i) :line line) (lstate-stack st))
             (incf i))
            ((char= ch #\))
             (pop (lstate-stack st))
             (setf prefix nil)
             (incf i))
            ((find ch "'`,@")
             (unless prefix (note (aref vcols i) :quote nil) (setf prefix t))
             (incf i))
            ((and (char= ch #\#) (next-is #\\))
             (element :atom nil)
             (setf i (min n (+ i 3)))
             (loop while (and (< i n) (not (lisp-delimiter-p (char s i)))) do (incf i)))
            ((char= ch #\#)
             (unless prefix (note (aref vcols i) :quote nil) (setf prefix t))
             (incf i)
             ;; Skip the dispatch character (#' #+ #. ...), but let #( open a list.
             (when (and (< i n) (not (find (char s i) "(\""))) (incf i)))
            (t
             (let ((start i))
               (loop while (and (< i n) (not (lisp-delimiter-p (char s i))))
                     do (incf i (if (char= (char s i) #\\) 2 1)))
               (setf i (min i n))
               (let ((saved i))
                 (setf i start)
                 (element :atom (string-downcase (subseq s start saved)))
                 (setf i saved))))))))))

(defun lisp-line-indent (st)
  "Indentation for a line starting in state ST, or NIL to leave it alone."
  (let ((f (first (lstate-stack st))))
    (cond ((or (lstate-in-string st) (plusp (lstate-block-depth st))) nil)
          ((null f) 0)
          (t (let ((op (lframe-first f)))
               (cond ((and (stringp op) (lisp-body-form-p op)) (+ (lframe-col f) 2))
                     ((and (stringp op) (or (char= (char op 0) #\:) (digit-char-p (char op 0))))
                      (lframe-first-col f))
                     ((lframe-second-col f))
                     ((and (lframe-first-col f) (not (stringp op))) (lframe-first-col f))
                     (t (1+ (lframe-col f)))))))))

(defun toplevel-start (b line)
  (loop for l from line downto 0
        for s = (line-text b l)
        when (and (plusp (length s)) (char= (char s 0) #\()) return l
        finally (return 0)))

(defun set-line-indent (b line cols)
  (let* ((s (line-text b line))
         (new (reindent s cols)))
    (unless (string= s new)
      (buffer-replace b (line-start b line) (line-end b line) new))))

(defun lisp-indent-lines (ed l1 l2)
  (let ((b (editor-buffer ed))
        (st (make-lstate)))
    ;; Start at a top-level form above L1: L1 itself is being reindented.
    (loop for l from (if (plusp l1) (toplevel-start b (1- l1)) 0) to l2
          do (when (and (>= l l1) (not (string-blank-p (line-text b l))))
               (let ((ind (lisp-line-indent st)))
                 (when ind (set-line-indent b l ind))))
             (lisp-scan-line st l (line-text b l)))))

;;; Bracket indentation (everything that is not Lisp)

(defun bracket-indent-lines (ed l1 l2)
  (let ((b (editor-buffer ed))
        (sw (option :shiftwidth)))
    (loop for l from l1 to l2
          for s = (line-text b l)
          unless (string-blank-p s)
            do (let ((prev (loop for p from (1- l) downto 0
                                 unless (string-blank-p (line-text b p)) return p)))
                 (when prev
                   (let* ((ps (string-right-trim " 	" (line-text b prev)))
                          (base (indent-width ps))
                          (base (if (find (char ps (1- (length ps))) "{([") (+ base sw) base))
                          (trimmed (string-left-trim " 	" s))
                          (base (if (find (char trimmed 0) "})]") (- base sw) base)))
                     (set-line-indent b l (max 0 base))))))))

(defun reindent-lines (ed l1 l2)
  (let ((prg (option :equalprg)))
    (cond ((plusp (length prg)) (filter-lines ed l1 l2 prg))
          ((option :lisp) (lisp-indent-lines ed l1 l2))
          (t (bracket-indent-lines ed l1 l2)))
    (goto-line-first-nonblank ed l1)
    (report-lines ed (1+ (- l2 l1)) "indented")))

(defoperator reindent ("=") (ed region register)
  "Indent lines: == does the line.
With 'equalprg' the lines go through that program; with 'lisp' they are
indented as Lisp, honouring 'lispwords'; otherwise by their brackets."
  (reindent-lines ed (region-start-line region) (region-end-line region)))

(defvisual visual-reindent ("=") () (ed region cmd)
  "Indent the selected lines, as = does."
  (reindent-lines ed (region-start-line region) (region-end-line region)))

(defparameter *lisp-file-types* '("lisp" "lsp" "cl" "asd" "el" "scm" "ss" "rkt" "clj" "fnl" "jl"))

(defun lisp-file-type-p (path)
  (let ((type (pathname-type (pathname path))))
    (and type (member (string-downcase type) *lisp-file-types* :test #'string=) t)))

(defun detect-file-type (path)
  (setf (option :lisp) (lisp-file-type-p path)))

;;; gq: format text

(defun comment-prefix (s)
  "Leading whitespace plus a comment leader (; # // -- % *) and one space, if any."
  (let ((end (nth-value 1 (cl-ppcre:scan "^[ \\t]*(?:(?:;+|#+|//+|--+|%+|\\*)[ \\t]?)?" s))))
    (subseq s 0 (or end 0))))

(defun leader-of (prefix) (string-trim " 	" prefix))

(defun format-paragraph (lines width)
  "Reflow LINES (strings) to WIDTH. Returns the new lines."
  (let* ((p1 (comment-prefix (first lines)))
         (leader (leader-of p1))
         (p2 (if (rest lines) (comment-prefix (second lines)) p1))
         (same-leader (every (lambda (l) (string= (leader-of (comment-prefix l)) leader)) lines))
         (first-prefix (if same-leader p1 (leading-whitespace (first lines))))
         (rest-prefix (if same-leader
                          (if (string= leader "") (leading-whitespace (or (second lines) (first lines))) p2)
                          (leading-whitespace (first lines))))
         (words (loop for l in lines
                      for body = (subseq l (length (if same-leader (comment-prefix l) (leading-whitespace l))))
                      append (split-sequence-blanks body)))
         (out '())
         (current nil))
    (dolist (w words)
      (let ((prefix (if out rest-prefix first-prefix)))
        (cond ((null current) (setf current (concatenate 'string prefix w)))
              ((<= (+ (string-display-width current) 1 (string-display-width w)) width)
               (setf current (concatenate 'string current " " w)))
              (t (push current out)
                 (setf current (concatenate 'string rest-prefix w))))))
    (when current (push current out))
    (or (nreverse out) (list (string-right-trim " 	" first-prefix)))))

(defun format-lines (ed l1 l2)
  (let* ((b (editor-buffer ed))
         (width (let ((tw (option :textwidth))) (if (plusp tw) tw 79)))
         (lines (loop for l from l1 to l2 collect (line-text b l)))
         (out '())
         (para '()))
    (flet ((flush ()
             (when para
               (setf out (append out (format-paragraph (nreverse para) width))
                     para '()))))
      (dolist (s lines)
        (if (or (string-blank-p s) (string-blank-p (subseq s (length (comment-prefix s)))))
            (progn (flush) (setf out (append out (list s))))
            (push s para)))
      (flush))
    (buffer-replace b (line-start b l1) (line-end b l2) (join-lines out))
    (goto-line-first-nonblank ed (+ l1 (length out) -1))))

(defoperator format-text ("gq") (ed region register)
  "Reflow paragraphs to 'textwidth' (79 if it is 0); gqq does the line.
Comment leaders (;; # // -- %) and hanging indents are kept."
  (format-lines ed (region-start-line region) (region-end-line region)))

(defvisual visual-format ("gq") () (ed region cmd)
  "Reflow the selected lines to 'textwidth', as gq does."
  (format-lines ed (region-start-line region) (region-end-line region)))
