;;;; slime.lisp — working on Lisp code with the connected Lisp
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; What a :repl connection gives a source buffer beyond evaluating it:
;;;;
;;;;   ^N ^P (insert)   complete the symbol before the cursor (Tab in the REPL);
;;;;                    without a connection, from the words of the buffer
;;;;   Space (insert)   after "(name" the message line shows its arguments
;;;;   :compile         compiler notes become the match list (:cnext :clist)
;;;;   :inspect form    an object in a window; Enter goes into a part, ^T back
;;;;   :macroexpand     the form at the cursor is replaced by its expansion; u undoes
;;;;
;;;; Completion and macro expansion wait for the Lisp's answer; ^C stops waiting.

(in-package #:lvi)

(defoption arglist :default t :abbrev "al"
  :doc "In insert mode, show a Lisp function's arguments when a space follows its name.")

;;; Asking and waiting for the answer

(defparameter *swank-timeout* 5 "Seconds to wait for the Lisp to answer a question.")

(defun swank-request (ed conn form &key package)
  "Evaluate FORM (a string) in the connected Lisp and return its value, read as
PARSE-SEXP reads. An error in the Lisp, or no answer, is a VI-ERROR."
  (let ((done nil) (result nil)
        (deadline (+ (get-internal-real-time) (* *swank-timeout* internal-time-units-per-second))))
    (swank-rex conn
               (format nil "(cl:handler-case (cl:list :ok ~A) (cl:error (e) (cl:list :error (cl:princ-to-string e))))"
                       form)
               (lambda (r) (setf result r done t))
               :package package)
    ;; Answers arrive on the reader thread and are queued for this one.
    (loop until done do
      (check-interrupt)
      (when (> (get-internal-real-time) deadline) (vi-error "The Lisp did not answer"))
      (if (remote-pending-p) (run-remote-calls ed) (sleep 0.002)))
    (unless (eq (first result) :ok) (vi-error "The Lisp gave up: ~A" (second result)))
    (destructuring-bind (status &optional value) (second result)
      (unless (eq status :ok) (vi-error "~A" (substitute #\Space #\Newline (princ-to-string value))))
      value)))

(defun lisp-package-for (ed conn)
  (or (buffer-package ed) (conn-package conn)))

;;; Completion

(defstruct completion
  start        ; offset where the word begins
  prefix       ; what was typed
  candidates
  (index -1))  ; -1, or one past the last, is the prefix itself

(defun symbol-char-p (ch)
  (and (not (lisp-delimiter-p ch)) (graphic-char-p ch)))

(defun completion-word-p (ed)
  "The test for the characters of a word to complete in the current buffer."
  (if (or (option :lisp) (repl-buffer-p ed)) #'symbol-char-p #'word-char-p))

(defun prefix-before-cursor (ed)
  "(values prefix start-offset) of the word that ends at the cursor."
  (let* ((s (current-line-text ed))
         (c (min (cursor-col ed) (length s)))
         (test (completion-word-p ed))
         (i c))
    (loop while (and (> i 0) (funcall test (char s (1- i)))) do (decf i))
    ;; In the REPL the word cannot begin before the input.
    (when (and (repl-buffer-p ed) (current-repl ed))
      (let ((floor (- (repl-input-start (current-repl ed))
                      (line-start (editor-buffer ed) (cursor-line ed)))))
        (setf i (max i (min c floor)))))
    (values (subseq s i c) (+ (line-start (editor-buffer ed) (cursor-line ed)) i))))

(defparameter +completion-scan-lines+ 5000 "How far either side of the cursor to look for words.")

(defun buffer-word-completions (ed prefix)
  "Words of the buffer that begin with PREFIX, nearest the cursor first."
  (let* ((b (editor-buffer ed))
         (test (completion-word-p ed))
         (here (cursor-line ed))
         (seen (make-hash-table :test 'equal))
         (found '()))
    (map-lines b (lambda (l text)
                   (let ((i 0) (n (length text)))
                     (loop while (< i n) do
                       (if (funcall test (char text i))
                           (let ((j i))
                             (loop while (and (< j n) (funcall test (char text j))) do (incf j))
                             (let ((word (subseq text i j)))
                               (when (and (> (length word) (length prefix))
                                          (string= prefix word :end2 (length prefix))
                                          (not (gethash word seen)))
                                 (setf (gethash word seen) t)
                                 (push (cons (abs (- l here)) word) found)))
                             (setf i j))
                           (incf i))))
                   nil)
               (max 0 (- here +completion-scan-lines+))
               (min (last-line b) (+ here +completion-scan-lines+)))
    (mapcar #'cdr (stable-sort (nreverse found) #'< :key #'car))))

(defun lisp-completions (ed conn prefix)
  (let ((value (swank-request ed conn (format nil "(swank:simple-completions ~A ~A)"
                                              (lisp-string prefix)
                                              (lisp-string (lisp-package-for ed conn))))))
    (remove prefix (remove-if-not #'stringp (and (consp value) (listp (first value)) (first value)))
            :test #'string=)))

(defun find-completions (ed prefix)
  (let ((conn (live-connection ed)))
    (or (and conn (or (option :lisp) (repl-buffer-p ed))
             (handler-case (lisp-completions ed conn prefix)
               (interrupted (e) (error e))
               (vi-error () nil)))
        (buffer-word-completions ed prefix))))

(defun complete-step (ed direction)
  "Put the next (or previous) completion of the word before the cursor in its place."
  (let ((c *completion*))
    (unless c
      (multiple-value-bind (prefix start) (prefix-before-cursor ed)
        (when (string= prefix "") (vi-error "Nothing to complete"))
        (let ((candidates (or (find-completions ed prefix)
                              (vi-error "No completions of ~A" prefix))))
          (setf c (make-completion :start start :prefix prefix :candidates candidates
                                   :index (if (plusp direction) -1 (length candidates)))
                *completion* c))))
    (let* ((b (editor-buffer ed))
           (candidates (completion-candidates c))
           (n (length candidates))
           (index (mod (+ (completion-index c) direction) (1+ n)))
           (text (if (= index n) (completion-prefix c) (nth index candidates))))
      (setf (completion-index c) index)
      (buffer-replace b (completion-start c) (cursor-offset ed) text)
      (multiple-value-bind (l col) (offset-pos b (+ (completion-start c) (length text)))
        (setf (cursor-line ed) l (cursor-col ed) col))
      (cond ((= index n) (set-message ed "Back at what was typed (~D completion~:P)" n))
            ((= n 1) (set-message ed "The only completion"))
            (t (set-message ed "~D of ~D~{  ~A~}" (1+ index) n
                            (loop for k from 1 to (min 6 (1- n))
                                  collect (nth (mod (+ index k) n) candidates))))))))

(defun completion-key-p (ed k)
  "+1 or -1 if K asks for a completion in insert mode."
  (cond ((and (repl-buffer-p ed) (current-repl ed))
         ;; ^N and ^P walk the REPL's history, so Tab completes there.
         (and (eql k +tab+)
              (> (cursor-offset ed) (repl-input-start (current-repl ed)))
              (plusp (length (prefix-before-cursor ed)))
              1))
        ((eql k (ctrl #\n)) 1)
        ((eql k (ctrl #\p)) -1)))

;;; Argument lists

(defun operator-before-cursor (ed)
  "The name in \"(name \" just before the cursor, or NIL."
  (let* ((s (current-line-text ed))
         (c (min (cursor-col ed) (length s))))
    (when (and (> c 1) (char= (char s (1- c)) #\Space))
      (let ((end (1- c)) (i (1- c)))
        (loop while (and (> i 0) (symbol-char-p (char s (1- i)))) do (decf i))
        (and (< i end) (> i 0) (char= (char s (1- i)) #\()
             (not (find (char s i) "0123456789:#"))
             (subseq s i end))))))

(defun show-arglist (ed name &key quiet)
  "Ask the Lisp for the arguments of NAME; the answer goes to the message line."
  (let ((conn (if quiet (live-connection ed) (require-connection ed))))
    (when conn
      (swank-rex conn (format nil "(swank:operator-arglist ~A ~A)" (lisp-string name)
                              (lisp-string (lisp-package-for ed conn)))
                 (lambda (result)
                   (let ((value (and (eq (first result) :ok) (second result))))
                     (cond ((stringp value)
                            (set-message ed "~A" (substitute #\Space #\Newline value)))
                           ((not quiet) (set-message ed "~A: no arguments known" name)))))))))

(defun maybe-show-arglist (ed)
  "After a space is typed in insert mode."
  (when (and (option :arglist) (or (option :lisp) (repl-buffer-p ed)) (live-connection ed))
    (let ((name (operator-before-cursor ed)))
      (when name (ignore-errors (show-arglist ed name :quiet t))))))

(defex "arglist" (:abbrev "arg" :args "[name]" :range :none) (ed inv)
  "Show the arguments of a Lisp function: the one named, or the one under the cursor.
With 'arglist' they are shown as you type a space after its name."
  (let ((name (trim-blanks (exinv-args inv))))
    (show-arglist ed (if (string= name "") (symbol-at-cursor-or-lose ed) name))))

;;; Compiling

(defun compiler-note-locs (notes)
  "LOCs for the compiler notes that say where they are."
  (loop for n in notes
        for loc = (and (consp n)
                       (swank-location (format nil "~(~A~): ~A" (or (getf n :severity) :note)
                                               (substitute #\Space #\Newline
                                                           (princ-to-string (getf n :message))))
                                       (getf n :location)))
        when loc collect loc))

(defex "compile" (:abbrev "comp" :range :none :bang t) (ed inv)
  "Compile and load the buffer's file in the connected Lisp.
The compiler's notes and warnings become the match list, and the cursor goes
to the first: :cnext and :cprevious move through them. ! lists them."
  (let* ((conn (require-connection ed))
         (b (editor-buffer ed))
         (path (namestring (merge-pathnames (or (buffer-pathname b) (vi-error "No file name")))))
         (list (exinv-bang inv)))
    (when (buffer-modified-p b) (vi-error "No write since last change"))
    (set-message ed "Compiling ~A..." (file-namestring path))
    (swank-rex conn (format nil "(swank:compile-file-for-emacs ~A t)" (lisp-string path))
               (lambda (result)
                 (if (eq (first result) :ok)
                     (let* ((r (second result))
                            (r (if (eq (first r) :compilation-result) (rest r) r))
                            (notes (first r))
                            (ok (second r))
                            (locs (compiler-note-locs notes))
                            (summary (format nil "Compiled ~A: ~:[failed~;ok~]~[~:;, ~:*~D note~:P~]"
                                             (file-namestring path) ok (length notes))))
                       (cond (locs
                              (set-matches ed locs summary)
                              (if list
                                  (show-match-list ed)
                                  (progn
                                    (jump-to-match ed 0 :push t)
                                    (set-message ed "~A  (1 of ~D; :cnext :clist)  ~A"
                                                 summary (length locs) (loc-label (first locs))))))
                             (notes
                              (show-lines ed (cons summary
                                                   (loop for n in notes
                                                         collect (format nil "  ~A: ~A" (getf n :severity)
                                                                         (substitute #\Space #\Newline
                                                                                     (getf n :message)))))))
                             (t (set-message ed "~A" summary))))
                     (set-error-message ed (format nil "Compile aborted: ~A" (second result))))))))

;;; The inspector

(defun inspector-text (value)
  "(values text parts line) for Swank's description of an object. PARTS are
(start end kind id) for the stretches of TEXT that Enter acts on; LINE is where
the contents begin."
  (let ((title (or (getf value :title) "?"))
        (content (first (getf value :content)))
        (parts '()))
    (let ((text (with-output-to-string (out)
                  (let ((pos 0))
                    (flet ((put (string)
                             (write-string string out)
                             (incf pos (length string))))
                      (put (format nil "~A~%~A~%" title
                                   (make-string (min 78 (length title)) :initial-element #\-)))
                      (dolist (item content)
                        (cond ((stringp item) (put item))
                              ((and (consp item) (member (first item) '(:value :action)))
                               (let ((start pos))
                                 (put (princ-to-string (second item)))
                                 (push (list start pos (first item) (third item)) parts))))))))))
      (values (string-right-trim '(#\Newline) text) (nreverse parts) 2))))

(defun show-inspector (ed value)
  (unless (and (consp value) (getf value :title)) (vi-error "Nothing to inspect"))
  (multiple-value-bind (text parts line) (inspector-text value)
    (let ((b (show-view ed "Inspector" text :line line
                        :message "Enter on a value goes into it, ^T comes back, :q closes")))
      (setf (buffer-property b :inspector-parts) parts
            (buffer-property b :enter-fn) #'inspector-enter
            (buffer-property b :back-fn) #'inspector-back)
      (let ((first (first parts)))
        (when first (goto-offset ed (first first)))))))

(defun inspector-buffer-p (b)
  (and (view-buffer-p b) (buffer-property b :enter-fn) t))

(defun inspector-enter (ed)
  (let* ((b (editor-buffer ed))
         (off (cursor-offset ed))
         (line-end (line-end b (cursor-line ed)))
         (parts (buffer-property b :inspector-parts))
         ;; The part under the cursor, or else the first one further along the line.
         (part (or (find-if (lambda (p) (and (<= (first p) off) (< off (second p)))) parts)
                   (find-if (lambda (p) (and (>= (first p) off) (< (first p) line-end))) parts)
                   (vi-error "Nothing to go into on this line")))
         (conn (require-connection ed)))
    (show-inspector ed (swank-request ed conn
                                      (format nil (if (eq (third part) :value)
                                                      "(swank:inspect-nth-part ~D)"
                                                      "(swank:inspector-call-nth-action ~D)")
                                              (fourth part))))))

(defun inspector-back (ed)
  (let ((value (swank-request ed (require-connection ed) "(swank:inspector-pop)")))
    (unless value (vi-error "This is the first object inspected"))
    (show-inspector ed value)))

(defex "inspect" (:abbrev "insp" :args "[form]" :range :none :bar nil) (ed inv)
  "Show the value of a form in the inspector window: its slots, elements or parts.
Without a form, the value of the symbol under the cursor. Enter on a part
goes into it, ^T comes back, :q closes the window."
  (let* ((conn (require-connection ed))
         (arg (trim-blanks (exinv-args inv)))
         (form (if (string= arg "") (symbol-at-cursor-or-lose ed) arg))
         (package (lisp-package-for ed conn)))
    (show-inspector ed (swank-request ed conn (format nil "(swank:init-inspector ~A)" (lisp-string form))
                                      :package package))))

;;; Macro expansion in place

(defun form-at-cursor (ed)
  "(values start end) offsets of the list the cursor is on or in, END exclusive."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b))
         (l (cursor-line ed)) (c (cursor-col ed)))
    (multiple-value-bind (ol oc)
        (if (lscan-bracket sc l c "(")
            (values l c)
            (sx-enclosing-open sc l (if (lscan-bracket sc l c ")") c (1+ c))))
      (unless ol (vi-error "The cursor is not in a form"))
      (multiple-value-bind (ml mc) (find-matching-bracket b ol oc)
        (unless ml (vi-error "The form is not closed"))
        (values (pos-offset b ol oc) (1+ (pos-offset b ml mc)))))))

(defun indent-continuation-lines (text col)
  "TEXT with COL spaces before every line after the first."
  (let ((lines (split-lines text))
        (pad (make-string col :initial-element #\Space)))
    (join-lines (cons (first lines)
                      (mapcar (lambda (l) (if (string= l "") l (concatenate 'string pad l)))
                              (rest lines))))))

(defex "macroexpand" (:abbrev "mac" :range :none :bang t) (ed inv)
  "Replace the form the cursor is in with its macro expansion, one step; ! expands all the way.
It is an ordinary change, so u puts the form back."
  (let* ((conn (require-connection ed))
         (b (editor-buffer ed)))
    (multiple-value-bind (start end) (form-at-cursor ed)
      (let* ((form (buffer-substring b start end))
             (expansion (swank-request ed conn
                                       ;; As code is written, not as the printer shouts it.
                                       (format nil "(cl:let ((cl:*print-case* :downcase)) (swank:~A ~A))"
                                               (if (exinv-bang inv) "swank-macroexpand-all" "swank-macroexpand-1")
                                               (lisp-string form))
                                       :package (lisp-package-for ed conn)))
             (expansion (string-right-trim '(#\Newline #\Space) (princ-to-string expansion))))
        (multiple-value-bind (l c) (offset-pos b start)
          (let ((new (indent-continuation-lines expansion (vcol-of (line-text b l) c))))
            ;; What is not a macro call comes back as it went, but for its layout.
            (when (string-equal (cl-ppcre:regex-replace-all "\\s+" new " ")
                                (cl-ppcre:regex-replace-all "\\s+" form " "))
              (vi-error "Not a macro call: nothing to expand"))
            (buffer-replace b start end new)
            (set-cursor ed l c)
            (set-message ed "Expanded~:[ once~; fully~]: u puts the form back" (exinv-bang inv))))))))
