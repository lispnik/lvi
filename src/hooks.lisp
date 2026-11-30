;;;; hooks.lisp — event hooks (defhook, :autocmd) and :execute
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Events: :buf-read-post :buf-write-pre :buf-write-post :buf-enter
;;;; :insert-enter :insert-leave :cursor-hold :editor-start :editor-quit.
;;;; A hook may have a filename PATTERN (a glob such as "*.lisp"); a pattern
;;;; without / is matched against the file name, otherwise against the path.

(in-package #:lvi)

(defstruct hook name event pattern fn doc)

(defvar *hooks* '())

(defparameter *hook-events*
  '((:buf-read-post "BufReadPost" "BufRead" "BufNewFile")
    (:buf-write-pre "BufWritePre" "BufWrite")
    (:buf-write-post "BufWritePost")
    (:buf-enter "BufEnter")
    (:insert-enter "InsertEnter")
    (:insert-leave "InsertLeave")
    (:cursor-hold "CursorHold")
    (:editor-start "VimEnter")
    (:editor-quit "VimLeave" "VimLeavePre")))

(defun add-hook (name event fn &key pattern doc)
  "Install FN (a function of the editor) for EVENT, replacing a hook of the same
NAME. DOC, which says what the hook is for, must be given."
  (unless (assoc event *hook-events*) (error "Unknown hook event ~S" event))
  (require-doc (format nil "The hook ~(~A~)" name) doc)
  (setf *hooks* (append (remove name *hooks* :key #'hook-name :test #'equal)
                        (list (make-hook :name name :event event :pattern pattern :fn fn :doc doc))))
  name)

(defun remove-hook (name)
  (setf *hooks* (remove name *hooks* :key #'hook-name :test #'equal)))

(defmacro defhook (name event (ed &key pattern) &body body)
  "Run BODY with ED bound to the editor whenever EVENT happens. BODY begins
with a documentation string. PATTERN restricts the hook to buffers whose file
matches a glob."
  (multiple-value-bind (doc body) (take-docstring (format nil "The hook ~(~A~)" name) body)
    `(add-hook ',name ,event (lambda (,ed) (declare (ignorable ,ed)) (block ,name ,@body))
               :pattern ,pattern :doc ,doc)))

(defun glob-to-regex (glob)
  (with-output-to-string (out)
    (write-char #\^ out)
    (loop for ch across glob
          do (case ch
               (#\* (write-string "[^/]*" out))
               (#\? (write-string "[^/]" out))
               (t (write-string (quote-ppcre-char ch) out))))
    (write-char #\$ out)))

(defun hook-pattern-matches-p (pattern b)
  (or (null pattern)
      (string= pattern "*")
      (let ((path (buffer-pathname b)))
        (and path
             (let* ((full (namestring (merge-pathnames path)))
                    (target (if (find #\/ pattern) full (file-namestring full)))
                    (regex (glob-to-regex pattern)))
               (when (find #\, pattern)
                 (setf regex (format nil "^(?:~{~A~^|~})$"
                                     (mapcar (lambda (g) (subseq (glob-to-regex g) 1 (1- (length (glob-to-regex g)))))
                                             (uiop:split-string pattern :separator ",")))))
               (cl-ppcre:scan regex target))))))

(defvar *running-hooks* '() "Events whose hooks are running, to stop recursion.")

(defun run-hooks (ed event)
  "Run the hooks for EVENT. A failing hook reports an error and does not stop the others."
  (unless (member event *running-hooks*)
    (let ((*running-hooks* (cons event *running-hooks*))
          (b (editor-buffer ed)))
      (dolist (h *hooks*)
        (when (and (eq (hook-event h) event) (hook-pattern-matches-p (hook-pattern h) b))
          (handler-case (let ((*editor* ed)) (funcall (hook-fn h) ed))
            (vi-error (e)
              (set-error-message ed (format nil "~A hook: ~A" (hook-name h) (or (vi-error-message e) "error"))))
            (error (e)
              (set-error-message ed (format nil "~A hook: ~A" (hook-name h) e)))))))))

;;; :autocmd

(defun event-from-name (name)
  (or (car (find-if (lambda (entry) (member name (rest entry) :test #'string-equal)) *hook-events*))
      (ex-error "No such event: ~A" name)))

(defun autocmd-name (event pattern command)
  (list :autocmd event pattern command))

(defex "autocmd" (:complete :event :abbrev "au" :args "[Event [pattern command]]" :range :none :bang t :bar nil) (ed inv)
  "Run an ex command whenever an event happens to a file that matches a pattern.
:autocmd Event pattern command adds one, as in :autocmd BufWritePre *.lisp
%s/\\s\\+$//e. The pattern is a glob on the file name; several are separated by
commas, as are several events. :autocmd [Event] lists them, and :autocmd!
[Event] removes them. :help events lists the events."
  (let* ((words (split-sequence-blanks (exinv-args inv)))
         (args (exinv-args inv)))
    (cond
      ;; :autocmd! [Event]   remove autocommands
      ((exinv-bang inv)
       (let ((event (and words (event-from-name (first words)))))
         (setf *hooks* (remove-if (lambda (h)
                                    (and (consp (hook-name h)) (eq (first (hook-name h)) :autocmd)
                                         (or (null event) (eq (hook-event h) event))))
                                  *hooks*))))
      ;; :autocmd [Event]    list
      ((< (length words) 3)
       (let ((event (and words (event-from-name (first words)))))
         (show-lines ed (or (loop for h in *hooks*
                                  when (or (null event) (eq (hook-event h) event))
                                    collect (format nil "~A~16T~A~32T~A"
                                                    (second (assoc (hook-event h) *hook-events*))
                                                    (or (hook-pattern h) "*")
                                                    (if (and (consp (hook-name h)) (eq (first (hook-name h)) :autocmd))
                                                        (fourth (hook-name h))
                                                        (format nil "(defhook ~(~A~))" (hook-name h)))))
                            (list "No autocommands")))))
      ;; :autocmd Event pattern command
      (t
       (let* ((events (mapcar #'event-from-name (uiop:split-string (first words) :separator ",")))
              (pattern (second words))
              (command (let* ((a (skip-blanks args 0))
                              (b (skip-blanks args (or (position-if #'blankp args :start a) (length args))))
                              (c (or (position-if #'blankp args :start b) (length args))))
                         (string-left-trim " 	" (subseq args c)))))
         (dolist (event events)
           (let ((command command))
             (add-hook (autocmd-name event pattern command) event
                       (lambda (e) (execute-ex-line e command :record nil))
                       :pattern pattern
                       :doc (format nil "Run the ex command: ~A" command)))))))))

;;; :execute

(defun execute-arguments (text)
  "Read TEXT as Lisp forms in LVI-USER; strings are used as is, other forms are
evaluated and their PRINC output used. Returns the concatenation."
  (let ((*package* (find-package '#:lvi-user))
        (*read-eval* nil)
        (pos 0)
        (pieces '()))
    (loop
      (multiple-value-bind (form next)
          (handler-case (read-from-string text nil :eof :start pos)
            (error (e) (ex-error "~A" e)))
        (when (eq form :eof) (return))
        (setf pos next)
        (push (if (stringp form)
                  form
                  (handler-case (princ-to-string (eval form))
                    (vi-error (e) (error e))
                    (error (e) (ex-error "~A" e))))
              pieces)))
    (apply #'concatenate 'string (nreverse pieces))))

(defex "execute" (:abbrev "exe" :args "expression ..." :range :none :bar nil) (ed inv)
  "Run the ex command made by joining strings and the values of Lisp forms.
A string is used as it is; any other form is evaluated in package LVI-USER and
its printed value used: :execute \"normal \" (* 2 3) \"j\"."
  (let ((*editor* ed))
    (let ((command (execute-arguments (exinv-args inv))))
      (execute-ex-line ed command :record nil))))
