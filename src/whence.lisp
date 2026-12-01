;;;; whence.lisp — from a command to the Lisp that defines it
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :whence TOPIC opens the source at the definition of a key, an ex command,
;;;; an option, a face, a theme, a hook or a command line option. Nothing is
;;;; recorded when a thing is defined: its documentation string is what :help
;;;; shows and also what stands in the source, so the definition is found by
;;;; looking for that string in the files lvi was built from and in init.lisp.

(in-package #:lvi)

(defparameter *source-directory*
  #.(namestring (uiop:pathname-directory-pathname (or *compile-file-truename* *load-truename*)))
  "The directory of the source files this lvi was built from.")

(defun binding-name (binding)
  "The name a key's binding was defined under, as it is written in the source."
  (string-downcase
   (string (etypecase binding
             (motion (motion-name binding))
             (operator (operator-name binding))
             (command (command-name binding))
             (textobj (textobj-name binding))
             (visual-command (visual-command-name binding))
             (insert-command (insert-command-name binding))
             (cmdline-command (cmdline-command-name binding))
             (symbol binding)))))

(defun topic-documentation (ed topic)
  "(values docstring what name) for TOPIC, named as for :help and :key, or
NIL. WHAT says what it is, and NAME is how its definition names it."
  (let ((mode (find-if (lambda (entry) (and (string-prefix-p (first entry) topic)
                                            (> (length topic) (length (first entry)))))
                       *key-topic-maps*))
        (arg (find topic *args* :test (lambda (name arg) (member name (arg-names arg) :test #'string=)))))
    (flet ((ex (name)
             (let ((c (and (plusp (length name)) (find-ex-command name))))
               (and c (values (excmd-doc c) (format nil ":~A" (excmd-name c))
                              (format nil "\"~A\"" (excmd-name c))))))
           (keys ()
             (let ((keys (ignore-errors (parse-key-notation topic))))
               (multiple-value-bind (read binding) (find-key-binding ed (lambda () (pop keys)))
                 ;; An operator may be doubled: dd, >>.
                 (and binding (not (mapping-p binding))
                      (or (null keys) (and (operator-p binding) (equal keys read)))
                      (values (binding-doc binding) (keys-string read) (binding-name binding)))))))
      (cond
        ((string= topic "") nil)
        ((char= (char topic 0) #\:) (ex (subseq topic 1)))
        (arg (values (arg-doc arg) topic (format nil "\"~A\"" (first (arg-names arg)))))
        ((find-option topic)
         (let ((o (find-option topic)))
           (values (opt-doc o) (format nil "'~A'" (opt-name o)) (format nil "defoption ~A" (opt-name o)))))
        (mode
         (let* ((keys (parse-key-notation (subseq topic (length (first mode)))))
                (binding (keymap-lookup (symbol-value (second mode)) keys)))
           (and binding (values (binding-doc binding) topic (binding-name binding)))))
        ((keys))
        ((ex topic))
        ((find-theme topic)
         (values (theme-doc (find-theme topic)) (format nil "the theme ~A" topic) (format nil "deftheme ~A" topic)))
        ((find-face topic)
         (values (face-doc (find-face topic)) (format nil "the face ~A" topic) (format nil "defface ~A" topic)))
        (t (let ((hook (find topic *hooks* :key (lambda (h) (string (hook-name h))) :test #'string-equal)))
             (and hook (values (hook-doc hook) (format nil "the hook ~A" topic)
                               (string-downcase (string (hook-name hook)))))))))))

(defun source-files ()
  "The files a definition may be in: lvi's own and init.lisp."
  (append (ignore-errors (directory (merge-pathnames "**/*.lisp" *source-directory*)))
          (let ((init (lisp-init-path))) (and (probe-file init) (list (pathname init))))))

(defun docstring-in-source (doc)
  "How the first line of documentation string DOC is written in a source file."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for ch across (subseq doc 0 (or (position #\Newline doc) (length doc)))
          do (when (find ch "\"\\") (write-char #\\ out))
             (write-char ch out))))

(defun find-definition-line (doc &optional name)
  "(values path line) of the definition that carries documentation string DOC,
or NIL. Where several definitions say the same, the one whose first line holds NAME."
  (let ((needle (docstring-in-source doc))
        (first-found nil))
    (dolist (path (source-files))
      (let ((lines (ignore-errors (split-lines (decode-text (read-file-octets path)))))
            (from 0))
        (loop for at = (position-if (lambda (line) (search needle line)) lines :start from)
              while at
              do ;; The form the string is in begins at the last line before it that starts at the margin.
                 (let ((top (or (position-if (lambda (line) (and (plusp (length line)) (char= (char line 0) #\()))
                                             lines :end (1+ at) :from-end t)
                                at)))
                   (when (or (null name) (search name (nth top lines)))
                     (return-from find-definition-line (values (namestring path) top)))
                   (unless first-found (setf first-found (list (namestring path) top))))
                 (setf from (1+ at)))))
    (values-list first-found)))

(defex "whence" (:complete :help :abbrev "when" :args "topic" :range :none :bar nil) (ed inv)
  "Open the Lisp source at the definition of a key, command, option or other topic.
The topic is named as for :help and :key: dd, :s, tabstop, i_^N, --follow, a
theme, a face, a hook. The source is looked for where this lvi was built, and
in init.lisp for what that defines. ^T comes back."
  (let ((topic (trim-blanks (exinv-args inv))))
    (when (string= topic "") (ex-error "Usage: whence TOPIC"))
    (multiple-value-bind (doc what name) (topic-documentation ed topic)
      (unless doc (ex-error "Nothing is called ~A (a mapping is made by :map, not defined in Lisp)" topic))
      (unless (uiop:directory-exists-p *source-directory*)
        (ex-error "The source is not here: this lvi was built from ~A" *source-directory*))
      (multiple-value-bind (path line) (find-definition-line doc name)
        (unless path (ex-error "The definition of ~A is not in a source file" what))
        (set-matches ed (list (make-loc :label what :path path :line line :col 0))
                     (format nil "Definition of ~A" what))
        (jump-to-match ed 0 :push t)
        (set-message ed "~A is defined here: ^T goes back" what)))))
