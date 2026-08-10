;;;; src/cli.lisp — the standalone lvi executable.

(defpackage #:lvi/cli
  (:use #:cl)
  (:export #:main))

(in-package #:lvi/cli)

(defparameter *usage*
  "usage: lvi [file]

A minimal vi.

Normal mode
  h j k l      move left, down, up, right (arrow keys also work)
  w b          forward, back one word
  0 $          start, end of line
  gg G         first, last line
  x            delete the character under the cursor
  dd           delete the current line
  i a          insert before, after the cursor
  o            open a line below and insert
  u            undo the last change (again to redo)
  :            start an ex command

Ex commands
  :w [file]    write
  :q           quit, refusing to discard unsaved changes
  :q!          quit, discarding them
  :wq  :x      write and quit

Options
  -h --help    this message
  -v --version print the version and exit
")

(defun main ()
  "Entry point for the bin/lvi executable."
  (let ((arguments (uiop:command-line-arguments)))
    (cond
      ((or (member "-h" arguments :test #'string=)
           (member "--help" arguments :test #'string=))
       (write-string *usage*)
       (uiop:quit 0))
      ((or (member "-v" arguments :test #'string=)
           (member "--version" arguments :test #'string=))
       (format t "lvi ~A~%" (asdf:component-version (asdf:find-system :lvi)))
       (uiop:quit 0))
      ((> (length arguments) 1)
       (format *error-output* "lvi: too many files~%~%~A" *usage*)
       (uiop:quit 2))
      (t
       (handler-case
           (progn (lvi:vi (first arguments))
                  (uiop:quit 0))
         (lvi:lvi-error (e)
           (format *error-output* "lvi: ~A~%" (lvi:lvi-error-message e))
           (uiop:quit 1))
         ;; A crash must not leave the user staring at a Lisp backtrace on a
         ;; terminal whose mode has just been restored out from under it.
         (error (e)
           (format *error-output* "lvi: ~A~%" e)
           (uiop:quit 1)))))))
