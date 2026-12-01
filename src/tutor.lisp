;;;; tutor.lisp — the tutorial
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :tutor opens a copy of doc/tutor.txt, lessons to be done rather than
;;;; read. The text is part of the program, so the tutorial is there wherever
;;;; lvi is; the copy is a file of the user's own, written afresh each time.

(in-package #:lvi)

(defparameter *tutor-text*
  #.(uiop:read-file-string
     (merge-pathnames "../doc/tutor.txt" (or *compile-file-truename* *load-truename*))
     :external-format :utf-8)
  "The tutorial, as it was when lvi was built.")

(defun tutor-path ()
  "Where the user's copy of the tutorial is kept: beside the swap directory."
  (concatenate 'string (namestring (merge-pathnames "../" (uiop:parse-native-namestring (ensure-swap-directory))))
               "tutor.txt"))

(defex "tutor" (:abbrev "tut" :range :none) (ed inv)
  "Open the tutorial: eight short lessons, done by trying each thing as it is described.
It is a fresh copy each time, yours to change, so nothing done in it matters.
:q! leaves it. lvi --tutor starts with it."
  (let ((path (tutor-path)))
    (handler-case
        (with-open-file (out (uiop:parse-native-namestring path) :direction :output
                                                                 :if-exists :supersede :external-format :utf-8)
          (write-string *tutor-text* out))
      (error () (ex-error "The tutorial cannot be written to ~A" path)))
    (edit-file ed path :discard t)
    ;; A copy already open is read again.
    (unless (string= (buffer-string (editor-buffer ed)) (string-right-trim '(#\Newline) *tutor-text*))
      (edit-file ed path :discard t))
    (set-message ed "The tutorial: do what each lesson says. :q! leaves it")))
