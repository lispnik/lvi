;;;; conditions.lisp
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(define-condition vi-error (error)
  ((message :initarg :message :initform nil :reader vi-error-message)
   (bell :initarg :bell :initform t :reader vi-error-bell))
  (:report (lambda (c s) (princ (or (vi-error-message c) "vi error") s)))
  (:documentation "A user-level failure. Aborts the current command, any running
macro or mapping, and the rest of a :g iteration."))

(define-condition motion-failed (vi-error) ()
  (:documentation "A motion could not move; the pending operator is not run."))

(define-condition ex-error (vi-error) ())

(define-condition end-of-keys (error) ()
  (:report "No more keys in a scripted key source.")
  (:documentation "Signalled by a scripted input (tests) when it runs dry."))

(defun vi-error (&optional fmt &rest args)
  (error 'vi-error :message (and fmt (apply #'format nil fmt args))))

(defun motion-failed ()
  (error 'motion-failed))

(defun ex-error (fmt &rest args)
  (error 'ex-error :message (apply #'format nil fmt args)))

(defun cancel-silently ()
  "Abort the current command without a bell or message (ESC on the command line)."
  (error 'vi-error :message nil :bell nil))
