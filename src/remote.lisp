;;;; remote.lisp — running code on the editor thread from other threads
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Editor state is touched only by the editor thread. Other threads (a Swank
;;;; worker evaluating code, the Swank client's reader) queue closures here; the
;;;; key loop runs them between keystrokes.

(in-package #:lvi)

(defvar *remote-lock* (sb-thread:make-mutex :name "lvi remote queue"))
(defvar *remote-queue* '())
(defvar *editor-thread* nil "The thread running the key loop, or NIL when headless.")

(defun remote-pending-p () (not (null *remote-queue*)))

(defun enqueue-remote (fn)
  (sb-thread:with-mutex (*remote-lock*)
    (setf *remote-queue* (append *remote-queue* (list fn)))))

(defun call-in-editor (fn &key (wait t) (timeout 60))
  "Run FN on the editor thread with *EDITOR* bound and return its values.
With WAIT NIL, queue it and return immediately."
  (if (or (null *editor-thread*) (eq sb-thread:*current-thread* *editor-thread*))
      (if wait (funcall fn) (progn (enqueue-remote (lambda () (funcall fn) nil)) nil))
      (if (not wait)
          (progn (enqueue-remote (lambda () (funcall fn) nil)) nil)
          (let ((sem (sb-thread:make-semaphore)) (result nil) (failure nil))
            (enqueue-remote (lambda ()
                              (unwind-protect
                                   (handler-case (setf result (multiple-value-list (funcall fn)))
                                     (error (e) (setf failure e)))
                                (sb-thread:signal-semaphore sem))))
            (unless (sb-thread:wait-on-semaphore sem :timeout timeout)
              (error "The editor did not respond within ~D seconds" timeout))
            (when failure (error failure))
            (values-list result)))))

(defmacro in-editor (&body body)
  "Evaluate BODY on the editor thread (use from a Swank REPL connected to lvi)."
  `(call-in-editor (lambda () ,@body)))

(defun run-remote-calls (ed)
  "Run queued closures. Called by the key loop on the editor thread."
  (loop
    (let ((fn (sb-thread:with-mutex (*remote-lock*) (pop *remote-queue*))))
      (unless fn (return))
      (let ((*editor* ed))
        (handler-case (with-change-group (ed) (funcall fn))
          (vi-error (e) (when (vi-error-message e) (set-error-message ed (vi-error-message e))))
          (error (e) (set-error-message ed (format nil "Remote call failed: ~A" e)))))
      (clamp-cursor ed))))
