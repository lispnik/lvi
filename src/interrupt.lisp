;;;; interrupt.lisp — stopping a long command with ^C
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The terminal is in raw mode, so ^C is a byte to read, not a signal. While
;;;; a command runs, the loops that can take long call CHECK-INTERRUPT (or
;;;; POLL-INTERRUPT, which is cheap enough for every line). A few times a
;;;; second that asks the editor whether ^C has been typed, and if so signals
;;;; INTERRUPTED: a VI-ERROR, so the command, a running macro and the rest of a
;;;; :g all stop, and what the command had changed so far is one undo step.
;;;;
;;;; Reading any piece of a large file checks, so every pass over one can be
;;;; stopped without its loop saying so. Code that must run to the end (writing
;;;; a file, drawing the screen) runs WITHOUT-INTERRUPTION.

(in-package #:lvi)

(define-condition interrupted (vi-error) ()
  (:default-initargs :message "Interrupted" :bell nil)
  (:documentation "The user pressed ^C while a command was running."))

(defvar *interrupt-fn* nil
  "While a command may be interrupted: a function that returns true once ^C has been typed.")
(defvar *busy-fn* nil
  "Called once when a command has run for *BUSY-SECONDS*, to say so on the screen.")

(defvar *poll-seconds* 0.05 "How often the terminal is asked about ^C.")
(defvar *busy-seconds* 1 "How long a command runs before the screen says it is working.")

(declaim (type fixnum *poll-count*))
(defvar *poll-count* 0)
(defvar *last-poll* 0)
(defvar *command-start* 0)
(defvar *busy-shown* nil)

(defun note-command-start ()
  "A key has just been read from the terminal: what runs now is timed from here."
  (setf *command-start* (get-internal-real-time)
        *busy-shown* nil))

(defun check-interrupt ()
  "Signal INTERRUPTED if the user has pressed ^C. Reads the clock on every call."
  (when *interrupt-fn*
    (let ((now (get-internal-real-time)))
      (when (>= (- now *last-poll*) (* *poll-seconds* internal-time-units-per-second))
        (setf *last-poll* now)
        (when (funcall *interrupt-fn*)
          (error 'interrupted))
        (when (and *busy-fn* (not *busy-shown*)
                   (>= (- now *command-start*) (* *busy-seconds* internal-time-units-per-second)))
          (setf *busy-shown* t)
          (funcall *busy-fn*))))))

(declaim (inline poll-interrupt))
(defun poll-interrupt ()
  "CHECK-INTERRUPT on one call in 64: for loops whose steps are short."
  (when (and *interrupt-fn* (zerop (logand (incf *poll-count*) 63)))
    (check-interrupt)))

(defmacro without-interruption (&body body)
  "Run BODY to the end: ^C is not looked for inside it."
  `(let ((*interrupt-fn* nil)) ,@body))
