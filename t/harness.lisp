;;;; t/harness.lisp — drive a headless editor with keys
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Texts use | to mark the cursor:  (keys "foo b|ar" "dw")  =>  "foo |"

(in-package #:lvi-tests)

(def-suite :lvi :description "All lvi tests.")

;; Tests write files all over; only those about undo files keep any.
(setf lvi::*undo-directory* :none)

(defun reset-options ()
  (dolist (o lvi::*option-list*)
    (setf (lvi::opt-value o) (lvi::opt-default o)))
  ;; A test that chose a theme does not leave it for the next.
  (unless (and (string= lvi::*theme* "default") (null lvi::*face-overrides*))
    (let ((lvi:*editor* nil)) (lvi:set-theme "default"))))

(defun make-test-editor (text &key (rows 24) (cols 80))
  (reset-options)
  (let* ((pos (or (position #\| text) 0))
         (clean (remove #\| text :count 1))
         (ed (make-instance 'lvi:editor :rows rows :cols cols)))
    (lvi::set-buffer-string (lvi:editor-buffer ed) clean)
    (lvi::goto-offset ed pos)
    ed))

(defun run-keys (text keys &key (rows 24) (cols 80) setup (ed nil))
  "Run KEYS (<...> notation) on TEXT. Returns the editor."
  (let* ((ed (or ed (make-test-editor text :rows rows :cols cols)))
         (input (lvi::parse-key-notation keys)))
    (setf (lvi::editor-read-key-fn ed)
          (lambda (e) (declare (ignore e))
            (if input (pop input) (error 'lvi::end-of-keys))))
    (when setup (funcall setup ed))
    (let ((lvi:*editor* ed)
          (lvi::*debug* t))
      (handler-case (catch 'lvi::quit-editor
                      (loop (lvi::editor-step ed)))
        (lvi::end-of-keys () nil)))
    ed))

(defun result (ed)
  "Buffer text with | at the cursor."
  (let* ((b (lvi:editor-buffer ed))
         (s (lvi:buffer-string b))
         (off (min (length s) (lvi::cursor-offset ed))))
    (concatenate 'string (subseq s 0 off) "|" (subseq s off))))

(defun keys (text keys &rest args)
  (result (apply #'run-keys text keys args)))

(defmacro check (text keys expected)
  `(is (string= ,expected (keys ,text ,keys))
       "~S on ~S: expected ~S, got ~S" ,keys ,text ,expected (keys ,text ,keys)))

(defun message (ed) (lvi::editor-message ed))

(defun run-all ()
  (let ((results (run :lvi)))
    (explain! results)
    (results-status results)))
