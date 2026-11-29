;;;; cmdline.lisp — reading a line on the command line (: / ? !)
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun push-history (ed kind line)
  (unless (string= line "")
    (let ((h (remove line (gethash kind (editor-history ed)) :test #'string=)))
      (setf (gethash kind (editor-history ed))
            (subseq (cons line h) 0 (min 100 (1+ (length h))))))))

(defun cedit-key-p (k)
  "True if K is the key the 'cedit' option names."
  (let ((keys (ignore-errors (parse-key-notation (option :cedit)))))
    (and keys (null (rest keys)) (eql k (first keys)))))

(defun read-cmdline (ed prompt &key (initial ""))
  "Read a line after PROMPT. ESC (or backspace on an empty line) cancels."
  (let* ((text (make-array (length initial) :element-type 'character
                                            :adjustable t :fill-pointer t
                                            :initial-contents initial))
         (kind (char prompt 0))
         (history (gethash kind (editor-history ed)))
         (hpos -1))
    (flet ((set-text (s)
             (setf (fill-pointer text) 0)
             (loop for ch across s do (vector-push-extend ch text))))
      (setf (editor-cmdline ed) (cons prompt text)
            (editor-message ed) nil)
      (unwind-protect
           (loop
             (let ((k (next-key ed)))
               (cond ((key-enter-p k) (return (coerce text 'simple-string)))
                     ((eql k +esc+) (cancel-silently))
                     ((and (cedit-key-p k) (member prompt '(":" "/" "?") :test #'string=))
                      ;; Carry on in the history window, with what was typed so far.
                      (open-history-window ed kind (coerce text 'simple-string))
                      (cancel-silently))
                     ((key-backspace-p k)
                      (if (zerop (fill-pointer text))
                          (cancel-silently)
                          (decf (fill-pointer text))))
                     ((eql k (ctrl #\u)) (setf (fill-pointer text) 0))
                     ((eql k (ctrl #\w))
                      (let ((i (fill-pointer text)))
                        (loop while (and (> i 0) (blankp (aref text (1- i)))) do (decf i))
                        (when (> i 0)
                          (let ((cls (char-class (aref text (1- i)) nil)))
                            (loop while (and (> i 0) (= (char-class (aref text (1- i)) nil) cls)) do (decf i))))
                        (setf (fill-pointer text) i)))
                     ((eql k (ctrl #\v))
                      (let ((lit (next-key ed)))
                        (when (characterp lit) (vector-push-extend lit text))))
                     ((eql k (ctrl #\r))
                      (let* ((name (next-key ed))
                             (r (and (characterp name) (valid-register-p name) (register-get ed name))))
                        (when r (loop for ch across (reg-text r)
                                      unless (char= ch #\Newline) do (vector-push-extend ch text)))))
                     ((eq k :up)
                      (when (< (1+ hpos) (length history))
                        (incf hpos) (set-text (nth hpos history))))
                     ((eq k :down)
                      (if (> hpos 0)
                          (progn (decf hpos) (set-text (nth hpos history)))
                          (progn (setf hpos -1) (set-text ""))))
                     ((characterp k) (vector-push-extend k text)))))
        (setf (editor-cmdline ed) nil)))))
