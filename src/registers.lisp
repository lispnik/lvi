;;;; registers.lisp — named, numbered and special registers
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defstruct (reg (:constructor make-reg (text &optional linewise block)))
  (text "" :type string)
  (linewise nil)
  (block nil))

(defun valid-register-p (ch)
  (and (characterp ch)
       (or (char<= #\a ch #\z) (char<= #\A ch #\Z) (char<= #\0 ch #\9)
           (find ch "\"-_.:/%+*"))))

(defun check-register (ch)
  (unless (valid-register-p ch) (vi-error "Invalid register name: ~A" (key-name ch)))
  ch)

(defun register-get (ed name)
  "The REG in register NAME (NIL means the unnamed register), or NIL."
  (let ((name (or name #\")))
    (case name
      (#\. (make-reg (editor-last-insert ed)))
      (#\: (and (editor-last-ex ed) (make-reg (editor-last-ex ed))))
      (#\/ (and (editor-last-search ed) (make-reg (editor-last-search ed))))
      (#\% (let ((p (buffer-pathname (editor-buffer ed)))) (and p (make-reg (namestring p)))))
      (#\_ nil)
      (#\* (gethash #\+ (editor-registers ed)))
      (t (gethash (char-downcase name) (editor-registers ed))))))

(defun append-reg (old text linewise)
  (cond ((or (reg-linewise old) linewise)
         (make-reg (concatenate 'string (reg-text old) (string #\Newline) text) t))
        (t (make-reg (concatenate 'string (reg-text old) text) nil))))

(defun register-store (ed name text linewise &key (kind :yank) block)
  "Store TEXT. KIND :delete shifts the numbered registers as vi does.
BLOCK marks a blockwise register (lines of a rectangle)."
  (let ((regs (editor-registers ed))
        (r (make-reg (copy-seq text) linewise block)))
    (cond ((eql name #\_) (return-from register-store nil))
          ((and name (upper-case-p name))
           (let* ((low (char-downcase name))
                  (old (gethash low regs)))
             (setf r (if old (append-reg old text linewise) r))
             (setf (gethash low regs) r)))
          ((and name (char= name #\*))
           (setf (gethash #\+ regs) r))
          ((and name (char/= name #\"))
           (setf (gethash name regs) r))
          ((eq kind :delete)
           (if (or linewise block (find #\Newline text))
               (progn
                 (loop for i from 9 downto 2
                       for from = (gethash (digit-char (1- i)) regs)
                       when from do (setf (gethash (digit-char i) regs) from))
                 (setf (gethash #\1 regs) r))
               (setf (gethash #\- regs) r)))
          (t (setf (gethash #\0 regs) r)))
    (setf (gethash #\" regs) r)
    (when (and name (find name "+*") (editor-clipboard-fn ed))
      (funcall (editor-clipboard-fn ed) (reg-text r)))
    r))
