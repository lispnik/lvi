;;;; statusline.lisp — the optional status line above the command line
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; 'laststatus' 0 never shows it, 1 shows it when a REPL buffer exists as well
;;;; as the file (vim: "when there are two windows"), 2 always.
;;;; 'statusline' is a vim-style format: %f %F %t %m %r %y %l %L %c %v %V %p %P
;;;; %S (mode) %R (REPL connection) %= (right-align the rest) %% and %{form},
;;;; where FORM is Lisp evaluated in LVI-USER with *EDITOR* bound. An item may
;;;; take a minimum width: %5l right-justifies, %-5l left-justifies.
;;;; Setting *STATUSLINE-FUNCTION* to a function of the editor replaces it all.

(in-package #:lvi)

(defvar *statusline-function* nil
  "If non-NIL, a function of the editor returning the status line text.")

(defun statusline-visible-p (ed)
  ;; With several windows each has a status line.
  (when (editor-layout ed) (return-from statusline-visible-p t))
  (case (option :laststatus)
    (0 nil)
    (1 (and (editor-repl ed) t))
    (t (>= (editor-rows ed) 3))))

(defun editor-text-rows (ed)
  "Screen rows available for buffer text."
  (max 1 (- (editor-rows ed) 1 (if (statusline-visible-p ed) 1 0))))

(defun buffer-file-type (b)
  (cond ((eq (buffer-kind b) :repl) "repl")
        ((option :lisp) "lisp")
        ((and (buffer-pathname b) (pathname-type (buffer-pathname b)))
         (string-downcase (pathname-type (buffer-pathname b))))))

(defun mode-name (ed)
  (case (editor-mode ed)
    (:insert "INSERT") (:replace "REPLACE")
    (:visual (case (visual-mode ed) (:line "V-LINE") (:block "V-BLOCK") (t "VISUAL")))
    (t "NORMAL")))

(defun position-word (ed)
  "Top, Bot, All or NN%, for %P."
  (let* ((b (editor-buffer ed))
         (top (window-top ed))
         (bottom (last-visible-line ed)))
    (cond ((and (zerop top) (>= bottom (last-line b))) "All")
          ((zerop top) "Top")
          ((>= bottom (last-line b)) "Bot")
          (t (format nil "~D%" (floor (* 100 top) (max 1 (- (line-count b) (- bottom top)))))))))

(defun statusline-item (ed ch)
  (let* ((b (editor-buffer ed))
         (s (current-line-text ed))
         (col (cursor-col ed))
         (vcol (1+ (vcol-of s col))))
    (case ch
      (#\f (if (eq (buffer-kind b) :repl)
               (let ((r (editor-repl ed)))
                 (format nil "[REPL ~A:~A]" (conn-host (repl-connection r)) (conn-port (repl-connection r))))
               (buffer-display-name b)))
      (#\F (if (buffer-pathname b) (namestring (merge-pathnames (buffer-pathname b))) (statusline-item ed #\f)))
      (#\t (if (buffer-pathname b) (file-namestring (buffer-pathname b)) (statusline-item ed #\f)))
      (#\m (if (buffer-modified-p b) "[+]" ""))
      (#\r (if (option :readonly) "[RO]" ""))
      (#\y (let ((type (buffer-file-type b))) (if type (format nil "[~A]" type) "")))
      (#\l (princ-to-string (1+ (cursor-line ed))))
      (#\L (princ-to-string (line-count b)))
      (#\c (princ-to-string (if (zerop (length s)) 0 (1+ col))))
      (#\v (princ-to-string vcol))
      (#\V (if (= vcol (1+ col)) "" (format nil "-~D" vcol)))
      (#\p (princ-to-string (floor (* 100 (1+ (cursor-line ed))) (line-count b))))
      (#\P (position-word ed))
      (#\S (mode-name ed))
      (#\R (let ((r (editor-repl ed)))
             (cond ((null r) "")
                   ((conn-closed (repl-connection r)) "[disconnected]")
                   (t (format nil "[~A ~A]" (conn-prompt (repl-connection r))
                              (if (repl-busy r) "busy" "idle"))))))
      (#\% "%")
      (t (format nil "%~C" ch)))))

(defun eval-status-form (ed text)
  (handler-case
      (let ((*package* (find-package '#:lvi-user))
            (*read-eval* nil)
            (*editor* ed))
        (let ((v (eval (read-from-string text))))
          (if (null v) "" (princ-to-string v))))
    (error () "[error]")))

(defun format-statusline (ed format)
  "Expand FORMAT. Returns (values left right), split at %=."
  (let ((left (make-string-output-stream))
        (right nil)
        (n (length format))
        (i 0))
    (flet ((out () (or right left)))
      (loop while (< i n) do
        (let ((ch (char format i)))
          (if (and (char= ch #\%) (< (1+ i) n))
              (let* ((j (1+ i))
                     (left-justify (and (char= (char format j) #\-) (incf j)))
                     (start j))
                (loop while (and (< j n) (digit-char-p (char format j))) do (incf j))
                (let ((width (if (> j start) (parse-integer format :start start :end j) 0)))
                  (when (>= j n) (return))
                  (let* ((item-char (char format j))
                         (text (cond ((char= item-char #\=)
                                      (setf right (make-string-output-stream))
                                      nil)
                                     ((char= item-char #\{)
                                      (let ((close (position #\} format :start j :from-end nil)))
                                        ;; Find the brace that balances the form.
                                        (let ((depth 0))
                                          (loop for k from (1+ j) below n
                                                for c = (char format k)
                                                do (cond ((char= c #\() (incf depth))
                                                         ((char= c #\)) (decf depth))
                                                         ((and (char= c #\}) (<= depth 0))
                                                          (setf close k) (return)))))
                                        (prog1 (eval-status-form ed (subseq format (1+ j) (or close n)))
                                          (setf j (or close (1- n))))))
                                     (t (statusline-item ed item-char)))))
                    (when text
                      (let ((pad (max 0 (- width (length text)))))
                        (if left-justify
                            (format (out) "~A~vA" text pad "")
                            (format (out) "~vA~A" pad "" text))))
                    (setf i (1+ j)))))
              (progn (write-char ch (out)) (incf i))))))
    (values (get-output-stream-string left)
            (if right (get-output-stream-string right) ""))))

(defun statusline-text (ed width)
  "The status line, exactly WIDTH characters."
  (let ((text
          (if *statusline-function*
              (handler-case (princ-to-string (funcall *statusline-function* ed))
                (error () "[statusline error]"))
              (multiple-value-bind (left right) (format-statusline ed (option :statusline))
                (let ((room (- width (length right))))
                  (cond ((<= (length left) room)
                         (concatenate 'string left
                                      (make-string (max 0 (- room (length left))) :initial-element #\Space)
                                      right))
                        ((> room 1)
                         ;; Truncate the left part at its start, vim style.
                         (concatenate 'string "<" (subseq left (- (length left) (1- room))) right))
                        (t (subseq right (max 0 (- (length right) width))))))))))
    (let ((text (substitute-if #\Space (lambda (c) (< (char-code c) 32)) text)))
      (if (>= (length text) width)
          (subseq text 0 width)
          (concatenate 'string text (make-string (- width (length text)) :initial-element #\Space))))))
