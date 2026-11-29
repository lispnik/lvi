;;;; commands.lisp — normal-mode commands
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

;;; Entering insert mode

(defun start-insert (ed col cmd &key before-repeat)
  (setf (editor-mode ed) :insert
        (cursor-col ed) col)
  (clamp-cursor ed)
  (run-insert ed :count (cmd-count cmd) :before-repeat before-repeat))

(defcommand insert ("i" "<Insert>") (:repeat t) (ed cmd)
  (start-insert ed (cursor-col ed) cmd))

(defcommand append ("a") (:repeat t) (ed cmd)
  (let ((len (length (current-line-text ed))))
    (start-insert ed (if (zerop len) 0 (1+ (cursor-col ed))) cmd)))

(defcommand insert-at-nonblank ("I") (:repeat t) (ed cmd)
  (start-insert ed (leading-blank-count (current-line-text ed)) cmd))

(defcommand append-at-end ("A") (:repeat t) (ed cmd)
  (start-insert ed (length (current-line-text ed)) cmd))

(defun open-line (ed below)
  "Open a new line below (or above) the cursor with autoindent; cursor on it."
  (let* ((b (editor-buffer ed))
         (l (cursor-line ed))
         (indent (if (option :autoindent) (leading-whitespace (line-text b l)) "")))
    (setf (editor-mode ed) :insert)
    (if below
        (progn (buffer-replace b (line-end b l) (line-end b l)
                               (concatenate 'string (string #\Newline) indent))
               (setf (cursor-line ed) (1+ l)))
        (buffer-replace b (line-start b l) (line-start b l)
                        (concatenate 'string indent (string #\Newline))))
    (setf (cursor-col ed) (length indent))))

(defcommand open-below ("o") (:repeat t) (ed cmd)
  (open-line ed t)
  (run-insert ed :count (cmd-count cmd) :before-repeat (lambda () (open-line ed t))))

(defcommand open-above ("O") (:repeat t) (ed cmd)
  (open-line ed nil)
  (run-insert ed :count (cmd-count cmd) :before-repeat (lambda () (open-line ed t))))

(defcommand replace-mode ("R") (:repeat t) (ed cmd)
  (setf (editor-mode ed) :replace)
  (run-insert ed :count (cmd-count cmd) :replace t))

;;; Operator shorthands

(defcommand delete-char ("x" "<Del>") () (ed cmd) (run-shorthand ed cmd "d" "l"))
(defcommand delete-char-before ("X") () (ed cmd) (run-shorthand ed cmd "d" "h"))
(defcommand delete-to-eol ("D") () (ed cmd) (run-shorthand ed cmd "d" "$"))
(defcommand change-to-eol ("C") () (ed cmd) (run-shorthand ed cmd "c" "$"))
(defcommand substitute-char ("s") () (ed cmd) (run-shorthand ed cmd "c" "l"))
(defcommand substitute-line ("S") () (ed cmd) (run-shorthand ed cmd "c" :self))
(defcommand yank-line ("Y") (:undo nil) (ed cmd) (run-shorthand ed cmd "y" :self))

;;; Simple edits

(defcommand put-after ("p") (:repeat t) (ed cmd)
  (put-register ed (cmd-register cmd) (cmd-count cmd) t))

(defcommand put-before ("P") (:repeat t) (ed cmd)
  (put-register ed (cmd-register cmd) (cmd-count cmd) nil))

(defcommand replace-char ("r") (:char-arg t :repeat t) (ed cmd)
  (let* ((b (editor-buffer ed))
         (n (or (cmd-count cmd) 1))
         (col (cursor-col ed))
         (len (line-length b (cursor-line ed)))
         (ch (cmd-char cmd)))
    (when (> (+ col n) len) (vi-error))
    (let ((off (cursor-offset ed)))
      (if (key-enter-p ch)
          (progn (buffer-replace b off (+ off n) (string #\Newline))
                 (goto-line-first-nonblank ed (1+ (cursor-line ed))))
          (progn (buffer-replace b off (+ off n) (make-string n :initial-element ch))
                 (set-cursor ed (cursor-line ed) (+ col n -1)))))))

(defcommand join ("J") (:repeat t) (ed cmd)
  (join-lines-at ed (cursor-line ed) (cmd-count cmd)))

(defcommand join-raw ("gJ") (:repeat t) (ed cmd)
  (join-lines-at ed (cursor-line ed) (cmd-count cmd) :spaces nil))

(defcommand tilde ("~") (:repeat t) (ed cmd)
  (let* ((b (editor-buffer ed))
         (len (line-length b (cursor-line ed))))
    (when (zerop len) (vi-error))
    (let* ((start (cursor-offset ed))
           (n (min (or (cmd-count cmd) 1) (- len (cursor-col ed))))
           (text (buffer-substring b start (+ start n))))
      (buffer-replace b start (+ start n) (map 'string #'toggle-case text))
      (set-cursor ed (cursor-line ed) (min (1- len) (+ (cursor-col ed) n))))))

(defun increment-number (ed delta)
  (let* ((s (current-line-text ed))
         (col (cursor-col ed))
         (start (or (loop for i from (min col (max 0 (1- (length s)))) downto 0
                          while (digit-char-p (char s i)) finally (return (1+ i)))
                    col)))
    ;; Find a number at or after the cursor.
    (unless (and (< start (length s)) (digit-char-p (char s start)))
      (setf start (position-if #'digit-char-p s :start col)))
    (unless start (vi-error))
    (when (and (> start 0) (char= (char s (1- start)) #\-)) (decf start))
    (multiple-value-bind (n end) (parse-integer s :start start :junk-allowed t)
      (let* ((new (princ-to-string (+ n delta)))
             (ls (line-start (editor-buffer ed) (cursor-line ed))))
        (buffer-replace (editor-buffer ed) (+ ls start) (+ ls end) new)
        (set-cursor ed (cursor-line ed) (+ start (length new) -1))))))

(defcommand increment ("<C-a>") (:repeat t) (ed cmd) (increment-number ed (or (cmd-count cmd) 1)))
(defcommand decrement ("<C-x>") (:repeat t) (ed cmd) (increment-number ed (- (or (cmd-count cmd) 1))))

;;; Undo, repeat, marks, macros

(defcommand undo-change ("u") (:undo nil) (ed cmd)
  (dotimes (i (or (cmd-count cmd) 1)) (undo ed)))

(defcommand line-undo-command ("U") () (ed cmd)
  (line-undo ed))

(defcommand redo-change ("<C-r>") (:undo nil) (ed cmd)
  (dotimes (i (or (cmd-count cmd) 1)) (redo ed)))

(defcommand repeat-last (".") () (ed cmd)
  (let ((last (editor-last-command ed)))
    (unless last (vi-error))
    (let ((c (copy-cmd last)))
      (when (cmd-count cmd)
        (setf (cmd-count c) (cmd-count cmd) (cmd-motion-count c) nil))
      (when (and (cmd-register c) (char<= #\1 (cmd-register c) #\8))
        (setf (cmd-register c) (code-char (1+ (char-code (cmd-register c))))))
      (let ((*replay-insert-keys* (cmd-insert-keys c)))
        (execute-cmd ed c)))))

(defcommand set-mark-command ("m") (:char-arg t :undo nil) (ed cmd)
  (let ((ch (cmd-char cmd)))
    (unless (or (alpha-char-p ch) (find ch "'`[]<>")) (vi-error))
    (set-mark (editor-buffer ed) (if (eql ch #\`) #\' ch) (cursor-offset ed))))

(defcommand record-macro ("q") (:undo nil) (ed cmd)
  (if (editor-recording ed)
      (let* ((buf (editor-record-buffer ed))
             (keys (coerce (subseq buf 0 (max 0 (1- (length buf)))) 'list))
             (name (editor-recording ed))
             (text (coerce (mapcar #'encode-key keys) 'string))
             (regs (editor-registers ed))
             (old (gethash (char-downcase name) regs)))
        (setf (editor-recording ed) nil
              (editor-message ed) nil)
        (setf (gethash (char-downcase name) regs)
              (if (and (upper-case-p name) old)
                  (make-reg (concatenate 'string (reg-text old) text))
                  (make-reg text))))
      (let* ((ch (next-char ed))
             (name (if (find ch ":/?")
                       ;; q: q/ q? open the history window instead.
                       (return-from record-macro (open-history-window ed ch))
                       (check-register ch))))
        (unless (or (alphanumericp name) (eql name #\")) (vi-error))
        (setf (editor-recording ed) name
              (fill-pointer (editor-record-buffer ed)) 0)
        (set-message ed "recording @~C" name))))

(defcommand execute-macro ("@") (:char-arg t :undo nil) (ed cmd)
  (let* ((name (if (eql (cmd-char cmd) #\@)
                   (or (editor-last-macro ed) (vi-error "No previously used register"))
                   (cmd-char cmd))))
    (if (eql name #\:)
        (let ((last (or (editor-last-ex ed) (vi-error "No previous command line"))))
          (dotimes (i (or (cmd-count cmd) 1)) (execute-ex-line ed last)))
        (let ((r (or (register-get ed (check-register name)) (vi-error "Nothing in register ~C" name))))
          (setf (editor-last-macro ed) name)
          (push-keys ed (loop repeat (or (cmd-count cmd) 1)
                              append (map 'list #'decode-key
                                          (if (reg-linewise r)
                                              (concatenate 'string (reg-text r) (string #\Newline))
                                              (reg-text r)))))))))

;;; Visual mode, ex, files

(defcommand visual ("v") (:undo nil) (ed cmd) (run-visual ed :char))
(defcommand visual-lines ("V") (:undo nil) (ed cmd) (run-visual ed :line))
(defcommand visual-block ("<C-v>") (:undo nil) (ed cmd) (run-visual ed :block))

(defcommand ex (":") () (ed cmd)
  (ex-prompt ed (cond ((null (cmd-count cmd)) "")
                      ((= (cmd-count cmd) 1) ".")
                      (t (format nil ".,.+~D" (1- (cmd-count cmd)))))))

(defcommand write-quit ("ZZ") () (ed cmd) (execute-ex-line ed "x"))
(defcommand quit-discard ("ZQ") () (ed cmd) (execute-ex-line ed "q!"))

(defcommand file-info ("<C-g>") (:undo nil) (ed cmd) (file-info-message ed))

(defcommand redraw ("<C-l>") (:undo nil) (ed cmd) (setf (editor-redraw-full ed) t))

(defcommand repeat-substitute ("&") () (ed cmd) (execute-ex-line ed "s"))

(defcommand alternate-file ("<C-^>") () (ed cmd) (execute-ex-line ed "e #"))

(defcommand suspend ("<C-z>") (:undo nil) (ed cmd)
  (if (editor-suspend-fn ed) (funcall (editor-suspend-fn ed)) (vi-error)))

(defcommand interrupt ("<C-c>") (:undo nil) (ed cmd)
  (set-message ed "Type  :q!  and press <Enter> to abandon changes and exit"))

;;; Scrolling

(defun text-rows (ed) (editor-text-rows ed))

(defun scroll-lines (ed n)
  "Scroll the window by N lines, keeping the cursor on screen."
  (let* ((b (editor-buffer ed))
         (top (max 0 (min (last-line b) (+ (window-top ed) n)))))
    (setf (window-top ed) top)
    (cond ((< (cursor-line ed) top)
           (set-cursor ed top (col-for-want ed top) :want nil))
          ((> (cursor-line ed) (last-visible-line ed))
           (let ((l (last-visible-line ed)))
             (set-cursor ed l (col-for-want ed l) :want nil))))))

(defcommand scroll-line-down ("<C-e>") (:undo nil) (ed cmd)
  (scroll-lines ed (or (cmd-count cmd) 1)))

(defcommand scroll-line-up ("<C-y>") (:undo nil) (ed cmd)
  (scroll-lines ed (- (or (cmd-count cmd) 1))))

(defvar *scroll-amount* nil "Lines ^D and ^U move; set by giving them a count.")

(defcommand scroll-half-down ("<C-d>") (:undo nil) (ed cmd)
  (when (cmd-count cmd) (setf *scroll-amount* (cmd-count cmd)))
  (let ((n (or *scroll-amount* (max 1 (floor (text-rows ed) 2))))
        (b (editor-buffer ed)))
    (when (= (cursor-line ed) (last-line b)) (vi-error))
    (setf (window-top ed) (max 0 (min (+ (window-top ed) n) (max 0 (- (line-count b) (text-rows ed))))))
    (goto-line-first-nonblank ed (min (last-line b) (+ (cursor-line ed) n)))))

(defcommand scroll-half-up ("<C-u>") (:undo nil) (ed cmd)
  (when (cmd-count cmd) (setf *scroll-amount* (cmd-count cmd)))
  (let ((n (or *scroll-amount* (max 1 (floor (text-rows ed) 2)))))
    (when (zerop (cursor-line ed)) (vi-error))
    (setf (window-top ed) (max 0 (- (window-top ed) n)))
    (goto-line-first-nonblank ed (max 0 (- (cursor-line ed) n)))))

(defcommand page-down ("<C-f>" "<PageDown>") (:undo nil) (ed cmd)
  (let ((b (editor-buffer ed)))
    (dotimes (i (or (cmd-count cmd) 1))
      (when (>= (window-top ed) (last-line b)) (vi-error))
      (setf (window-top ed) (min (last-line b) (max (1+ (window-top ed)) (1- (last-visible-line ed))))))
    (goto-line-first-nonblank ed (window-top ed))))

(defcommand page-up ("<C-b>" "<PageUp>") (:undo nil) (ed cmd)
  (dotimes (i (or (cmd-count cmd) 1))
    (when (zerop (window-top ed)) (vi-error))
    (setf (window-top ed) (max 0 (- (window-top ed) (- (text-rows ed) 2)))))
  (goto-line-first-nonblank ed (last-visible-line ed)))

(defun reposition-window (ed where line)
  (let ((line (if line (min (1- line) (last-line (editor-buffer ed))) (cursor-line ed))))
    (set-cursor ed line (cursor-col ed))
    (setf (window-top ed)
          (ecase where
            (:top line)
            (:middle (max 0 (- line (floor (text-rows ed) 2))))
            (:bottom (max 0 (- line (1- (text-rows ed)))))))))

(defcommand z-top ("zt" "z<CR>") (:undo nil) (ed cmd) (reposition-window ed :top (cmd-count cmd)))
(defcommand z-middle ("zz" "z.") (:undo nil) (ed cmd) (reposition-window ed :middle (cmd-count cmd)))
(defcommand z-bottom ("zb" "z-") (:undo nil) (ed cmd) (reposition-window ed :bottom (cmd-count cmd)))

(defcommand escape ("<Esc>") (:undo nil) (ed cmd) (cancel-silently))
