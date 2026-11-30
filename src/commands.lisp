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
  "Insert text before the cursor until <Esc>; a count inserts it that many times."
  (start-insert ed (cursor-col ed) cmd))

(defcommand append ("a") (:repeat t) (ed cmd)
  "Insert text after the cursor until <Esc>."
  (let ((len (length (current-line-text ed))))
    (start-insert ed (if (zerop len) 0 (1+ (cursor-col ed))) cmd)))

(defcommand insert-at-nonblank ("I") (:repeat t) (ed cmd)
  "Insert text before the first character of the line that is not blank."
  (start-insert ed (leading-blank-count (current-line-text ed)) cmd))

(defcommand append-at-end ("A") (:repeat t) (ed cmd)
  "Insert text at the end of the line."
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
  "Open a new line below this one and insert text there."
  (open-line ed t)
  (run-insert ed :count (cmd-count cmd) :before-repeat (lambda () (open-line ed t))))

(defcommand open-above ("O") (:repeat t) (ed cmd)
  "Open a new line above this one and insert text there."
  (open-line ed nil)
  (run-insert ed :count (cmd-count cmd) :before-repeat (lambda () (open-line ed t))))

(defcommand replace-mode ("R") (:repeat t) (ed cmd)
  "Type over the text until <Esc>; backspace puts back what was there."
  (setf (editor-mode ed) :replace)
  (run-insert ed :count (cmd-count cmd) :replace t))

;;; Operator shorthands

(defcommand delete-char ("x" "<Del>") () (ed cmd)
  "Delete the character under the cursor, or count characters: dl."
  (run-shorthand ed cmd "d" "l"))
(defcommand delete-char-before ("X") () (ed cmd)
  "Delete the character before the cursor, or count characters: dh."
  (run-shorthand ed cmd "d" "h"))
(defcommand delete-to-eol ("D") () (ed cmd)
  "Delete from the cursor to the end of the line: d$."
  (run-shorthand ed cmd "d" "$"))
(defcommand change-to-eol ("C") () (ed cmd)
  "Change from the cursor to the end of the line: c$."
  (run-shorthand ed cmd "c" "$"))
(defcommand substitute-char ("s") () (ed cmd)
  "Replace the character under the cursor, or count characters, with typed text: cl."
  (run-shorthand ed cmd "c" "l"))
(defcommand substitute-line ("S") () (ed cmd)
  "Replace the whole line with typed text: cc."
  (run-shorthand ed cmd "c" :self))
(defcommand yank-line ("Y") (:undo nil) (ed cmd)
  "Copy the line, or count lines, into a register: yy."
  (run-shorthand ed cmd "y" :self))

;;; Simple edits

(defcommand put-after ("p") (:repeat t) (ed cmd)
  "Put a register's text after the cursor; lines go below the cursor's line.
The register is the one named before p, or else the one last yanked or
deleted into. A count puts the text that many times."
  (put-register ed (cmd-register cmd) (cmd-count cmd) t))

(defcommand put-before ("P") (:repeat t) (ed cmd)
  "Put a register's text before the cursor; lines go above the cursor's line."
  (put-register ed (cmd-register cmd) (cmd-count cmd) nil))

(defcommand replace-char ("r") (:char-arg t :repeat t) (ed cmd)
  "Replace the character under the cursor with the one typed next; a count replaces that many."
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
  "Join the next line onto this one with one space between; a count joins that many lines."
  (join-lines-at ed (cursor-line ed) (cmd-count cmd)))

(defcommand join-raw ("gJ") (:repeat t) (ed cmd)
  "Join the next line onto this one, adding and removing no spaces."
  (join-lines-at ed (cursor-line ed) (cmd-count cmd) :spaces nil))

(defcommand tilde ("~") (:repeat t) (ed cmd)
  "Change the case of the character under the cursor and move right; a count does that many."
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

(defcommand increment ("<C-a>") (:repeat t) (ed cmd)
  "Add 1, or the count, to the number at or after the cursor."
  (increment-number ed (or (cmd-count cmd) 1)))
(defcommand decrement ("<C-x>") (:repeat t) (ed cmd)
  "Subtract 1, or the count, from the number at or after the cursor."
  (increment-number ed (- (or (cmd-count cmd) 1))))

;;; Undo, repeat, marks, macros

(defcommand undo-change ("u") (:undo nil) (ed cmd)
  "Undo the last change; a count undoes that many.
g- and g+ reach changes that u cannot once another change has been made
after an undo."
  (dotimes (i (or (cmd-count cmd) 1)) (undo ed)))

(defcommand line-undo-command ("U") () (ed cmd)
  "Put the line back as it was before the changes last made on it; again undoes that."
  (line-undo ed))

(defcommand redo-change ("<C-r>") (:undo nil) (ed cmd)
  "Redo the change last undone; a count redoes that many."
  (dotimes (i (or (cmd-count cmd) 1)) (redo ed)))

(defcommand repeat-last (".") () (ed cmd)
  "Repeat the last change; a count takes the place of the one it had."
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
  "Set the mark named by the letter typed next at the cursor; ' and ` go to it."
  (let ((ch (cmd-char cmd)))
    (unless (or (alpha-char-p ch) (find ch "'`[]<>")) (vi-error))
    (set-mark (editor-buffer ed) (if (eql ch #\`) #\' ch) (cursor-offset ed))))

(defcommand record-macro ("q") (:undo nil) (ed cmd)
  "Record the keys typed into the register named next, until q is typed again.
A capital letter adds to the register. @ plays the keys back. q: q/ and q?
open the history window on ex commands or searches instead."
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
  "Type the keys held in the register named next; a count does it that many times.
@@ repeats the last register played, and @: the last ex command."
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

(defcommand visual ("v") (:undo nil) (ed cmd)
  "Start selecting characters; a motion extends the selection, an operator acts on it."
  (run-visual ed :char))
(defcommand visual-lines ("V") (:undo nil) (ed cmd)
  "Start selecting whole lines."
  (run-visual ed :line))
(defcommand visual-block ("<C-v>") (:undo nil) (ed cmd)
  "Start selecting a rectangle of text, by screen column."
  (run-visual ed :block))

(defcommand ex (":") () (ed cmd)
  "Read an ex command on the command line and run it.
A count begins the line with a range of that many lines from the cursor's."
  (ex-prompt ed (cond ((null (cmd-count cmd)) "")
                      ((= (cmd-count cmd) 1) ".")
                      (t (format nil ".,.+~D" (1- (cmd-count cmd)))))))

(defcommand write-quit ("ZZ") () (ed cmd)
  "Write the file if it has changed, then close the window or quit: :x."
  (execute-ex-line ed "x"))
(defcommand quit-discard ("ZQ") () (ed cmd)
  "Close the window or quit without writing, losing changes: :q!."
  (execute-ex-line ed "q!"))

(defcommand file-info ("<C-g>") (:undo nil) (ed cmd)
  "Show the file's name, whether it is modified, its length and where the cursor is in it."
  (file-info-message ed))

(defcommand redraw ("<C-l>") (:undo nil) (ed cmd)
  "Draw the whole screen again."
  (setf (editor-redraw-full ed) t))

(defcommand repeat-substitute ("&") () (ed cmd)
  "Repeat the last :s on the cursor's line, without its flags: :s."
  (execute-ex-line ed "s"))

(defcommand alternate-file ("<C-^>") () (ed cmd)
  "Go to the file that was shown before this one: :e #."
  (execute-ex-line ed "e #"))

(defcommand suspend ("<C-z>") (:undo nil) (ed cmd)
  "Suspend the editor and return to the shell; fg there comes back."
  (if (editor-suspend-fn ed) (funcall (editor-suspend-fn ed)) (vi-error)))

(defcommand interrupt ("<C-c>") (:undo nil) (ed cmd)
  "Say how to quit. While a command is running, ^C stops it instead."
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
  "Scroll the text up a line, or count lines; the cursor stays on its line while it can."
  (scroll-lines ed (or (cmd-count cmd) 1)))

(defcommand scroll-line-up ("<C-y>") (:undo nil) (ed cmd)
  "Scroll the text down a line, or count lines; the cursor stays on its line while it can."
  (scroll-lines ed (- (or (cmd-count cmd) 1))))

(defvar *scroll-amount* nil "Lines ^D and ^U move; set by giving them a count.")

(defcommand scroll-half-down ("<C-d>") (:undo nil) (ed cmd)
  "Scroll forward half a window; a count sets how many lines, for ^U as well."
  (when (cmd-count cmd) (setf *scroll-amount* (cmd-count cmd)))
  (let ((n (or *scroll-amount* (max 1 (floor (text-rows ed) 2))))
        (b (editor-buffer ed)))
    (when (= (cursor-line ed) (last-line b)) (vi-error))
    (setf (window-top ed) (max 0 (min (+ (window-top ed) n) (max 0 (- (line-count b) (text-rows ed))))))
    (goto-line-first-nonblank ed (min (last-line b) (+ (cursor-line ed) n)))))

(defcommand scroll-half-up ("<C-u>") (:undo nil) (ed cmd)
  "Scroll back half a window; a count sets how many lines, for ^D as well."
  (when (cmd-count cmd) (setf *scroll-amount* (cmd-count cmd)))
  (let ((n (or *scroll-amount* (max 1 (floor (text-rows ed) 2)))))
    (when (zerop (cursor-line ed)) (vi-error))
    (setf (window-top ed) (max 0 (- (window-top ed) n)))
    (goto-line-first-nonblank ed (max 0 (- (cursor-line ed) n)))))

(defcommand page-down ("<C-f>" "<PageDown>") (:undo nil) (ed cmd)
  "Scroll forward a window, or count windows."
  (let ((b (editor-buffer ed)))
    (dotimes (i (or (cmd-count cmd) 1))
      (when (>= (window-top ed) (last-line b)) (vi-error))
      (setf (window-top ed) (min (last-line b) (max (1+ (window-top ed)) (1- (last-visible-line ed))))))
    (goto-line-first-nonblank ed (window-top ed))))

(defcommand page-up ("<C-b>" "<PageUp>") (:undo nil) (ed cmd)
  "Scroll back a window, or count windows."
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

(defcommand z-top ("zt" "z<CR>") (:undo nil) (ed cmd)
  "Scroll so the cursor's line, or line count, is at the top of the window."
  (reposition-window ed :top (cmd-count cmd)))
(defcommand z-middle ("zz" "z.") (:undo nil) (ed cmd)
  "Scroll so the cursor's line, or line count, is in the middle of the window."
  (reposition-window ed :middle (cmd-count cmd)))
(defcommand z-bottom ("zb" "z-") (:undo nil) (ed cmd)
  "Scroll so the cursor's line, or line count, is at the bottom of the window."
  (reposition-window ed :bottom (cmd-count cmd)))

(defcommand escape ("<Esc>") (:undo nil) (ed cmd)
  "Cancel a command that is partly typed."
  (cancel-silently))
