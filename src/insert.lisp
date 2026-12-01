;;;; insert.lisp — insert and replace modes
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Insert mode is its own loop. Keys typed are recorded so dot-repeat and a
;;;; count (3ihey<Esc>) can replay them.

(in-package #:lvi)

(defvar *completion* nil
  "The completion being cycled through in insert mode, if any (see slime.lisp).")

(defun insert-at-cursor (ed text)
  (let* ((b (editor-buffer ed))
         (off (cursor-offset ed)))
    (buffer-replace b off off text)
    (multiple-value-bind (l c) (offset-pos b (+ off (length text)))
      (setf (cursor-line ed) l (cursor-col ed) c))))

(defun delete-before-cursor (ed n)
  "Delete N characters before the cursor (may join lines)."
  (let* ((b (editor-buffer ed))
         (off (cursor-offset ed))
         (start (max 0 (- off n))))
    (buffer-replace b start off "")
    (multiple-value-bind (l c) (offset-pos b start)
      (setf (cursor-line ed) l (cursor-col ed) c))))

(defun insert-newline (ed)
  (let* ((s (current-line-text ed))
         (indent (if (option :autoindent) (leading-whitespace s) ""))
         (col (cursor-col ed)))
    ;; Leaving a line that holds only autoindent clears it, as vi does.
    (when (and (option :autoindent) (plusp (length s)) (string-blank-p s) (= col (length s)))
      (let ((ls (line-start (editor-buffer ed) (cursor-line ed))))
        (buffer-replace (editor-buffer ed) ls (+ ls (length s)) "")
        (setf (cursor-col ed) 0)))
    (insert-at-cursor ed (concatenate 'string (string #\Newline) indent))))

(defun shift-current-line (ed delta)
  "^T / ^D: change the current line's indent by DELTA shiftwidths, keeping the cursor on its text."
  (let* ((b (editor-buffer ed))
         (line (cursor-line ed))
         (s (line-text b line))
         (old-lead (leading-blank-count s))
         (sw (option :shiftwidth))
         (width (indent-width s))
         (new-width (max 0 (* sw (if (plusp delta)
                                     (1+ (floor width sw))
                                     (1- (ceiling width sw))))))
         (new (reindent s new-width))
         (new-lead (leading-blank-count new)))
    (buffer-replace b (line-start b line) (line-end b line) new)
    (setf (cursor-col ed) (max new-lead (+ (cursor-col ed) (- new-lead old-lead))))))

(defun keys-to-text (keys)
  (with-output-to-string (out)
    (dolist (k keys)
      (cond ((consp k) (write-string (rest k) out))      ; pasted text
            ((key-enter-p k) (write-char #\Newline out))
            ((and (characterp k) (or (graphic-char-p k) (eql k +tab+))) (write-char k out))))))

(defun abbrev-trigger-p (k)
  (or (eql k +esc+) (key-enter-p k) (eql k +tab+)
      (and (characterp k) (graphic-char-p k) (not (word-char-p k)))))

(defun expand-abbreviation (ed)
  "If the keyword just before the cursor is an abbreviation, replace it."
  (let ((table (editor-abbrevs ed)))
    (unless (zerop (hash-table-count table))
      (let* ((s (current-line-text ed))
             (c (min (cursor-col ed) (length s)))
             (i c))
        (loop while (and (> i 0) (word-char-p (char s (1- i)))) do (decf i))
        (when (< i c)
          (let ((expansion (gethash (subseq s i c) table)))
            (when expansion
              (let ((ls (line-start (editor-buffer ed) (cursor-line ed))))
                (buffer-replace (editor-buffer ed) (+ ls i) (+ ls c) expansion)
                (multiple-value-bind (l col) (offset-pos (editor-buffer ed) (+ ls i (length expansion)))
                  (setf (cursor-line ed) l (cursor-col ed) col))))))))))

(defun insert-typed-char (ed state k)
  "K is a key that insert mode has no command for: text."
  (let ((b (editor-buffer ed)))
    (cond ((and (ins-replace state) (< (cursor-col ed) (line-length b (cursor-line ed))))
           (let ((off (cursor-offset ed)))
             (push (buffer-char b off) (ins-replaced state))
             (buffer-replace b off (1+ off) (string k))
             (incf (cursor-col ed))))
          (t
           (when (ins-replace state) (push :inserted (ins-replaced state)))
           (insert-at-cursor ed (string k))
           (when (eql k #\Space) (maybe-show-arglist ed))))))

(defun insert-loop (ed replace)
  "Read keys until ESC, applying them. Returns the keys typed, without the ESC."
  (let* ((keys '())
         (*completion* nil)
         (state (make-insert-state :replace replace)))
    (flet ((getk ()
             (let ((k (read-mapped-key ed (editor-insert-maps ed))))
               (push k keys)
               k)))
      (setf (ins-read-key state) #'getk)
      (loop
        (let ((k (getk)))
          ;; Pasted text is kept with its key, so that . and a count insert it again.
          (when (eq k :paste)
            (setf k (cons :paste (or (editor-pasted ed) ""))
                  (first keys) k))
          (when (abbrev-trigger-p k)
            (expand-abbreviation ed))
          (when (eql k +esc+)
            (pop keys)
            (return (nreverse keys)))
          ;; Any other key ends the round of completions.
          (unless (and (not (consp k)) (completion-key-p ed k)) (setf *completion* nil))
          (handler-case
              (let ((command (keymap-lookup *insert-map* (list (if (consp k) (first k) k)))))
                (when (consp k) (setf (editor-pasted ed) (rest k)))
                (cond (command (funcall (insert-command-fn command) ed state))
                      ((keywordp k))
                      (t (insert-typed-char ed state k))))
            (vi-error (e)
              (ring-bell ed)
              (when (vi-error-message e) (set-error-message ed (vi-error-message e))))))))))

;;; The keys of insert mode

(definsert insert-escape ("<Esc>") (ed state)
  "Leave insert mode.
What was typed can be repeated with . and is in the \". register."
  nil)

(definsert insert-enter ("<CR>" "<NL>") (ed state)
  "Begin a new line, with the indentation of this one if 'autoindent' is set.
In the REPL buffer, send the input to the Lisp once its brackets balance."
  (if (repl-buffer-p ed) (repl-enter ed) (insert-newline ed))
  (setf (ins-replaced state) '()))

(definsert insert-backspace ("<BS>" (list +del+)) (ed state)
  "Delete the character before the cursor; at the start of a line, join it to the one above.
In replace mode, put back the character that was typed over."
  (let ((replaced (ins-replaced state)))
    (cond ((and (ins-replace state) replaced)
           (let ((orig (pop (ins-replaced state))))
             (delete-before-cursor ed 1)
             (when (characterp orig)
               (insert-at-cursor ed (string orig))
               (decf (cursor-col ed)))))
          ((ins-replace state) (when (> (cursor-col ed) 0) (decf (cursor-col ed))))
          ((or (> (cursor-col ed) 0) (> (cursor-line ed) 0))
           (delete-before-cursor ed 1))
          (t (ring-bell ed)))))

(definsert insert-delete-word ("<C-w>") (ed state)
  "Delete the word before the cursor."
  (let* ((s (current-line-text ed)) (c (cursor-col ed)) (i c))
    (if (zerop c)
        (when (> (cursor-line ed) 0) (delete-before-cursor ed 1))
        (progn
          (loop while (and (> i 0) (blankp (char s (1- i)))) do (decf i))
          (when (> i 0)
            (let ((cls (char-class (char s (1- i)) nil)))
              (loop while (and (> i 0) (= (char-class (char s (1- i)) nil) cls)) do (decf i))))
          (delete-before-cursor ed (- c i))))))

(definsert insert-delete-line ("<C-u>") (ed state)
  "Delete from the cursor back to the indentation of the line; from there, back to its start."
  (let* ((s (current-line-text ed))
         (lead (leading-blank-count s))
         (c (cursor-col ed)))
    (delete-before-cursor ed (if (> c lead) (- c lead) c))))

(definsert insert-literal ("<C-v>") (ed state)
  "Insert the key typed next as it is, even if it is a key of insert mode."
  (let ((lit (funcall (ins-read-key state))))
    (when (characterp lit) (insert-at-cursor ed (string lit)))))

(definsert insert-register ("<C-r>") (ed state)
  "Insert the text of the register named by the key typed next."
  (let* ((name (funcall (ins-read-key state)))
         (r (and (characterp name) (valid-register-p name) (register-get ed name))))
    (if r
        (insert-at-cursor ed (if (reg-linewise r)
                                 (concatenate 'string (reg-text r) (string #\Newline))
                                 (reg-text r)))
        (ring-bell ed))))

(definsert insert-shift-right ("<C-t>") (ed state)
  "Shift the line right by 'shiftwidth'; the cursor stays on its text."
  (shift-current-line ed 1))

(definsert insert-shift-left ("<C-d>") (ed state)
  "Shift the line left by 'shiftwidth'; the cursor stays on its text."
  (shift-current-line ed -1))

(definsert insert-tab ("<Tab>") (ed state)
  "Insert a tab, or with 'expandtab' the spaces to the next tab stop.
In the REPL buffer, after part of a symbol, complete it as ^N does elsewhere."
  (if (completion-key-p ed +tab+)
      (complete-step ed 1)
      (insert-at-cursor ed (if (option :expandtab)
                               (let ((ts (option :tabstop))
                                     (v (vcol-of (current-line-text ed) (cursor-col ed))))
                                 (make-string (- ts (mod v ts)) :initial-element #\Space))
                               (string #\Tab)))))

(definsert insert-complete-next ("<C-n>") (ed state)
  "Complete the word before the cursor; again goes on to the next completion.
In a Lisp buffer with a connection the completions are the symbols the Lisp
knows; otherwise the words of the buffer, nearest first. After the last comes
what was typed. In the REPL buffer this is the next line of its history."
  (if (and (repl-buffer-p ed) (current-repl ed))
      (repl-history-step ed -1)
      (complete-step ed 1)))

(definsert insert-complete-previous ("<C-p>") (ed state)
  "Complete the word before the cursor, starting from the last completion.
In the REPL buffer this is the previous line of its history."
  (if (and (repl-buffer-p ed) (current-repl ed))
      (repl-history-step ed 1)
      (complete-step ed -1)))

(definsert insert-delete-char ("<Del>") (ed state)
  "Delete the character under the cursor."
  (let ((b (editor-buffer ed))
        (off (cursor-offset ed)))
    (when (< off (buffer-length b))
      (buffer-replace b off (1+ off) ""))))

(definsert insert-left ("<Left>") (ed state)
  "Left one character."
  (when (> (cursor-col ed) 0) (decf (cursor-col ed))))

(definsert insert-right ("<Right>") (ed state)
  "Right one character."
  (when (< (cursor-col ed) (line-length (editor-buffer ed) (cursor-line ed))) (incf (cursor-col ed))))

(definsert insert-up ("<Up>") (ed state)
  "Up one line."
  (when (> (cursor-line ed) 0) (decf (cursor-line ed)) (clamp-cursor ed)))

(definsert insert-down ("<Down>") (ed state)
  "Down one line."
  (when (< (cursor-line ed) (last-line (editor-buffer ed))) (incf (cursor-line ed)) (clamp-cursor ed)))

(definsert insert-home ("<Home>") (ed state)
  "To the start of the line."
  (setf (cursor-col ed) 0))

(definsert insert-end ("<End>") (ed state)
  "To the end of the line."
  (setf (cursor-col ed) (line-length (editor-buffer ed) (cursor-line ed))))

(defun run-insert (ed &key count before-repeat replace)
  "Enter insert (or replace) mode at the cursor. COUNT repeats the typed text;
BEFORE-REPEAT runs before each repetition (o opens a new line)."
  (setf (editor-mode ed) (if replace :replace :insert))
  (when (option :showmode) (setf (editor-message ed) nil))
  (run-hooks ed :insert-enter)
  (unwind-protect
       (let ((replay *replay-insert-keys*))
         (setf *replay-insert-keys* nil)
         (when replay (push-keys ed (append replay (list +esc+)) :noremap t))
         (let ((keys (insert-loop ed replace)))
           (loop repeat (1- (or count 1)) do
             (when before-repeat (funcall before-repeat))
             (push-keys ed (append keys (list +esc+)) :noremap t)
             (insert-loop ed replace))
           (when *current-cmd* (setf (cmd-insert-keys *current-cmd*) keys))
           (setf (editor-last-insert ed) (keys-to-text keys))
           keys))
    (setf (editor-mode ed) :normal)
    (when (> (cursor-col ed) 0) (decf (cursor-col ed)))
    (clamp-cursor ed)
    (update-want-col ed)
    (set-mark (editor-buffer ed) #\^ (cursor-offset ed))
    (run-hooks ed :insert-leave)))
