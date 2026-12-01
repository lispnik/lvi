;;;; cmdline.lisp — reading a line on the command line (: / ? !)
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun push-history (ed kind line)
  "Remember LINE, typed after KIND (#\\: #\\/ or #\\?), as the newest of its kind."
  (unless (string= line "")
    (let ((h (remove line (gethash kind (editor-history ed)) :test #'string=))
          (limit (max 1 (option :history))))
      (setf (gethash kind (editor-history ed))
            (subseq (cons line h) 0 (min limit (1+ (length h)))))
      ;; For the history file, which is given what this session added (histfile.lisp).
      (push (cons kind line) (editor-history-added ed)))))

(defun cedit-key-p (k)
  "True if K is the key the 'cedit' option names."
  (let ((keys (ignore-errors (parse-key-notation (option :cedit)))))
    (and keys (null (rest keys)) (eql k (first keys)))))

(defun set-cmdline-text (state string)
  (let ((text (cl-text state)))
    (setf (fill-pointer text) 0)
    (loop for ch across string do (vector-push-extend ch text))))

(defun read-cmdline (ed prompt &key (initial ""))
  "Read a line after PROMPT. ESC (or backspace on an empty line) cancels."
  (let* ((text (make-array (length initial) :element-type 'character
                                            :adjustable t :fill-pointer t
                                            :initial-contents initial))
         (kind (char prompt 0))
         (state (make-cmdline-state :text text :prompt prompt
                                    :history (gethash kind (editor-history ed)))))
    (setf (editor-cmdline ed) (cons prompt text)
          (editor-message ed) nil)
    ;; A line begun with text, as from the history window, is shown at once.
    (when (and (find kind ":/?") (plusp (length initial))
               (notany #'source-has-keys (editor-sources ed)))
      (update-preview ed prompt initial))
    (unwind-protect
         (loop
           (let ((k (next-key ed)))
             (cond ((key-enter-p k) (return (coerce text 'simple-string)))
                   ((eql k +esc+) (cancel-silently))
                   ((and (cedit-key-p k) (member prompt '(":" "/" "?") :test #'string=))
                    ;; Carry on in the history window, with what was typed so far.
                    (open-history-window ed kind (coerce text 'simple-string))
                    (cancel-silently))
                   (t
                    (let ((command (keymap-lookup *cmdline-map* (list k))))
                      ;; Any key but a completing one ends the round of completions.
                      (unless (and command (member (cmdline-command-name command)
                                                   '(cmdline-complete cmdline-complete-next cmdline-complete-previous)))
                        (cancel-completion ed state))
                      (cond (command (funcall (cmdline-command-fn command) ed state))
                            ((characterp k) (vector-push-extend k text))))))
             ;; Only for a line that is being typed: a macro's is not looked at.
             (when (and (find kind ":/?") (notany #'source-has-keys (editor-sources ed)))
               (update-preview ed prompt (coerce text 'simple-string)))))
      (end-preview ed)
      (setf (editor-cmdline ed) nil
            (editor-cmdline-hint ed) nil))))

;;; The keys of the command line

(defcmdline cmdline-accept ("<CR>" "<NL>") (ed state)
  "Enter the line: run the ex command, or make the search."
  nil)

(defcmdline cmdline-cancel ("<Esc>") (ed state)
  "Abandon the line. Nothing is run, and the window is as it was before the line was begun."
  nil)

(defcmdline cmdline-backspace ("<BS>" (list +del+)) (ed state)
  "Delete the last character of the line; on an empty line, abandon it."
  (let ((text (cl-text state)))
    (if (zerop (fill-pointer text))
        (cancel-silently)
        (decf (fill-pointer text)))))

(defcmdline cmdline-delete-line ("<C-u>") (ed state)
  "Delete the whole line, and go on typing."
  (setf (fill-pointer (cl-text state)) 0))

(defcmdline cmdline-delete-word ("<C-w>") (ed state)
  "Delete the last word of the line."
  (let* ((text (cl-text state))
         (i (fill-pointer text)))
    (loop while (and (> i 0) (blankp (aref text (1- i)))) do (decf i))
    (when (> i 0)
      (let ((cls (char-class (aref text (1- i)) nil)))
        (loop while (and (> i 0) (= (char-class (aref text (1- i)) nil) cls)) do (decf i))))
    (setf (fill-pointer text) i)))

(defcmdline cmdline-literal ("<C-v>") (ed state)
  "Add the key typed next to the line as it is: ^V<Esc> puts an escape in a mapping."
  (let ((lit (next-key ed)))
    (when (characterp lit) (vector-push-extend lit (cl-text state)))))

(defcmdline cmdline-register ("<C-r>") (ed state)
  "Add the text of the register named by the key typed next, without its line breaks."
  (let* ((name (next-key ed))
         (r (and (characterp name) (valid-register-p name) (register-get ed name))))
    (when r (loop for ch across (reg-text r)
                  unless (char= ch #\Newline) do (vector-push-extend ch (cl-text state))))))

(defcmdline cmdline-history-earlier ("<Up>") (ed state)
  "Replace the line with the one entered before it, from the history of : or of searches."
  (when (< (1+ (cl-hpos state)) (length (cl-history state)))
    (incf (cl-hpos state))
    (set-cmdline-text state (nth (cl-hpos state) (cl-history state)))))

(defcmdline cmdline-history-later ("<Down>") (ed state)
  "Replace the line with the one entered after it; after the newest, with nothing."
  (if (> (cl-hpos state) 0)
      (progn (decf (cl-hpos state))
             (set-cmdline-text state (nth (cl-hpos state) (cl-history state))))
      (progn (setf (cl-hpos state) -1)
             (set-cmdline-text state ""))))
