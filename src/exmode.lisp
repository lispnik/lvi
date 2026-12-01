;;;; exmode.lisp — ex mode: the editor a line at a time
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; In ex mode there is no screen of text. A : prompt takes an ex command,
;;;; what the command has to say is printed under it, and the prompt comes
;;;; back. Q enters it and :visual leaves it; lvi -e starts in it. With
;;;; standard input that is not a terminal, lvi -e reads its commands from
;;;; there and never draws a screen at all, so an edit can be scripted:
;;;;
;;;;     printf '%%s/colour/color/g\nwq\n' | lvi -e file
;;;;
;;;; The loop here knows nothing of terminals: it is given a function that
;;;; reads a line and one that prints one.

(in-package #:lvi)

(defvar *ex-read-line* nil
  "In ex mode: a function of a prompt that returns the next line typed, or NIL at the end of input.")

(defun ex-mode-output (ed write)
  "Print what the last command left to be shown, and clear it."
  (cond ((editor-long-message ed)
         (dolist (line (editor-long-message ed)) (funcall write line nil)))
        ((and (editor-message ed) (plusp (length (editor-message ed))))
         (funcall write (editor-message ed) (editor-message-error ed))))
  (setf (editor-long-message ed) '()
        (editor-message ed) nil
        (editor-message-error ed) nil))

(defun address-only-p (line)
  "True if LINE is addresses and nothing else: 5  $  .+2  /pattern/  'a"
  (let ((s (string-trim '(#\Space #\Tab #\:) line)))
    (and (plusp (length s))
         (or (cl-ppcre:scan "^[0-9.$%,;+\\- ]+$" s)
             (cl-ppcre:scan "^'[a-z'<>\\[\\].^]$" s)
             (cl-ppcre:scan "^([/?]).*\\1$" s)))))

(defun ex-mode-command (ed line write)
  "Do one line of ex mode. True unless the command failed."
  (setf (editor-long-message ed) '()
        (editor-message ed) nil
        (editor-message-error ed) nil)
  (let ((b (editor-buffer ed))
        (ok t))
    (handler-case
        (with-interruption (ed)
          (cond ((string= (string-trim '(#\Space #\Tab) line) "")
                 ;; Enter alone: the next line.
                 (when (>= (cursor-line ed) (last-line b)) (vi-error "At the last line"))
                 (goto-line-first-nonblank ed (1+ (cursor-line ed)))
                 (show-lines ed (list (line-text b (cursor-line ed)))))
                (t
                 (execute-ex-line ed line)
                 ;; An address alone goes to the line and shows it.
                 (when (and (address-only-p line) (null (editor-long-message ed)) (null (editor-message ed)))
                   (show-lines ed (list (line-text (editor-buffer ed) (cursor-line ed)))))))
          (without-interruption
            (filter-sync ed)
            (swap-after-command ed)))
      ((or interrupted sb-sys:interactive-interrupt) ()
        (recover-from-error ed)
        (setf ok nil)
        (set-error-message ed "Interrupted"))
      (vi-error (e)
        (recover-from-error ed)
        (setf ok nil)
        (set-error-message ed (or (vi-error-message e) "That cannot be done"))))
    ;; A message of one long line is kept whole here.
    (ex-mode-output ed write)
    ok))

(defun ex-mode-loop (ed read write &key (prompt ":"))
  "Ex mode: read lines with READ (a function of a prompt, NIL at the end of
input) and do them as ex commands, printing with WRITE (a function of a line
and whether it is an error) until :visual, the end of input or a command
that leaves the editor. Returns true if no command failed."
  (let ((*ex-read-line* read)
        (all-ok t))
    (setf (editor-ex-mode ed) t
          (editor-mode ed) :normal)
    (unwind-protect
         (loop while (editor-ex-mode ed)
               do (let ((line (funcall read prompt)))
                    (when (null line) (return))
                    (unless (ex-mode-command ed line write) (setf all-ok nil))))
      (setf (editor-ex-mode ed) nil
            (editor-redraw-full ed) t))
    all-ok))

(defun enter-ex-mode (ed)
  (funcall (or (editor-ex-mode-fn ed) (vi-error "There is no ex mode here")) ed))

(defcommand ex-mode ("Q") (:undo nil) (ed cmd)
  "Go to ex mode: a : prompt for one ex command after another, with no screen of text.
What a command shows is printed under it. Enter alone goes to the next line
and shows it, and an address alone (5, $, /pattern/) goes there and shows
the line. :visual comes back to the screen. lvi -e starts here."
  (enter-ex-mode ed))

(defex "visual" (:complete :file :abbrev "vi" :args "[file]" :range :none) (ed inv)
  "Leave ex mode for the screen; with a name, edit that file.
Ex mode is where Q and lvi -e go."
  (let ((name (file-arg ed (exinv-args inv))))
    (when name (edit-file ed name))
    (setf (editor-ex-mode ed) nil)))

;;; Text for the buffer, a line at a time
;;;
;;; :append, :insert and :change take the lines that follow them, up to a line
;;; that is a dot alone. That needs somewhere to read lines from, which is
;;; ex mode.

(defun read-ex-text (ed)
  "The lines typed up to a . alone, as one string, or NIL if there were none."
  (declare (ignore ed))
  (unless *ex-read-line*
    (ex-error "Only in ex mode (Q, or lvi -e), where the lines that follow can be read"))
  (let ((lines (loop for line = (funcall *ex-read-line* "")
                     while (and line (string/= line "."))
                     collect line)))
    (and lines (join-lines lines))))

(defun insert-ex-text (ed after text)
  "Put TEXT, whole lines, below line AFTER (-1: above the first) and go to its last line."
  (let ((b (editor-buffer ed))
        (count (1+ (count #\Newline text))))
    (cond ((and (= (line-count b) 1) (zerop (buffer-length b)))
           (buffer-replace b 0 0 text)
           (goto-line-first-nonblank ed (1- count)))
          ((minusp after)
           (buffer-replace b 0 0 (concatenate 'string text (string #\Newline)))
           (goto-line-first-nonblank ed (1- count)))
          (t
           (buffer-replace b (line-end b after) (line-end b after)
                           (concatenate 'string (string #\Newline) text))
           (goto-line-first-nonblank ed (+ after count))))))

(defex "append" (:abbrev "a" :zero t :bar nil) (ed inv)
  "In ex mode: add the lines that follow below the line, up to a line that is . alone.
:0a adds them above the first line."
  (let ((text (read-ex-text ed)))
    (when text (insert-ex-text ed (exinv-line2 inv) text))))

(defex "insert" (:abbrev "i" :bar nil) (ed inv)
  "In ex mode: add the lines that follow above the line, up to a line that is . alone."
  (let ((text (read-ex-text ed)))
    (when text (insert-ex-text ed (1- (exinv-line1 inv)) text))))

(defex "change" (:abbrev "c" :bar nil) (ed inv)
  "In ex mode: replace the lines with the lines that follow, up to a line that is . alone."
  (let* ((b (editor-buffer ed))
         (text (read-ex-text ed))
         (l1 (exinv-line1 inv)) (l2 (exinv-line2 inv))
         (start (line-start b l1)) (end (line-end b l2)))
    (cond (text
           (buffer-replace b start end text)
           (goto-line-first-nonblank ed (+ l1 (count #\Newline text))))
          ;; No lines: the range is deleted.
          ((< l2 (last-line b)) (buffer-replace b start (1+ end) "") (goto-line-first-nonblank ed l1))
          ((plusp l1) (buffer-replace b (1- start) end "") (goto-line-first-nonblank ed (1- l1)))
          (t (buffer-replace b start end "")))))
