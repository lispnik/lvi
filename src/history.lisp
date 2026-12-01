;;;; history.lisp — the history window
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; q: (or the 'cedit' key, ^F, typed on the : line) opens a window above the
;;;; current one holding every earlier ex command, oldest first, with the line
;;;; being typed last. It is an ordinary buffer: any command edits it. Enter in
;;;; normal mode closes the window and runs the line under the cursor in the
;;;; window it was opened from. q/ and q? do the same for searches. Edits to
;;;; the buffer are not kept, and only lines that are run join the history,
;;;; unless the buffer is written: :w makes what it holds the history
;;;; (histfile.lisp).

(in-package #:lvi)

(defparameter +history-window-height+ 8 "Seven lines of history and the status line.")

(defun history-buffer-p (b) (eq (buffer-kind b) :history))

(defun open-history-window (ed kind &optional (pending ""))
  "Show the history of KIND (#\\: #\\/ or #\\?) in a new window, with PENDING as its last line."
  (when (history-buffer-p (editor-buffer ed)) (vi-error "Already in the history window"))
  (let ((b (make-buffer))
        (alt (editor-alternate-buffer ed))
        (lines (reverse (gethash kind (editor-history ed)))))
    (setf (buffer-kind b) :history
          ;; The line being typed is not history yet (see SAVE-HISTORY-WINDOW).
          (buffer-property b :pending) pending)
    (set-buffer-string b (format nil "~{~A~%~}~A" lines pending))
    (ensure-layout ed)
    (let ((origin (editor-current-win ed)))
      (split-window ed :stacked)
      (setf (editor-history-origin ed) origin
            (editor-history-kind ed) kind))
    (switch-to-buffer ed b)
    (setf (editor-alternate-buffer ed) alt
          (win-fixed (editor-current-win ed)) +history-window-height+
          (editor-mode ed) :normal)
    (layout-windows ed)
    (let ((line (last-line b)))
      (setf (window-top ed) (max 0 (- line (- +history-window-height+ 2))))
      (set-cursor ed line (max 0 (1- (line-length b line)))))
    (set-message ed "Enter runs the line under the cursor, :w keeps changes made here, :q closes")))

(defun history-accept (ed)
  "Enter in the history window: close it and run the line under the cursor."
  (let ((line (line-text (editor-buffer ed) (cursor-line ed)))
        (kind (editor-history-kind ed)))
    (if (rest (editor-windows ed))
        (close-window ed)
        ;; The other windows were closed from here: go back to a file.
        (show-file-buffer ed (or (first (file-buffers ed)) (new-empty-buffer ed))))
    (setf (editor-message ed) nil)
    (unless (string= line "")
      (cond ((char= kind #\:)
             (push-history ed kind line)
             (execute-ex-line ed line))
            (t
             (multiple-value-bind (l c)
                 (search-input ed line kind (if (char= kind #\/) :forward :backward)
                               (cursor-line ed) (cursor-col ed) 1)
               (set-jump-mark ed)
               (set-cursor ed l c)))))))

(defex "history" (:complete '(":" "/" "?") :abbrev "his" :args "[: / ?]" :range :none) (ed inv)
  "Open the history window on the ex commands entered, or with / or ? on the searches.
It is an ordinary buffer, oldest line first. Enter in normal mode closes it
and runs the line under the cursor; :q closes it and runs nothing. :w makes
what the buffer holds the history: lines deleted there are forgotten and
lines changed stay changed, here and in the history file. q: q/ and q? open
it too, and so does the 'cedit' key on the command line."
  (let ((arg (trim-blanks (exinv-args inv))))
    (cond ((string= arg "") (open-history-window ed #\:))
          ((and (= (length arg) 1) (find (char arg 0) ":/?"))
           (open-history-window ed (char arg 0)))
          (t (ex-error "Usage: history [: / ?]")))))
