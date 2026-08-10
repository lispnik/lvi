;;;; src/main.lisp — the event loop.
;;;;
;;;; Read a key, feed it to the editor, render, paint, repeat.  All the
;;;; interesting behaviour is in FEED-KEY and RENDER; what is left here is the
;;;; obligation to hand the terminal back in the state we found it, whatever
;;;; happens in between.

(in-package #:lvi)

(defun sync-window-size (editor)
  "Re-read the terminal size into EDITOR and fix up the scroll position.

Called once per keystroke.  One ioctl is cheaper than installing a SIGWINCH
handler and then having to worry about what a Lisp signal handler is allowed to
touch, and a resize cannot be noticed sooner than the next key anyway -- there
is nothing to redraw for until then."
  (multiple-value-bind (rows cols) (terminal-size)
    (setf (editor-rows editor) rows
          (editor-cols editor) cols))
  (clamp-cursor editor)
  (ensure-visible editor)
  editor)

(defun run-editor (editor)
  "Run the main loop over EDITOR until it is told to quit.

The alternate screen is entered and left here rather than in WITH-RAW-MODE so
that the two always nest correctly: raw mode is the outer of the pair, because
restoring it matters more."
  (let ((source (make-fd-byte-source)))
    (term-write +enter-alt-screen+)
    (unwind-protect
         (loop until (editor-quit editor)
               do (sync-window-size editor)
                  (multiple-value-bind (screen row col) (render editor)
                    (paint screen row col :bell (editor-bell editor)))
                  (let ((key (read-key source)))
                    (if (eq key :eof)
                        ;; Input has gone away -- a closed pty, or stdin from a
                        ;; file that ran out.  There is nobody left to ask about
                        ;; unsaved changes, so leave rather than spin.
                        (setf (editor-quit editor) t)
                        (handler-case (feed-key editor key)
                          (lvi-error (e)
                            (set-message editor "~A" (lvi-error-message e))
                            (beep editor))))))
      (term-write +leave-alt-screen+)
      (term-write +show-cursor+)
      (term-flush)))
  editor)

(defun vi (&optional filename)
  "Edit FILENAME, or an empty unnamed buffer when it is omitted.

Returns the editor when the user quits.  Signals LVI-ERROR if there is no
terminal to run on, or if FILENAME exists but cannot be read."
  (unless (have-tty-p)
    (lvi-error "lvi: not a terminal"))
  (let ((editor (editor-for-file filename)))
    (multiple-value-bind (rows cols) (terminal-size)
      (setf (editor-rows editor) rows
            (editor-cols editor) cols))
    (when (buffer-new-file-p (editor-buffer editor))
      (set-message editor "\"~A\" [New File]" filename))
    (with-raw-mode ((tty-fd))
      (run-editor editor))
    editor))
