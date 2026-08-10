;;;; src/ex.lisp — the ":" command line.
;;;;
;;;; Five commands, and every failure path reports on the status line rather
;;;; than signalling: a Lisp debugger opening on a terminal that is in raw mode
;;;; is unrecoverable for the user, so LVI-ERROR is caught here and turned into
;;;; a message.

(in-package #:lvi)

(defun parse-ex (line)
  "Split an ex command LINE into (values COMMAND BANG ARGUMENT).

COMMAND is the leading run of letters, BANG is true when it is followed by
\"!\", and ARGUMENT is whatever remains once surrounding whitespace is gone.
\":w! notes.txt\" parses as \"w\", true, \"notes.txt\"."
  (let* ((trimmed (string-trim '(#\Space #\Tab) line))
         (end (or (position-if-not #'alpha-char-p trimmed) (length trimmed)))
         (command (subseq trimmed 0 end))
         (bang (and (< end (length trimmed)) (char= (char trimmed end) #\!)))
         (rest (subseq trimmed (if bang (1+ end) end))))
    (values command bang (string-trim '(#\Space #\Tab) rest))))

(defun ex-write (editor argument)
  "Execute :w, writing to ARGUMENT when it is non-empty.  Returns true on success."
  (let ((path (if (string= argument "") nil argument)))
    (multiple-value-bind (lines octets)
        (save-buffer (editor-buffer editor) path)
      (set-message editor "\"~A\" ~DL, ~DC written"
                   (buffer-filename (editor-buffer editor)) lines octets)
      t)))

(defun ex-quit (editor bang)
  "Execute :q.  Refuses to leave a modified buffer unless BANG is true."
  (if (and (buffer-modifiedp (editor-buffer editor)) (not bang))
      (progn
        (set-message editor
                     "E37: No write since last change (add ! to override)")
        (beep editor))
      (setf (editor-quit editor) t))
  editor)

(defun execute-ex (editor line)
  "Run the ex command LINE against EDITOR.

An empty line does nothing, as in vi.  Anything that goes wrong -- an unwritable
file, no filename, an unknown command -- lands on the status line and leaves the
editor running."
  (multiple-value-bind (command bang argument) (parse-ex line)
    (handler-case
        (cond
          ((string= command "")
           editor)
          ((string= command "w")
           (ex-write editor argument)
           editor)
          ((string= command "q")
           (ex-quit editor bang))
          ((or (string= command "wq") (string= command "x"))
           ;; Write first: if the write fails there is nothing to quit about,
           ;; and the LVI-ERROR below stops us before the buffer is discarded.
           (ex-write editor argument)
           (setf (editor-quit editor) t)
           editor)
          (t
           (set-message editor "E492: Not an editor command: ~A"
                        (string-trim '(#\Space #\Tab) line))
           (beep editor)))
      (lvi-error (e)
        (set-message editor "~A" (lvi-error-message e))
        (beep editor)))))
