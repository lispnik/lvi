;;;; src/editor.lisp — the editor state and the cursor invariants.
;;;;
;;;; Everything the editor knows lives in one struct.  No terminal, no streams,
;;;; no globals: an EDITOR can be made, driven with FEED-KEY and inspected
;;;; entirely in memory, which is what the test suite does.

(in-package #:lvi)

(defstruct editor
  "The complete state of an lvi session."
  (buffer (make-empty-buffer) :type buffer)
  (line 0 :type fixnum)                 ; cursor line, 0-based
  (col 0 :type fixnum)                  ; cursor column, 0-based
  (goal-col 0 :type fixnum)             ; sticky column for J and K
  (top-line 0 :type fixnum)             ; first buffer line on screen
  (rows 24 :type fixnum)
  (cols 80 :type fixnum)
  (mode :normal :type (member :normal :insert :ex))
  (pending nil :type (or null (member :g :d)))
  (ex-line "" :type string)
  (message nil :type (or null string))
  (undo nil)                            ; a single UNDO-STATE, or NIL
  (bell nil :type boolean)              ; a beep is owed on the next paint
  (quit nil :type boolean))

(defun editor-for-file (path &key (rows 24) (cols 80))
  "Return an editor showing the file at PATH, or an empty unnamed buffer when
PATH is NIL.  A PATH that does not exist opens as a new file."
  (make-editor :buffer (if path (load-buffer path) (make-empty-buffer))
               :rows rows
               :cols cols))

(defun editor-current-line (editor)
  "Return the text of the line the cursor is on."
  (buffer-line (editor-buffer editor) (editor-line editor)))

(defun editor-line-count (editor)
  "Return the number of lines in the editor's buffer."
  (buffer-line-count (editor-buffer editor)))

(defun editor-text-rows (editor)
  "Return the number of screen rows available for text.

The bottom row is reserved for the status line and the ex prompt, so it is one
fewer than the window height -- and at least one, so that a one-row window
still shows something rather than dividing by zero in the scroll arithmetic."
  (max 1 (1- (editor-rows editor))))

;;; --- Cursor invariants -----------------------------------------------------

(defun max-col (editor &optional (line (editor-line editor)))
  "Return the greatest column the cursor may occupy on LINE in the current mode.

Normal mode sits ON a character, so the last legal column is one before the end
of the line -- and 0 on an empty line.  Insert mode sits BETWEEN characters, so
it may sit one past the end, which is how you append to a line."
  (let ((length (buffer-line-length (editor-buffer editor) line)))
    (if (eq (editor-mode editor) :insert)
        length
        (max 0 (1- length)))))

(defun clamp-cursor (editor)
  "Force the cursor back inside the buffer and inside the current line.

Called once at the end of every FEED-KEY, which is what lets each individual
command move the cursor sloppily -- DD onto a shorter line, ESC at column zero,
G onto a short last line -- without every one of them repeating these checks."
  (setf (editor-line editor)
        (min (max (editor-line editor) 0) (1- (editor-line-count editor))))
  (setf (editor-col editor)
        (min (max (editor-col editor) 0) (max-col editor)))
  editor)

(defun set-cursor (editor line col &key keep-goal)
  "Move the cursor to LINE and COL, updating the sticky column.

Unless KEEP-GOAL is true the sticky column is reset to COL.  J and K pass
KEEP-GOAL so that walking down a run of ragged lines returns to the original
column whenever a line is long enough -- the behaviour that makes $ followed by
J track the right-hand edge."
  (setf (editor-line editor) line
        (editor-col editor) col)
  (unless keep-goal
    (setf (editor-goal-col editor) col))
  editor)

;;; --- Scrolling -------------------------------------------------------------

(defun ensure-visible (editor)
  "Scroll TOP-LINE so that the cursor is on screen.

Deliberately kept out of RENDER: RENDER must stay a pure function of the editor
so that tests can assert on the screen without anything moving underneath them."
  (let ((text-rows (editor-text-rows editor))
        (line (editor-line editor))
        (top (editor-top-line editor)))
    ;; After the first clause TOP <= LINE, and the second can only lower it to
    ;; LINE - TEXT-ROWS + 1, so TOP always ends up in [0, LINE] -- which is
    ;; inside the buffer, since CLAMP-CURSOR has already bounded LINE.  A buffer
    ;; that shrinks under the viewport is therefore handled by the first clause.
    (when (< line top)
      (setf top line))
    (when (>= line (+ top text-rows))
      (setf top (1+ (- line text-rows))))
    ;; Never leave blank rows at the bottom while there is text above that
    ;; could fill them -- the case after DD has shrunk the buffer under a
    ;; viewport that was scrolled well down.  Lowering TOP cannot push the
    ;; cursor off the bottom: TOP only moves when TOP + TEXT-ROWS already
    ;; exceeded the line count, and LINE is inside the buffer.
    (setf top (min top (max 0 (- (editor-line-count editor) text-rows))))
    (setf (editor-top-line editor) (max 0 top)))
  editor)

;;; --- Messages --------------------------------------------------------------

(defun set-message (editor format-control &rest format-arguments)
  "Set the editor's status-line message to FORMAT-CONTROL applied to FORMAT-ARGUMENTS."
  (setf (editor-message editor)
        (apply #'format nil format-control format-arguments))
  editor)

(defun beep (editor)
  "Note that the terminal should beep, and that nothing else happened.

Returns the editor so that the key dispatcher can tail-call it."
  (setf (editor-bell editor) t)
  editor)
