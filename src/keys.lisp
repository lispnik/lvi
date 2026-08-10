;;;; src/keys.lisp — the mode state machine.
;;;;
;;;; FEED-KEY is the whole editor's front door.  It takes one decoded key and
;;;; the editor, and returns the editor.  It reads no streams and writes none,
;;;; so the test suite drives the editor by calling it in a loop -- which is the
;;;; single decision that makes a vi clone testable at all.
;;;;
;;;; A key is either a CHARACTER or one of the keywords
;;;;
;;;;   :ESCAPE :RETURN :BACKSPACE :UP :DOWN :LEFT :RIGHT :DELETE :UNKNOWN
;;;;
;;;; which is everything term.lisp's decoder can produce.

(in-package #:lvi)

(defun apply-motion (editor motion &key keep-goal)
  "Apply MOTION -- a function of (buffer line col) -- and move the cursor there."
  (multiple-value-bind (line col)
      (funcall motion (editor-buffer editor) (editor-line editor) (editor-col editor))
    (set-cursor editor line col :keep-goal keep-goal)))

(defun apply-vertical-motion (editor motion)
  "Apply MOTION -- a function of (buffer line col goal) -- keeping the sticky column."
  (multiple-value-bind (line col)
      (funcall motion (editor-buffer editor) (editor-line editor)
               (editor-col editor) (editor-goal-col editor))
    (set-cursor editor line col :keep-goal t)))

(defun enter-insert-mode (editor &key (offset 0))
  "Snapshot for undo and switch to insert mode, moving the cursor by OFFSET.

OFFSET is 1 for A, which appends after the character under the cursor.  The
snapshot is taken here, once, rather than per keystroke -- that is what makes
an entire typing session a single undo."
  (save-undo editor)
  (setf (editor-mode editor) :insert)
  (incf (editor-col editor) offset)
  (setf (editor-goal-col editor) (editor-col editor))
  editor)

;;; --- Normal mode -----------------------------------------------------------

(defun normal-key (editor key)
  "Handle KEY in normal mode, including the G and D prefixes."
  (let ((pending (editor-pending editor)))
    (setf (editor-pending editor) nil)
    (case pending
      (:g
       (if (eql key #\g)
           (apply-motion editor #'motion-buffer-start)
           ;; G is a prefix, not an operator: an unrecognised second key is
           ;; simply a command in its own right, which is what vi does.
           (progn (beep editor) (normal-key editor key))))
      (:d
       (if (eql key #\d)
           (normal-delete-line editor)
           ;; D is an operator waiting for a motion it did not get.  vi aborts
           ;; the whole thing and discards the key rather than executing it.
           (beep editor)))
      (t (normal-command editor key)))))

(defun normal-delete-line (editor)
  "Execute DD: delete the current line and land on the one that takes its place."
  (save-undo editor)
  (delete-line-at (editor-buffer editor) (editor-line editor))
  ;; Deleting the last line moves the cursor up; CLAMP-CURSOR would do this for
  ;; us, but doing it here keeps the column reset explicit.
  (set-cursor editor
              (min (editor-line editor) (buffer-last-line (editor-buffer editor)))
              (editor-col editor))
  editor)

(defun normal-delete-char (editor)
  "Execute X: delete the character under the cursor."
  (let ((buffer (editor-buffer editor))
        (line (editor-line editor))
        (col (editor-col editor)))
    ;; Check before snapshotting.  X on an empty line changes nothing, and it
    ;; must not count as a change -- taking the snapshot first and dropping it
    ;; afterwards would throw away the snapshot from the previous, real change,
    ;; leaving the user with nothing to undo.
    (if (< -1 col (buffer-line-length buffer line))
        (progn (save-undo editor)
               (delete-char-at buffer line col))
        (beep editor)))
  ;; Resync the sticky column: the cursor may be about to be pulled left by
  ;; CLAMP-CURSOR, and a J after that should not jump back out to where $ left
  ;; the goal.
  (set-cursor editor (editor-line editor) (editor-col editor)))

(defun normal-open-below (editor)
  "Execute O: open a blank line below the cursor and start inserting on it."
  (save-undo editor)
  (let ((new-line (open-line-below (editor-buffer editor) (editor-line editor))))
    (setf (editor-mode editor) :insert)
    (set-cursor editor new-line 0))
  editor)

(defun normal-command (editor key)
  "Handle KEY in normal mode with no prefix pending."
  (case key
    ;; Motions.
    ((#\h :left)  (apply-motion editor #'motion-left))
    ((#\l :right) (apply-motion editor #'motion-right))
    ((#\j :down)  (apply-vertical-motion editor #'motion-down))
    ((#\k :up)    (apply-vertical-motion editor #'motion-up))
    (#\w          (apply-motion editor #'motion-word-forward))
    (#\b          (apply-motion editor #'motion-word-back))
    (#\0          (apply-motion editor #'motion-line-start))
    (#\$
     ;; $ parks the sticky column past any possible line so that a run of J
     ;; tracks the right-hand edge of ragged lines.
     (apply-motion editor #'motion-line-end :keep-goal t)
     (setf (editor-goal-col editor) most-positive-fixnum)
     editor)
    (#\G          (apply-motion editor #'motion-buffer-end))

    ;; Prefixes.
    (#\g (setf (editor-pending editor) :g) editor)
    (#\d (setf (editor-pending editor) :d) editor)

    ;; Editing.
    (#\x (normal-delete-char editor))
    (#\i (enter-insert-mode editor))
    (#\a (enter-insert-mode editor :offset 1))
    (#\o (normal-open-below editor))
    (#\u (undo editor))

    ;; The ex line.
    (#\: (setf (editor-mode editor) :ex
               (editor-ex-line editor) "")
         editor)

    (:escape editor)
    (t (beep editor))))

;;; --- Insert mode -----------------------------------------------------------

(defun insert-backspace (editor)
  "Delete the character before the cursor.

A no-op at column zero: vi's default BACKSPACE setting does not let you back
over the start of a line and join it to the one above."
  (let ((col (editor-col editor)))
    (if (zerop col)
        (beep editor)
        (progn
          (delete-char-at (editor-buffer editor) (editor-line editor) (1- col))
          (set-cursor editor (editor-line editor) (1- col))))
    editor))

(defun insert-return (editor)
  "Split the current line at the cursor and continue inserting on the new one."
  (split-line-at (editor-buffer editor) (editor-line editor) (editor-col editor))
  (set-cursor editor (1+ (editor-line editor)) 0))

(defun insert-self (editor ch)
  "Insert CH at the cursor and step over it."
  (insert-char-at (editor-buffer editor) (editor-line editor) (editor-col editor) ch)
  (set-cursor editor (editor-line editor) (1+ (editor-col editor))))

(defun leave-insert-mode (editor)
  "Return to normal mode, stepping the cursor back onto the last typed character."
  (setf (editor-mode editor) :normal)
  (set-cursor editor (editor-line editor) (max 0 (1- (editor-col editor)))))

(defun insert-key (editor key)
  "Handle KEY in insert mode."
  (cond
    ((eq key :escape)    (leave-insert-mode editor))
    ((eq key :return)    (insert-return editor))
    ((eq key :backspace) (insert-backspace editor))
    ((eq key :left)      (apply-motion editor #'motion-left))
    ((eq key :right)     (apply-motion editor #'motion-right))
    ((eq key :down)      (apply-vertical-motion editor #'motion-down))
    ((eq key :up)        (apply-vertical-motion editor #'motion-up))
    ((and (characterp key)
          (or (graphic-char-p key) (char= key #\Tab)))
     (insert-self editor key))
    ;; Control characters other than the ones above have no meaning here.
    ;; Silently ignoring them beats inserting an unprintable byte into the file.
    (t (beep editor))))

;;; --- The ex line -----------------------------------------------------------

(defun ex-key (editor key)
  "Handle KEY while the : prompt is being typed."
  (cond
    ((eq key :escape)
     (setf (editor-mode editor) :normal
           (editor-ex-line editor) "")
     editor)
    ((eq key :return)
     (let ((line (editor-ex-line editor)))
       (setf (editor-mode editor) :normal
             (editor-ex-line editor) "")
       (execute-ex editor line)))
    ((eq key :backspace)
     (let ((line (editor-ex-line editor)))
       (if (zerop (length line))
           ;; Backspacing over the ":" itself abandons the command, as in vi.
           (setf (editor-mode editor) :normal)
           (setf (editor-ex-line editor) (subseq line 0 (1- (length line)))))
       editor))
    ((and (characterp key) (or (graphic-char-p key) (char= key #\Tab)))
     (setf (editor-ex-line editor)
           (concatenate 'string (editor-ex-line editor) (string key)))
     editor)
    (t (beep editor))))

;;; --- The dispatcher --------------------------------------------------------

(defun feed-key (editor key)
  "Drive EDITOR with one decoded KEY and return it.

This is the only entry point into the editor's behaviour.  It clears any stale
status message, dispatches on the mode, then re-establishes the two invariants
every command is allowed to ignore: the cursor is inside the buffer, and the
cursor is on screen."
  (setf (editor-message editor) nil
        (editor-bell editor) nil)
  (ecase (editor-mode editor)
    (:normal (normal-key editor key))
    (:insert (insert-key editor key))
    (:ex     (ex-key editor key)))
  (clamp-cursor editor)
  (ensure-visible editor)
  editor)

(defun feed-keys (editor &rest items)
  "Feed EDITOR every key in ITEMS, where each item is a character, a key
keyword, or a string whose characters are fed one at a time.

  (feed-keys editor \"ihello\" :escape \"dd\")

Chiefly a convenience for tests and for the REPL."
  (dolist (item items editor)
    (etypecase item
      (character (feed-key editor item))
      (keyword   (feed-key editor item))
      (string    (loop for ch across item do (feed-key editor ch))))))
