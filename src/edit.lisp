;;;; src/edit.lisp — buffer mutations and undo.
;;;;
;;;; Line strings are never mutated in place, only replaced.  That is what lets
;;;; the undo snapshot get away with copying the line vector and sharing the
;;;; strings inside it: nothing can reach back and alter a line the snapshot is
;;;; still holding.

(in-package #:lvi)

;;; --- Line-level mutations --------------------------------------------------

(defun delete-char-at (buffer line col)
  "Delete the character at LINE, COL.  Returns true when something was deleted.

Deleting on an empty line, or past the end of a line, is a no-op rather than an
error -- X on a blank line is a thing users do."
  (let ((text (buffer-line buffer line)))
    (when (and (>= col 0) (< col (length text)))
      (setf (buffer-line buffer line)
            (concatenate 'string (subseq text 0 col) (subseq text (1+ col))))
      t)))

(defun insert-char-at (buffer line col ch)
  "Insert CH into LINE at COL.  COL may be one past the end, which appends."
  (let* ((text (buffer-line buffer line))
         (col (min (max col 0) (length text))))
    (setf (buffer-line buffer line)
          (concatenate 'string (subseq text 0 col) (string ch) (subseq text col)))
    t))

(defun delete-line-at (buffer line)
  "Delete LINE from BUFFER.

Deleting the only line leaves one empty line rather than an empty buffer,
preserving the never-empty invariant.  Returns the deleted text."
  (let ((lines (buffer-lines buffer))
        (deleted (buffer-line buffer line)))
    (cond
      ((= (buffer-line-count buffer) 1)
       (setf (aref lines 0) ""))
      (t
       (loop for i from line below (1- (fill-pointer lines))
             do (setf (aref lines i) (aref lines (1+ i))))
       (decf (fill-pointer lines))))
    (setf (buffer-modifiedp buffer) t)
    deleted))

(defun insert-line-at (buffer line text)
  "Insert TEXT as a new line at index LINE, shifting later lines down."
  (let ((lines (buffer-lines buffer)))
    (vector-push-extend "" lines)
    (loop for i downfrom (1- (fill-pointer lines)) above line
          do (setf (aref lines i) (aref lines (1- i))))
    (setf (aref lines line) text
          (buffer-modifiedp buffer) t)
    text))

(defun split-line-at (buffer line col)
  "Split LINE at COL, moving the remainder onto a new line below.

This is what Return does in insert mode.  A split at column zero leaves a blank
line above; a split at the end of the line leaves a blank line below."
  (let* ((text (buffer-line buffer line))
         (col (min (max col 0) (length text))))
    (setf (buffer-line buffer line) (subseq text 0 col))
    (insert-line-at buffer (1+ line) (subseq text col))))

(defun open-line-below (buffer line)
  "Insert an empty line below LINE and return its index -- vi's O."
  (insert-line-at buffer (1+ line) "")
  (1+ line))

;;; --- Undo ------------------------------------------------------------------
;;;
;;; One level, as in the original vi, and U toggles: the saved state and the
;;; live state are swapped rather than the saved state being popped, so U undoes
;;; and a second U redoes.  Falling out of that for free is the reason to
;;; implement it as a swap and not as a stack of depth one.

(defstruct (undo-state (:constructor %make-undo-state))
  "A snapshot of everything U has to be able to put back."
  (lines nil)
  (line 0 :type fixnum)
  (col 0 :type fixnum)
  (modifiedp nil :type boolean))

(defun copy-line-vector (lines)
  "Return a fresh adjustable copy of LINES sharing the line strings themselves."
  (let* ((n (fill-pointer lines))
         (copy (make-array n :adjustable t :fill-pointer n)))
    (loop for i below n do (setf (aref copy i) (aref lines i)))
    copy))

(defun capture-undo-state (editor)
  "Return an UNDO-STATE describing EDITOR as it stands right now."
  (%make-undo-state :lines (copy-line-vector (buffer-lines (editor-buffer editor)))
                    :line (editor-line editor)
                    :col (editor-col editor)
                    :modifiedp (buffer-modifiedp (editor-buffer editor))))

(defun save-undo (editor)
  "Snapshot EDITOR before a change, discarding any previous snapshot.

Called once per logical change -- before X, before DD, and on ENTERING insert
mode rather than on each keystroke, so that a whole typing session undoes in
one go, as it does in vi."
  (setf (editor-undo editor) (capture-undo-state editor))
  editor)

(defun undo (editor)
  "Swap EDITOR with its undo snapshot.  A second call redoes.

With nothing yet snapshotted this reports \"Already at oldest change\" and
leaves the buffer alone."
  (let ((saved (editor-undo editor)))
    (if (null saved)
        (progn (set-message editor "Already at oldest change")
               (beep editor))
        (let ((current (capture-undo-state editor))
              (buffer (editor-buffer editor)))
          (setf (buffer-lines buffer) (undo-state-lines saved)
                (buffer-modifiedp buffer) (undo-state-modifiedp saved)
                (editor-line editor) (undo-state-line saved)
                (editor-col editor) (undo-state-col saved)
                (editor-goal-col editor) (undo-state-col saved)
                (editor-undo editor) current)))
    editor))
