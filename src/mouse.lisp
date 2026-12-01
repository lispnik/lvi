;;;; mouse.lisp — pasted text and the mouse
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The terminal is asked to put brackets round text that is pasted, so the
;;;; editor can tell it from typing: it arrives as one key, <Paste>, with the
;;;; text beside it, and goes in as it is, with no mappings, abbreviations or
;;;; automatic indent applied and as one change to undo.
;;;;
;;;; With 'mouse' set the terminal also reports the left button and the wheel.
;;;; A report arrives as the key <Mouse>, with what happened and where beside
;;;; it. Both are keys like any other: each mode binds them and says what they
;;;; do there.

(in-package #:lvi)

(defoption mouse :default t
  :doc "Let the mouse move the cursor, select text and scroll.
While it is set the terminal gives lvi the mouse; most terminals still make
their own selection while Shift (or Option) is held."
  :on-change (lambda (value) (when *terminal* (terminal-mouse *terminal* value))))

(defparameter +wheel-lines+ 3 "Lines one notch of the wheel scrolls.")

;;; Pasted text

(defun one-line (text)
  "TEXT as it can go on a command line: no line end at its end, a space for each one inside."
  (substitute #\Space #\Newline (string-right-trim '(#\Newline) text)))

(defcommand paste-text ("<Paste>") (:repeat t) (ed cmd)
  "Insert the text pasted from the terminal before the cursor.
It goes in exactly as it is: nothing in it is taken for a command. One u
takes it out again, and . puts it in once more."
  (let ((text (or (editor-pasted ed) "")))
    (when (plusp (length text))
      (insert-at-cursor ed text)
      (when (> (cursor-col ed) 0) (decf (cursor-col ed)))
      (clamp-cursor ed)
      (update-want-col ed))))

(definsert insert-paste ("<Paste>") (ed state)
  "Insert the text pasted from the terminal.
It goes in exactly as it is, with no mapping, abbreviation or automatic
indent applied to it."
  (insert-at-cursor ed (or (editor-pasted ed) "")))

(defvisual visual-paste ("<Paste>") () (ed region cmd)
  "Replace the selection with the text pasted from the terminal."
  (when (eq (region-kind region) :block) (vi-error "Not over a block: select characters or lines"))
  (let ((text (or (editor-pasted ed) "")))
    (buffer-replace (editor-buffer ed) (region-start region) (region-end region)
                    (if (eq (region-kind region) :line)
                        (concatenate 'string (string-right-trim '(#\Newline) text) (string #\Newline))
                        text))
    (goto-offset ed (region-start region))))

(defcmdline cmdline-paste ("<Paste>") (ed state)
  "Add the text pasted from the terminal to the line; a line end in it becomes a space."
  (loop for ch across (one-line (or (editor-pasted ed) ""))
        do (vector-push-extend ch (cl-text state))))

;;; Where the mouse is

(defun window-position-at (ed row col)
  "The line and column of the text drawn at ROW and COL of the current window,
counted from its top left corner. Below the last line, the last line."
  (let* ((b (editor-buffer ed))
         (nw (number-width ed))
         (width (text-width ed))
         (wrap (option :wrap))
         (r 0))
    (loop for line from (window-top ed) to (last-line b) do
      (let ((text (line-text b line)))
        (multiple-value-bind (cells attrs starts) (layout-line ed text line width)
          (declare (ignore attrs))
          (let ((height (if wrap (max 1 (ceiling (fill-pointer cells) width)) 1)))
            (when (< row (+ r height))
              (let* ((x (max 0 (- col nw)))
                     (cell (if wrap (+ (* (- row r) width) x) (+ (window-leftcol ed) x)))
                     (len (length text))
                     ;; The character whose cells hold CELL: the last that starts at or before it.
                     (after (position-if (lambda (start) (> start cell)) starts :end (1+ len))))
                (return-from window-position-at
                  (values line (if after (max 0 (1- after)) len)))))
            (incf r height)))))
    (values (last-line b) 0)))

(defun window-at (ed row col)
  "The window drawn at ROW and COL of the screen: (values win row col), the
last two counted from the window's corner. WIN is T for the only window, and
NIL where there is none (the message line)."
  (if (editor-layout ed)
      (let ((w (find-if (lambda (w) (and (<= (win-y w) row) (< row (+ (win-y w) (win-h w)))
                                         (<= (win-x w) col) (< col (+ (win-x w) (win-w w)))))
                        (editor-windows ed))))
        (and w (values w (- row (win-y w)) (- col (win-x w)))))
      (and (< row (1- (editor-rows ed))) (values t row col))))

(defun call-in-window (ed w fn)
  (if (eq w t) (funcall fn) (call-with-win ed w fn)))

(defun mouse-target (ed)
  "Where the last mouse report points: (values win line col). LINE is NIL on a
status line and in a hex view; WIN is NIL off every window."
  (destructuring-bind (&optional kind (row 0) (col 0)) (editor-mouse-event ed)
    (declare (ignore kind))
    (multiple-value-bind (w r c) (window-at ed row col)
      (if (null w)
          nil
          (multiple-value-bind (line column)
              (call-in-window ed w
                              (lambda ()
                                (and (< r (editor-text-rows ed))
                                     (not (buffer-hex (editor-buffer ed)))
                                     (window-position-at ed r c))))
            (values w line column))))))

(defun mouse-kind (ed) (first (editor-mouse-event ed)))

(defun current-window-p (ed w)
  (or (eq w t) (eq w (editor-current-win ed))))

(defun mouse-scroll (ed)
  "Scroll the window under the mouse a notch of the wheel."
  (let ((w (mouse-target ed))
        (n (if (eq (mouse-kind ed) :wheel-up) (- +wheel-lines+) +wheel-lines+)))
    (when w
      (call-in-window ed w (lambda ()
                             (unless (buffer-hex (editor-buffer ed)) (scroll-lines ed n))))
      (setf (editor-redraw-full ed) t))))

(defun mouse-go (ed &key (other-windows t))
  "Put the cursor where the mouse is, going to the window it is in. True if it is on text."
  (multiple-value-bind (w line col) (mouse-target ed)
    (when (and w (or other-windows (current-window-p ed w)))
      (unless (current-window-p ed w) (select-window ed w))
      (when line
        (set-cursor ed line col)
        (clamp-cursor ed)
        (update-want-col ed)
        t))))

;;; What it does in each mode

(defcommand mouse ("<Mouse>") (:undo nil) (ed cmd)
  "The mouse: click to put the cursor there, drag to select, turn the wheel to scroll.
A click in another window goes to that window. Dragging with the button held
selects characters as v does, and the selection takes any visual-mode
command. The wheel scrolls the window the pointer is over, three lines a
notch. :set nomouse gives the mouse back to the terminal."
  (case (mouse-kind ed)
    ((:wheel-up :wheel-down) (mouse-scroll ed))
    (:press
     (setf (editor-mouse-anchor ed)
           (and (mouse-go ed)
                (list (editor-buffer ed) (cursor-line ed) (cursor-col ed)))))
    (:drag
     (destructuring-bind (&optional buffer line col) (editor-mouse-anchor ed)
       (when (and buffer (eq buffer (editor-buffer ed)) (<= line (last-line buffer)))
         ;; Select from where the button went down; visual mode then follows the mouse.
         (set-cursor ed line col)
         (clamp-cursor ed)
         (push-keys ed (list :mouse) :noremap t)
         (run-visual ed :char))))
    (t nil)))

(defvisual visual-mouse ("<Mouse>") () (ed region cmd)
  "The mouse: drag to stretch the selection, click to end it, turn the wheel to scroll."
  (case (mouse-kind ed)
    ((:wheel-up :wheel-down) (mouse-scroll ed) :stay)
    (:drag (mouse-go ed :other-windows nil) :stay)
    (:press
     ;; A new click: leave visual mode and let normal mode have it.
     (push-keys ed (list :mouse) :noremap t)
     nil)
    (t :stay)))

(definsert insert-mouse ("<Mouse>") (ed state)
  "The mouse: click to go on typing there, turn the wheel to scroll."
  (case (mouse-kind ed)
    ((:wheel-up :wheel-down) (mouse-scroll ed))
    (:press
     (multiple-value-bind (w line col) (mouse-target ed)
       (when (and w line (current-window-p ed w))
         ;; In insert mode the cursor can stand after the last character.
         (setf (cursor-line ed) line
               (cursor-col ed) (min col (line-length (editor-buffer ed) line))))))
    (t nil)))

(defcmdline cmdline-mouse ("<Mouse>") (ed state)
  "The mouse does nothing while a command line is being typed."
  nil)
