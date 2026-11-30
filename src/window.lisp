;;;; window.lisp — split windows
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The editor object always holds the state of the current window: its
;;;; buffer, cursor, scroll position and size. While there is one window that
;;;; is all there is and LAYOUT is NIL. After a split, LAYOUT is a tree whose
;;;; leaves are WIN structures; a WIN keeps the state of a window while another
;;;; is current. Selecting a window saves the editor's state into the old WIN
;;;; and loads the new one, so the rest of the editor never sees windows.
;;;;
;;;; Windows divide their parent's space equally. A window's height includes
;;;; its status line; side-by-side windows are separated by one column.

(in-package #:lvi)

(defstruct win
  buffer
  (line 0) (col 0) (want-col 0) (top 0) (leftcol 0)
  (y 0) (x 0) (h 0) (w 0)
  (fixed nil))        ; a height to keep when stacked, or NIL to share equally

(defstruct wsplit
  dir                 ; :stacked (one above the other) or :side
  children)

(defparameter +min-win-height+ 2 "One line of text and the status line.")
(defparameter +min-win-width+ 4)

;;; The tree

(defun node-windows (node)
  (cond ((null node) '())
        ((win-p node) (list node))
        (t (mapcan #'node-windows (wsplit-children node)))))

(defun editor-windows (ed)
  "The windows in order, top to bottom and left to right; NIL while there is only one."
  (node-windows (editor-layout ed)))

(defun window-count (ed)
  (max 1 (length (editor-windows ed))))

(defun other-windows (ed)
  (remove (editor-current-win ed) (editor-windows ed)))

(defun buffer-in-other-window-p (ed b)
  (and (find b (other-windows ed) :key #'win-buffer) t))

(defun replace-buffer-in-windows (ed old new)
  "Point the other windows showing OLD at NEW (a fresh copy of the same file)."
  (dolist (w (other-windows ed))
    (when (eq (win-buffer w) old)
      (setf (win-buffer w) new (win-line w) 0 (win-col w) 0 (win-top w) 0 (win-leftcol w) 0))))

(defun popup-buffer-p (b)
  "True for the history and results windows, which open above a window and give way to it."
  (member (buffer-kind b) '(:history :hexlist)))

(defun node-parent (root node)
  (when (wsplit-p root)
    (if (member node (wsplit-children root))
        root
        (some (lambda (child) (node-parent child node)) (wsplit-children root)))))

;;; Geometry

(defun layout-node (node y x h w)
  (if (win-p node)
      (setf (win-y node) y (win-x node) x (win-h node) h (win-w node) w)
      (let* ((children (wsplit-children node))
             (n (length children)))
        (if (eq (wsplit-dir node) :stacked)
            (let* ((fixed (remove-if-not (lambda (c) (and (win-p c) (win-fixed c))) children))
                   (fixed-total (reduce #'+ fixed :key #'win-fixed))
                   (flex (- n (length fixed))))
              ;; Fixed heights are honored only while the others keep a usable share.
              (unless (and (plusp flex) (>= (- h fixed-total) (* flex (1+ +min-win-height+))))
                (setf fixed '() fixed-total 0 flex n))
              (multiple-value-bind (each extra) (floor (- h fixed-total) flex)
                (dolist (child children)
                  (let ((ch (cond ((member child fixed) (win-fixed child))
                                  (t (prog1 (+ each (if (plusp extra) 1 0)) (decf extra))))))
                    (layout-node child y x ch w)
                    (incf y ch)))))
            ;; N windows share the width left after N-1 separator columns.
            (multiple-value-bind (each extra) (floor (- w (1- n)) n)
              (dolist (child children)
                (let ((cw (+ each (if (plusp extra) 1 0))))
                  (decf extra)
                  (layout-node child y x h cw)
                  (incf x (1+ cw)))))))))

(defun layout-windows (ed)
  "Give every window its place on the screen and the editor the size of the current one."
  (when (editor-layout ed)
    (layout-node (editor-layout ed) 0 0 (1- (editor-screen-rows ed)) (editor-screen-cols ed))
    (apply-win-size ed (editor-current-win ed))))

(defun apply-win-size (ed w)
  ;; ROWS counts the message line, as it does with a single window.
  (setf (editor-rows ed) (1+ (win-h w))
        (editor-cols ed) (win-w w)))

(defun set-screen-size (ed rows cols)
  (setf (editor-screen-rows ed) rows
        (editor-screen-cols ed) cols)
  (if (editor-layout ed)
      (layout-windows ed)
      (setf (editor-rows ed) rows
            (editor-cols ed) cols)))

(defun layout-fits-p (ed)
  (every (lambda (w) (and (>= (win-h w) +min-win-height+) (>= (win-w w) +min-win-width+)))
         (editor-windows ed)))

;;; Saving and loading window state

(defun save-win (ed w)
  (setf (win-buffer w) (editor-buffer ed)
        (win-line w) (cursor-line ed)
        (win-col w) (cursor-col ed)
        (win-want-col w) (want-col ed)
        (win-top w) (window-top ed)
        (win-leftcol w) (window-leftcol ed))
  ;; Only the history window keeps a height of its own.
  (unless (popup-buffer-p (editor-buffer ed)) (setf (win-fixed w) nil))
  w)

(defun load-win (ed w)
  (setf (editor-buffer ed) (win-buffer w)
        (cursor-line ed) (win-line w)
        (cursor-col ed) (win-col w)
        (want-col ed) (win-want-col w)
        (window-top ed) (win-top w)
        (window-leftcol ed) (win-leftcol w))
  (apply-win-size ed w)
  ;; The buffer may have changed under this window.
  (clamp-cursor ed)
  w)

(defun call-with-win (ed w fn)
  "Call FN with window W's state loaded into the editor, as when rendering it."
  (let ((current (editor-current-win ed)))
    (if (eq w current)
        (funcall fn)
        (let ((visual (visual-mode ed)))
          (save-win ed current)
          (unwind-protect
               (progn (load-win ed w)
                      ;; A selection belongs to the current window only.
                      (setf (visual-mode ed) nil)
                      (multiple-value-prog1 (funcall fn)
                        (save-win ed w)))
            (setf (visual-mode ed) visual)
            (load-win ed current))))))

;;; Selecting, splitting, closing

(defun select-window (ed w)
  (let ((current (editor-current-win ed)))
    (unless (eq w current)
      (let ((old-buffer (editor-buffer ed)))
        (when (eq (buffer-kind old-buffer) :file) (ignore-errors (swap-idle ed)))
        (save-win ed current)
        (setf (editor-current-win ed) w)
        (load-win ed w)
        (setf (editor-redraw-full ed) t)
        (unless (eq old-buffer (editor-buffer ed))
          (run-hooks ed :buf-enter)))))
  w)

(defun ensure-layout (ed)
  "Make the single window a real one, ready to be split."
  (unless (editor-layout ed)
    (unless (editor-screen-rows ed)
      (setf (editor-screen-rows ed) (editor-rows ed)
            (editor-screen-cols ed) (editor-cols ed)))
    (let ((w (save-win ed (make-win))))
      (setf (editor-layout ed) w
            (editor-current-win ed) w))))

(defun collapse-layout (ed)
  "Back to one window: the editor alone holds its state."
  (setf (editor-layout ed) nil
        (editor-current-win ed) nil
        (editor-rows ed) (editor-screen-rows ed)
        (editor-cols ed) (editor-screen-cols ed)
        (editor-redraw-full ed) t)
  (clamp-cursor ed))

(defun remove-window-node (ed w)
  "Take W out of the tree, folding splits left with one child."
  (let* ((root (editor-layout ed))
         (parent (node-parent root w)))
    (setf (wsplit-children parent) (remove w (wsplit-children parent)))
    (when (null (rest (wsplit-children parent)))
      (let ((only (first (wsplit-children parent)))
            (grand (node-parent root parent)))
        (if grand
            (setf (wsplit-children grand) (substitute only parent (wsplit-children grand)))
            (setf (editor-layout ed) only))))))

(defun split-window (ed dir)
  "Split the current window. The new window, above or to the left, shows the
same buffer and becomes current."
  (ensure-layout ed)
  (let* ((current (save-win ed (editor-current-win ed)))
         (new (copy-win current))
         (root (editor-layout ed))
         (parent (node-parent root current)))
    (cond ((and parent (eq (wsplit-dir parent) dir))
           (setf (wsplit-children parent)
                 (loop for child in (wsplit-children parent)
                       when (eq child current) collect new
                       collect child)))
          (parent
           (setf (wsplit-children parent)
                 (substitute (make-wsplit :dir dir :children (list new current))
                             current (wsplit-children parent))))
          (t (setf (editor-layout ed) (make-wsplit :dir dir :children (list new current)))))
    (layout-windows ed)
    (unless (layout-fits-p ed)
      (remove-window-node ed new)
      (if (win-p (editor-layout ed)) (collapse-layout ed) (layout-windows ed))
      (vi-error "Not enough room"))
    (setf (editor-current-win ed) new
          (editor-redraw-full ed) t)
    (load-win ed new)
    new))

(defun close-window (ed)
  "Close the current window; its buffer stays in the buffer list."
  (let ((windows (editor-windows ed))
        (current (editor-current-win ed)))
    (when (null (rest windows)) (vi-error "Cannot close the last window"))
    (when (eq (buffer-kind (editor-buffer ed)) :hexlist) (hexlist-closing ed))
    (let* ((pos (position current windows))
           (origin (editor-history-origin ed))
           (next (cond ((and (popup-buffer-p (editor-buffer ed))
                             (not (eq origin current)) (member origin windows))
                        ;; The history window gives way to the window it came from.
                        origin)
                       ((plusp pos) (nth (1- pos) windows))
                       (t (second windows))))
           (old-buffer (editor-buffer ed)))
      (when (eq (buffer-kind old-buffer) :file) (ignore-errors (swap-idle ed)))
      (register-file-buffer ed old-buffer)
      (remove-window-node ed current)
      (setf (editor-current-win ed) next)
      (if (win-p (editor-layout ed))
          (progn (load-win ed next) (collapse-layout ed))
          (progn (layout-windows ed) (load-win ed next)))
      (setf (editor-redraw-full ed) t)
      (unless (eq old-buffer (editor-buffer ed)) (run-hooks ed :buf-enter)))))

(defun register-file-buffer (ed b)
  (when (eq (buffer-kind b) :file) (register-buffer ed b)))

(defun only-window (ed)
  "Close every window but the current one."
  (when (editor-layout ed)
    (dolist (w (other-windows ed)) (register-file-buffer ed (win-buffer w)))
    (collapse-layout ed)))

(defun window-in-direction (ed direction)
  "The window next to the current one in DIRECTION (:up :down :left :right), or NIL."
  (let ((c (editor-current-win ed)))
    (flet ((overlap-p (a1 an b1 bn) (and (< a1 (+ b1 bn)) (< b1 (+ a1 an)))))
      (find-if (lambda (w)
                 (and (not (eq w c))
                      (ecase direction
                        (:down (and (= (win-y w) (+ (win-y c) (win-h c)))
                                    (overlap-p (win-x w) (win-w w) (win-x c) (win-w c))))
                        (:up (and (= (+ (win-y w) (win-h w)) (win-y c))
                                  (overlap-p (win-x w) (win-w w) (win-x c) (win-w c))))
                        (:right (and (= (win-x w) (+ (win-x c) (win-w c) 1))
                                     (overlap-p (win-y w) (win-h w) (win-y c) (win-h c))))
                        (:left (and (= (+ (win-x w) (win-w w) 1) (win-x c))
                                    (overlap-p (win-y w) (win-h w) (win-y c) (win-h c)))))))
               (editor-windows ed)))))
