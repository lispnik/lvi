;;;; view.lisp — a window that shows text the editor made
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A diff, an inspected object, a macro expansion: text to read beside the
;;;; file, in a window above it. The buffer is of kind :view and is named by its
;;;; title; showing the same title again reuses its window. :q closes it.

(in-package #:lvi)

(defun view-buffer-p (b) (eq (buffer-kind b) :view))

(defun view-window (ed title)
  "A window that already shows the view TITLE, or NIL."
  (find-if (lambda (w)
             (let ((b (win-buffer w)))
               (and (view-buffer-p b) (equal (buffer-property b :title) title))))
           (editor-windows ed)))

(defun show-view (ed title text &key lisp (line 0) message)
  "Show TEXT in the view window TITLE, which becomes current. Returns its buffer."
  (let ((here (editor-buffer ed))
        (w (view-window ed title)))
    (cond ((and (view-buffer-p here) (equal (buffer-property here :title) title)))
          (w (select-window ed w))
          (t
           ;; With no room for another window the view takes this one; ^^ comes back.
           (handler-case (split-window ed :stacked)
             (vi-error () nil))
           (let ((b (make-buffer)))
             (setf (buffer-kind b) :view
                   (buffer-property b :title) title)
             (switch-to-buffer ed b))))
    (let ((b (editor-buffer ed)))
      (set-buffer-string b text)
      (setf (buffer-lisp b) lisp
            (option :lisp) (and lisp t)
            (editor-mode ed) :normal
            (editor-redraw-full ed) t
            (window-top ed) 0)
      (set-cursor ed (min line (last-line b)) 0)
      (when message (set-message ed "~A" message))
      b)))
