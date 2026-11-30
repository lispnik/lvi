;;;; hex/state.lisp — what a buffer remembers while it is shown as bytes
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A buffer in the hex view has its HEX flag set and a HEXVIEW among its
;;;; properties. The rest of the editor needs only the flag; everything else
;;;; about the view is here, reached through BUFFER-HEX-PANE and the like.

(in-package #:lvi)

(defstruct hexview
  (pane :hex)         ; :hex or :text, where the cursor is
  (nibble 0)          ; 1 while the second digit of a byte is awaited
  state               ; :insert or :replace while bytes are typed
  anchor              ; offset where a selection began
  (origin 0)          ; an offset that starts a row
  peer                ; the buffer this one is compared with
  diff                ; the comparison (diff.lisp) this buffer and its peer are in
  (bookmarks '())     ; ((name . tracker) ...)
  search              ; (pattern . forward) of the last search
  change-cache        ; where the bytes differ from what is saved
  highlight)          ; (start . end) of bytes marked for a result being looked at

(defvar *blank-hexview* (make-hexview)
  "What a buffer that has never been in the hex view reads its state from. Never changed.")

(defun buffer-hexview (b &optional create)
  "B's hex view state. With CREATE it is made if B has none; otherwise a blank one is read."
  (or (buffer-property b :hexview)
      (if create
          (setf (buffer-property b :hexview) (make-hexview))
          *blank-hexview*)))

(macrolet ((define-accessors (&rest fields)
             `(progn
                ,@(loop for field in fields
                        for name = (intern (format nil "BUFFER-HEX-~A" field))
                        for slot = (intern (format nil "HEXVIEW-~A" field))
                        collect `(defun ,name (b) (,slot (buffer-hexview b)))
                        collect `(defun (setf ,name) (value b)
                                   (setf (,slot (buffer-hexview b t)) value))))))
  (define-accessors pane nibble state anchor origin peer diff bookmarks search change-cache highlight))

(defun hex-buffer-p (b) (and (buffer-hex b) t))

(defun require-hex (ed)
  (let ((b (editor-buffer ed)))
    (unless (hex-buffer-p b) (vi-error "Not a hex view: use :hex first"))
    b))

(defun set-byte-mode-flags (b)
  "Make B a buffer of bytes, its hex view state as new."
  (setf (buffer-hex b) t
        (buffer-binary b) t
        (buffer-line-ending b) :lf
        ;; The text is every byte of the file, final newline included.
        (buffer-missing-eol b) t
        ;; What was last searched for is worth keeping from one visit to the next.
        (buffer-property b :hexview) (make-hexview :search (buffer-hex-search b))))
