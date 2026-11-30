;;;; byteview.lisp — one buffer as text or as bytes, and undo across the two
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The same file is two different ropes: characters for the text view, bytes
;;;; for the hex view. Changing view turns the buffer's rope into the other
;;;; kind. Undo steps are ropes too, and each says which view it was made in
;;;; (BUFFER-VIEW-TAG); a step from the other view is turned into this one when
;;;; it is undone to, so undo history survives the change. Each buffer remembers
;;;; the ropes it has turned, both ways, so going to the hex view and straight
;;;; back gives the very same text and nothing is converted twice.
;;;;
;;;; A rope held in memory is converted through its bytes. A rope over file
;;;; leaves is too big for that. To bytes it goes leaf by leaf: a file leaf names
;;;; the same bytes of the same private copy, read as bytes. To text it is
;;;; written out as a new private copy, which is read as any large file is.

(in-package #:lvi)

(defun set-byte-mode-flags (b)
  (setf (buffer-hex b) t
        (buffer-binary b) t
        (buffer-line-ending b) :lf
        ;; The text is every byte of the file, final newline included.
        (buffer-missing-eol b) t
        (buffer-hex-pane b) :hex
        (buffer-hex-nibble b) 0
        (buffer-hex-state b) nil
        (buffer-hex-anchor b) nil
        (buffer-hex-origin b) 0
        (buffer-hex-peer b) nil
        (buffer-hex-diff b) nil
        (buffer-hex-bookmarks b) '()
        (buffer-hex-change-cache b) nil))

(defun tag-hex-p (tag) (eq (first tag) :hex))

(defun apply-view-tag (b tag)
  "Give text buffer B the line ending and final newline that TAG's rope was read with."
  (when (and tag (not (tag-hex-p tag)) (not (buffer-hex b)))
    (destructuring-bind (ending missing binary) (rest tag)
      (setf (buffer-line-ending b) ending
            (buffer-missing-eol b) missing
            (buffer-binary b) binary))))

(defun large-rope-p (r)
  "True if some of R is in a file, not in memory."
  (< (rope-mem r) (rope-chars r)))

(defun small-text-to-bytes (rope tag)
  (destructuring-bind (ending missing binary) (rest tag)
    (declare (ignore binary))
    (let* ((crlf (eq ending :crlf))
           (text (rope-string rope))
           (octets (encode-text-for-file
                    ;; The final newline is not in the text; an empty buffer is an empty file.
                    (if (or missing (zerop (length text)))
                        text
                        (concatenate 'string text (string #\Newline)))
                    crlf)))
      (values (string-to-rope (bytes-to-chars octets)) '(:hex)))))

(defun small-bytes-to-text (rope)
  (multiple-value-bind (raw converted) (decode-octets (chars-to-bytes (rope-string rope)))
    (let ((binary (binary-text-p raw converted)))
      (multiple-value-bind (text ending missing) (file-text-to-buffer-text raw binary)
        (values (string-to-rope text) (list :text ending missing binary))))))

(defun source-bytes-twin (b source)
  "A source that reads the file of SOURCE as bytes."
  (or (find source (buffer-sources b) :key #'file-source-twin-of)
      (let ((twin (open-file-source (file-source-path source) :bytes t)))
        (setf (file-source-twin-of twin) source
              (buffer-sources b) (append (buffer-sources b) (list twin)))
        twin)))

(defun large-text-to-bytes (b rope tag)
  (destructuring-bind (ending missing binary) (rest tag)
    (declare (ignore binary))
    (let ((crlf (eq ending :crlf))
          (parts (make-array 64 :adjustable t :fill-pointer 0)))
      (map-rope-leaves
       (lambda (leaf)
         (let ((source (and (file-leaf-p leaf) (%leaf-source leaf))))
           (if (and source (not (file-source-bytes source))
                    (eq (and (file-source-crlf source) t) crlf))
                ;; The leaf's bytes in the file are its bytes in the hex view, and
                ;; every newline of the text is one LF byte.
                (vector-push-extend
                 (%make-file-leaf (source-bytes-twin b source) (%leaf-start leaf) (%leaf-bytes leaf)
                                  (%leaf-bytes leaf) (rope-lines leaf))
                 parts)
                (let ((chars (bytes-to-chars (encode-text-for-file (leaf-text leaf) crlf))))
                  (loop for start from 0 below (length chars) by +leaf-max+
                        do (vector-push-extend
                            (make-leaf (subseq chars start (min (length chars) (+ start +leaf-max+))))
                            parts))))))
       rope)
      (unless (or missing (zerop (rope-chars rope)))
        (vector-push-extend (make-leaf (if crlf (coerce '(#\Return #\Newline) 'string) (string #\Newline)))
                            parts))
      ;; Not joined with ROPE-CONCAT, which would read small file leaves to merge them.
      (values (leaves-to-rope parts) '(:hex)))))

(defun large-bytes-to-text (b rope)
  (let ((copy (private-copy-path b)))
    (handler-bind ((error (lambda (e) (declare (ignore e))
                            (ignore-errors (delete-file (uiop:parse-native-namestring copy))))))
      (with-private-output (out copy)
        (write-rope-octets rope out nil))
      (multiple-value-bind (chunks raw nul last-byte) (scan-and-copy-file copy nil)
        (multiple-value-bind (text source binary crlf final-newline)
            (text-rope-over-copy copy chunks raw nul last-byte)
          (setf (buffer-sources b) (append (buffer-sources b) (list source)))
          (values text (list :text (if crlf :crlf :lf) (not final-newline) binary)))))))

(defun rope-in-view (b rope tag to-hex &key (slow t))
  "ROPE, which is the kind of text TAG says, as bytes (TO-HEX) or as text:
(values rope tag). Without SLOW, NIL if that would mean copying a large file."
  (if (eq (tag-hex-p tag) (and to-hex t))
      (values rope tag)
      (let* ((memo (buffer-view-memo b))
             (known (gethash rope memo)))
        (if (and known (equal (first known) tag))
            (values (second known) (third known))
            (multiple-value-bind (new new-tag)
                (cond ((not (large-rope-p rope))
                       (if to-hex (small-text-to-bytes rope tag) (small-bytes-to-text rope)))
                      (to-hex (large-text-to-bytes b rope tag))
                      (slow (large-bytes-to-text b rope))
                      (t (return-from rope-in-view nil)))
              (setf (gethash rope memo) (list tag new new-tag)
                    (gethash new memo) (list new-tag rope tag))
              (values new new-tag))))))

(defun view-cursor (from line col to to-hex)
  "Where the place LINE COL of rope FROM is in TO, the same file in the other
view: (values line col). Both have the same newlines, so the line is the same."
  (let* ((line (min line (rope-lines from)))
         (start (rope-line-start from line))
         (prefix (rope-substring from start (+ start col))))
    (values (min line (rope-lines to))
            (if to-hex
                (length (encode-string prefix))
                (length (decode-octets (chars-to-bytes prefix)))))))

(defun undo-entry-in-view (ed entry)
  "The undo step ENTRY as (values rope line col tag) for the view the buffer is in now."
  (destructuring-bind (rope line col &optional tag) entry
    (let* ((b (editor-buffer ed))
           (to-hex (hex-buffer-p b)))
      (if (or (null tag) (eq (tag-hex-p tag) to-hex))
          (values rope line col tag)
          (multiple-value-bind (new new-tag) (rope-in-view b rope tag to-hex :slow nil)
            (unless new
              (vi-error "That change to a large file was made in the hex view: :hex, then undo"))
            (multiple-value-bind (l c) (view-cursor rope line col new to-hex)
              (values new l c new-tag)))))))

(defun buffer-file-octets (b)
  "The bytes a text buffer stands for: what its file holds, or would once written."
  (chars-to-bytes (rope-string (rope-in-view b (buffer-text b) (buffer-view-tag b) t))))

(defun reset-windows-on (ed b)
  "The other windows showing B start again at its top: their positions were in other units."
  (dolist (w (other-windows ed))
    (when (eq (win-buffer w) b)
      (setf (win-line w) 0 (win-col w) 0 (win-top w) 0 (win-leftcol w) 0))))

(defun switch-buffer-mode (ed to-hex)
  "Turn the current buffer into a hex view or back into text."
  (let ((b (editor-buffer ed)))
    (unless (eq (buffer-kind b) :file) (vi-error "Only a file buffer has a hex view"))
    (unless (eq (and to-hex t) (hex-buffer-p b))
      (let ((old (buffer-text b))
            (old-saved (buffer-saved-text b))
            (tag (buffer-view-tag b)))
        (multiple-value-bind (text new-tag) (rope-in-view b old tag to-hex)
          (multiple-value-bind (line col) (view-cursor old (cursor-line ed) (cursor-col ed) text to-hex)
            (let ((saved (if (eq old-saved old)
                             text
                             ;; Unsaved changes are still unsaved. What was saved is kept
                             ;; too, to show what changed, unless that takes a copy of a large file.
                             (or (rope-in-view b old-saved tag to-hex :slow nil) (make-leaf ""))))
                  (peer (buffer-hex-peer b)))
              (when peer (end-hex-diff b))
              (setf (buffer-text b) text
                    (buffer-saved-text b) saved
                    ;; Marks were offsets into the other rope.
                    (buffer-trackers b) '()
                    (buffer-tracker-sets b) '())
              (clrhash (buffer-marks b))
              (cond (to-hex (set-byte-mode-flags b))
                    (t (setf (buffer-hex b) nil)
                       (apply-view-tag b new-tag)))
              (setf (buffer-swap-root b) nil
                    (buffer-seen-root b) nil
                    (buffer-syntax-cache b) nil
                    (buffer-hex-change-cache b) nil
                    (slot-value b 'cache-root) nil
                    (window-top ed) 0
                    (window-leftcol ed) 0
                    (editor-redraw-full ed) t)
              (reset-windows-on ed b)
              ;; Changing view is not a change to undo.
              (setf *undo-touched* t)
              (maybe-spill-buffer b)
              (setf (cursor-line ed) line (cursor-col ed) col)
              (clamp-cursor ed)
              (if (hex-buffer-p b)
                  (setf (buffer-hex-nibble b) 0)
                  (update-want-col ed)))))))))
