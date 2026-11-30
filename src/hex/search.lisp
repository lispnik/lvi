;;;; hex/search.lisp — the hex view: finding bytes
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defparameter +hex-search-chunk+ 65536)

(defun rope-search-forward (text pattern start)
  "Offset of the first PATTERN (a string) in rope TEXT at or after START, or NIL."
  (let* ((size (rope-chars text)) (n (length pattern)) (pos (max 0 start)))
    (when (plusp n)
      (loop while (<= (+ pos n) size) do
        (let* ((end (min size (+ pos +hex-search-chunk+ n -1)))
               (hit (search pattern (rope-substring text pos end))))
          (when hit (return (+ pos hit)))
          (when (>= end size) (return nil))
          (setf pos (- end (1- n))))))))

(defun hex-search-forward (b pattern start)
  "Offset of the first PATTERN (a byte-character string) at or after START, or NIL."
  (rope-search-forward (buffer-text b) pattern start))

(defun hex-search-backward (b pattern start)
  "Offset of the last PATTERN that begins at or before START, or NIL."
  (let* ((text (buffer-text b)) (size (rope-chars text)) (n (length pattern))
         (hi (min size (+ start n))))
    (when (plusp n)
      (loop while (>= hi n) do
        (let* ((lo (max 0 (- hi +hex-search-chunk+ n -1)))
               (hit (search pattern (rope-substring text lo hi) :from-end t)))
          (when hit (return (+ lo hit)))
          (when (zerop lo) (return nil))
          (setf hi (+ lo (1- n))))))))

(defun parse-hex-digits (text)
  "The byte-character string for hex digits in TEXT (spaces, commas and 0x ignored), or NIL."
  (let* ((clean (remove-if (lambda (ch) (find ch " ,;:_")) (cl-ppcre:regex-replace-all "0[xX]" text "")))
         (clean (remove #\Tab (remove #\Newline (remove #\Return clean)))))
    (when (and (plusp (length clean)) (evenp (length clean))
               (every (lambda (ch) (digit-char-p ch 16)) clean))
      (let ((s (make-string (floor (length clean) 2))))
        (dotimes (i (length s) s)
          (setf (schar s i) (byte-char (parse-integer clean :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16))))))))

(defun parse-text-pattern (text)
  "TEXT as bytes: UTF-8, with \\xNN for a byte and \\\\ for a backslash."
  (let ((out (make-string-output-stream)) (i 0) (n (length text)))
    (loop while (< i n) do
      (let ((ch (char text i)))
        (cond ((and (char= ch #\\) (< (+ i 3) n) (char-equal (char text (1+ i)) #\x)
                    (digit-char-p (char text (+ i 2)) 16) (digit-char-p (char text (+ i 3)) 16))
               (write-char (byte-char (parse-integer text :start (+ i 2) :end (+ i 4) :radix 16)) out)
               (incf i 4))
              ((and (char= ch #\\) (< (1+ i) n) (char= (char text (1+ i)) #\\))
               (write-char #\\ out)
               (incf i 2))
              (t (write-string (text-to-byte-chars (string ch)) out)
                 (incf i)))))
    (get-output-stream-string out)))

(defun hex-find (ed pattern forward &key (count 1))
  "Move to the next (or previous) PATTERN, wrapping as 'wrapscan' says."
  (let* ((b (editor-buffer ed)) (off (cursor-offset ed)) (found nil))
    (dotimes (i (or count 1))
      (setf found
            (if forward
                (or (hex-search-forward b pattern (1+ off))
                    (and (option :wrapscan) (hex-search-forward b pattern 0)))
                (or (and (plusp off) (hex-search-backward b pattern (1- off)))
                    (and (option :wrapscan) (hex-search-backward b pattern (buffer-length b))))))
      (unless found (vi-error "Bytes not found"))
      (setf off found))
    (set-jump-mark ed)
    (hex-goto ed found)))
