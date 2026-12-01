;;;; histfile.lisp — the history of command lines, kept between sessions
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The ex commands and searches typed are written to a file when lvi is left
;;;; and read when it starts, so that the Up key, q: and :history reach back
;;;; past this session. The file is plain text, oldest line first, each line
;;;; the character it was typed after (: / or ?) and then what was typed:
;;;;
;;;;     :set nu
;;;;     /TODO
;;;;     :%s/colour/color/g
;;;;
;;;; It can be edited like any file. Only the user can read it: a command
;;;; line may hold what others should not see.
;;;;
;;;; Several lvis may be running. Each adds only what was typed in it to what
;;;; the file holds when it leaves, so none loses another's lines.

(in-package #:lvi)

(defoption history :type (integer 0) :default 200 :abbrev "hi"
  :doc "How many command lines and searches of each kind are remembered.
They are kept from one session to the next in the history file, a text file
that can be edited (:help history-file says where it is). 0 keeps none and
leaves the file alone.")

(defparameter +history-kinds+ ":/?" "The kinds of line that are kept: ex commands and searches each way.")

(defun history-file-path ()
  "Where the history is kept: beside the swap directory."
  (concatenate 'string
               (namestring (uiop:pathname-parent-directory-pathname
                            (uiop:ensure-directory-pathname (uiop:parse-native-namestring (swap-directory)))))
               "history"))

(defun read-history-file (path)
  "The lines of the history file at PATH as (kind . line), oldest first. Lines that are not history are passed over."
  (let ((text (ignore-errors (decode-text (read-file-octets (uiop:parse-native-namestring path))))))
    (loop for line in (and text (split-lines text))
          when (and (> (length line) 1) (find (char line 0) +history-kinds+))
            collect (cons (char line 0) (subseq line 1)))))

(defun trim-history (entries limit)
  "ENTRIES, oldest first, with only the last of each repeated line and at most LIMIT of each kind."
  (let ((seen (make-hash-table :test 'equal))
        (counts (make-hash-table))
        (kept '()))
    ;; From the newest: the first sight of a line is the one to keep.
    (dolist (entry (reverse entries))
      (unless (gethash entry seen)
        (setf (gethash entry seen) t)
        (when (<= (incf (gethash (car entry) counts 0)) limit)
          (push entry kept))))
    kept))

(defun load-history (ed)
  "Read the history file into editor ED, which from now on saves to it."
  (let ((path (history-file-path))
        (limit (option :history)))
    (setf (editor-history-file ed) path)
    (when (plusp limit)
      (dolist (entry (trim-history (read-history-file path) limit))
        ;; The tables hold the newest line first.
        (push (cdr entry) (gethash (car entry) (editor-history ed)))))))

(defun save-history (ed)
  "Add the lines typed in this session to the history file. True if it was written."
  (let ((path (editor-history-file ed))
        (added (reverse (editor-history-added ed)))
        (limit (option :history)))
    (when (and path added (plusp limit))
      (let* ((entries (trim-history (append (read-history-file path)
                                            (remove-if (lambda (entry) (find #\Newline (cdr entry))) added))
                                    limit)))
        (write-history-file path entries)
        (setf (editor-history-added ed) '())
        t))))

;;; Editing the history where it is shown
;;;
;;; :w in the history window (history.lisp) makes the lines of its buffer the
;;; history of that kind: in this editor at once, and in the file, where the
;;; lines of that kind are replaced and those of the other kinds are left.

(defun write-history-file (path entries)
  (let ((native (uiop:parse-native-namestring path))
        (tmp (format nil "~A.~D.tmp" path (sb-posix:getpid))))
    (ensure-directories-exist native)
    (with-private-output (out tmp)
      (write-sequence (encode-string (format nil "~:{~C~A~%~}"
                                             (mapcar (lambda (entry) (list (car entry) (cdr entry))) entries)))
                      out))
    (sb-posix:rename tmp path)))

(defun save-history-window (ed)
  "Make the lines of the history window the history of its kind."
  (let* ((b (editor-buffer ed))
         (kind (editor-history-kind ed))
         (pending (buffer-property b :pending))
         (lines (loop for l from 0 to (last-line b) collect (line-text b l)))
         ;; The line that was being typed when the window was opened is not history.
         (lines (if (and pending (string/= pending "") (equal (car (last lines)) pending))
                    (butlast lines)
                    lines))
         (entries (trim-history (loop for line in lines
                                      unless (string= line "") collect (cons kind line))
                                (max 1 (option :history))))
         (path (editor-history-file ed)))
    (setf (gethash kind (editor-history ed)) (reverse (mapcar #'cdr entries))
          ;; What this session typed of this kind is in the window, or was deleted from it.
          (editor-history-added ed) (remove kind (editor-history-added ed) :key #'car))
    (when (and path (plusp (option :history)))
      (handler-case
          (write-history-file path (append (remove kind (read-history-file path) :key #'car) entries))
        (error (e) (ex-error "The history file ~A could not be written: ~A" path e))))
    (mark-buffer-saved b)
    (set-message ed "The history is now these ~D line~:P~:[~;, in ~A too~]"
                 (length entries) (and path (plusp (option :history))) path)))
