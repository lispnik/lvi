;;;; files.lisp — reading and writing files
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      v)))

(defun decode-text (octets)
  "UTF-8 decode, replacing invalid sequences. Second value is true if any were replaced."
  (let ((s (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\Replacement_Character))))
    (values s (and (find #\Replacement_Character s)
                   (not (search (sb-ext:string-to-octets (string #\Replacement_Character)
                                                         :external-format :utf-8)
                                octets))))))

(defun crlf-file-p (string)
  "True if every newline in STRING is preceded by a carriage return."
  (let ((nl (count #\Newline string)))
    (and (plusp nl)
         (= nl (loop for i from 1 below (length string)
                     count (and (char= (char string i) #\Newline)
                                (char= (char string (1- i)) #\Return)))))))

(defun file-text-to-buffer-text (string)
  "Returns buffer text, line ending, and whether the final newline was missing."
  (let* ((crlf (crlf-file-p string))
         (s (if crlf
                ;; Strip only the CRs that precede newlines.
                (with-output-to-string (out)
                  (loop for i from 0 below (length string)
                        for ch = (char string i)
                        unless (and (char= ch #\Return)
                                    (< (1+ i) (length string))
                                    (char= (char string (1+ i)) #\Newline))
                          do (write-char ch out)))
                string)))
    (cond ((zerop (length s)) (values "" (if crlf :crlf :lf) nil))
          ((char= (char s (1- (length s))) #\Newline)
           (values (subseq s 0 (1- (length s))) (if crlf :crlf :lf) nil))
          (t (values s (if crlf :crlf :lf) t)))))

(defun file-mtime (path)
  (ignore-errors (sb-posix:stat-mtime (sb-posix:stat (namestring path)))))

(defun load-file-into-buffer (b path)
  "Load PATH into B. Returns (values lines chars converted-p) or NIL for a new file."
  (setf (buffer-pathname b) (pathname path))
  (if (probe-file path)
      (multiple-value-bind (raw converted) (decode-text (read-file-octets path))
        (multiple-value-bind (text ending missing) (file-text-to-buffer-text raw)
          (set-buffer-string b text)
          (setf (buffer-line-ending b) ending
                (buffer-missing-eol b) missing
                (buffer-mtime b) (file-mtime path))
          (values (if (zerop (length raw)) 0 (line-count b)) (length raw) converted)))
      (progn (set-buffer-string b "")
             (setf (buffer-mtime b) nil (buffer-missing-eol b) nil)
             nil)))

(defun lines-file-text (b l1 l2 &key whole)
  "Text to write for lines L1..L2, with the buffer's line ending and final newline."
  (let* ((sep (if (eq (buffer-line-ending b) :crlf) (format nil "~C~C" #\Return #\Newline) (string #\Newline)))
         (body (lines-text b l1 l2))
         (body (if (eq (buffer-line-ending b) :crlf)
                   (join-lines (split-lines body) sep)
                   body))
         (empty (and whole (= (line-count b) 1) (zerop (buffer-length b)))))
    (cond (empty "")
          ((and whole (buffer-missing-eol b) (not (option :fixeol))) body)
          (t (concatenate 'string body sep)))))

(defun write-octets-atomically (path octets)
  "Write OCTETS to PATH via a temporary file and rename, unless PATH is a link."
  (let* ((path (merge-pathnames path))
         (name (namestring path))
         (stat (ignore-errors (sb-posix:lstat name)))
         (in-place (and stat (or (= (logand (sb-posix:stat-mode stat) #o170000) #o120000)
                                 (> (sb-posix:stat-nlink stat) 1)))))
    (flet ((write-to (target)
             (with-open-file (out target :direction :output :element-type '(unsigned-byte 8)
                                         :if-exists :supersede :if-does-not-exist :create)
               (write-sequence octets out)
               (finish-output out)
               (ignore-errors (sb-posix:fsync (sb-sys:fd-stream-fd out))))))
      (if (or in-place (not stat))
          (write-to name)
          (let ((tmp (format nil "~A/.~A.lvi-tmp"
                             (string-right-trim "/" (directory-namestring path))
                             (file-namestring path))))
            (when (string= (directory-namestring path) "")
              (setf tmp (format nil ".~A.lvi-tmp" (file-namestring path))))
            (handler-bind ((error (lambda (e) (declare (ignore e)) (ignore-errors (delete-file tmp)))))
              (write-to tmp)
              (ignore-errors (sb-posix:chmod tmp (logand (sb-posix:stat-mode stat) #o7777)))
              (sb-posix:rename tmp name)))))
    (length octets)))

(defun write-buffer-lines (b path l1 l2 &key append whole)
  "Write lines L1..L2 of B to PATH. Returns (values lines bytes)."
  (let* ((text (lines-file-text b l1 l2 :whole whole))
         (octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (if append
        (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :append :if-does-not-exist :create)
          (write-sequence octets out))
        (write-octets-atomically path octets))
    (values (if (zerop (length text)) 0 (1+ (- l2 l1))) (length octets))))
