;;;; t/file-tests.lisp — reading and writing files
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :files :in :lvi)
(in-suite :files)

(defmacro with-temp-dir ((var) &body body)
  `(let ((,var (uiop:ensure-directory-pathname
                (format nil "/tmp/lvi-test-~D" (random 100000000 (make-random-state t))))))
     (ensure-directories-exist ,var)
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,var :validate t :if-does-not-exist :ignore))))

(defun write-octets (path octets)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out)))

(defun read-octets (path)
  (lvi::read-file-octets path))

(defun octets (string) (sb-ext:string-to-octets string :external-format :utf-8))

(test crlf-round-trip
  (with-temp-dir (dir)
    (let ((path (merge-pathnames "crlf.txt" dir))
          (crlf (format nil "a~C~%b~C~%" #\Return #\Return)))
      (write-octets path (octets crlf))
      (let ((b (lvi::make-buffer)))
        (lvi::load-file-into-buffer b path)
        (is (eq :crlf (lvi::buffer-line-ending b)))
        (is (string= (format nil "a~%b") (lvi:buffer-string b)))
        (lvi::write-buffer-lines b path 0 1 :whole t)
        (is (equalp (octets crlf) (read-octets path)))))))

(test missing-final-newline
  (with-temp-dir (dir)
    (let ((path (merge-pathnames "noeol.txt" dir)))
      (write-octets path (octets "abc"))
      (let ((b (lvi::make-buffer)))
        (lvi::load-file-into-buffer b path)
        (is (lvi::buffer-missing-eol b))
        (reset-options)
        (lvi::write-buffer-lines b path 0 0 :whole t)
        (is (string= (format nil "abc~%") (uiop:read-file-string path)))
        (setf (lvi:option :fixeol) nil)
        (lvi::write-buffer-lines b path 0 0 :whole t)
        (is (string= "abc" (uiop:read-file-string path)))
        (reset-options)))))

(test empty-file
  (with-temp-dir (dir)
    (let ((path (merge-pathnames "empty.txt" dir)))
      (write-octets path (octets ""))
      (let ((b (lvi::make-buffer)))
        (is (equal '(0 0) (subseq (multiple-value-list (lvi::load-file-into-buffer b path)) 0 2)))
        (lvi::write-buffer-lines b path 0 0 :whole t)
        (is (zerop (length (read-octets path))))))))

(test utf8-and-invalid-bytes
  (with-temp-dir (dir)
    (let ((path (merge-pathnames "u.txt" dir)))
      (write-octets path (concatenate '(vector (unsigned-byte 8)) (octets (format nil "h~Cllo " (code-char #xe9))) #(#xff) (octets (string #\Newline))))
      (let ((b (lvi::make-buffer)))
        (multiple-value-bind (lines chars converted) (lvi::load-file-into-buffer b path)
          (declare (ignore lines chars))
          (is-true converted))
        (is (char= (code-char #xe9) (char (lvi:line-text b 0) 1)))))))

(test atomic-write-preserves-mode
  (with-temp-dir (dir)
    (let ((path (namestring (merge-pathnames "m.sh" dir))))
      (write-octets path (octets (format nil "x~%")))
      (sb-posix:chmod path #o755)
      (let ((b (lvi::make-buffer "y")))
        (lvi::write-buffer-lines b path 0 0 :whole t))
      (is (= #o755 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path)))))
      (is (string= (format nil "y~%") (uiop:read-file-string path))))))

(test write-through-symlink-keeps-link
  (with-temp-dir (dir)
    (let ((target (namestring (merge-pathnames "t.txt" dir)))
          (link (namestring (merge-pathnames "l.txt" dir))))
      (write-octets target (octets (format nil "old~%")))
      (sb-posix:symlink target link)
      (lvi::write-buffer-lines (lvi::make-buffer "new") link 0 0 :whole t)
      (is (= #o120000 (logand #o170000 (sb-posix:stat-mode (sb-posix:lstat link)))))
      (is (string= (format nil "new~%") (uiop:read-file-string target))))))
