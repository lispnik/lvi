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

;;; Binary safety: any file reads and writes back byte for byte

(defun bytes (&rest values) (coerce values '(simple-array (unsigned-byte 8) (*))))

(defun round-trip (data)
  "Load DATA from a file into a buffer and write it straight back. Returns the bytes written and the buffer."
  (with-temp-dir (dir)
    (let ((path (merge-pathnames "data.bin" dir))
          (b (lvi::make-buffer)))
      (reset-options)
      (write-octets path data)
      (lvi::load-file-into-buffer b path)
      (lvi::write-buffer-lines b path 0 (lvi::last-line b) :whole t)
      (values (read-octets path) b))))

(test decode-and-encode-are-inverse
  ;; Valid UTF-8 decodes to the usual characters.
  (multiple-value-bind (s raw) (lvi::decode-octets (bytes #x68 #xC3 #xA9 #xE2 #x82 #xAC #xF0 #x9F #x98 #x80))
    (is (equal (list #x68 #xE9 #x20AC #x1F600) (map 'list #'char-code s)))
    (is (not raw)))
  ;; Each invalid byte becomes one raw-byte character.
  (dolist (case (list (bytes #xFF) (bytes #x80) (bytes #xC0 #x80)          ; stray and overlong
                      (bytes #xE0 #x80 #x80) (bytes #xF0 #x80 #x80 #x80)   ; overlong
                      (bytes #xED #xA0 #x80) (bytes #xED #xB2 #x80)        ; surrogates
                      (bytes #xF4 #x90 #x80 #x80) (bytes #xF5 #x80 #x80 #x80) ; above U+10FFFF
                      (bytes #xC3) (bytes #xE2 #x82) (bytes #xF0 #x9F #x98) ; cut short
                      (bytes #x61 #xE2 #x28 #xA1 #x62)))
    (multiple-value-bind (s raw) (lvi::decode-octets case)
      (is-true raw "~S should be reported as not UTF-8" case)
      (is (equalp case (lvi::encode-string s)) "~S did not survive" case)))
  (multiple-value-bind (s raw) (lvi::decode-octets (bytes #x61 #xFF #x62))
    (is-true raw)
    (is (= 3 (length s)))
    (is (lvi::raw-byte-char-p (char s 1)))
    (is (= #xDCFF (char-code (char s 1))))))

(test every-byte-value-round-trips
  (let ((all (coerce (loop for i below 256 collect i) '(simple-array (unsigned-byte 8) (*)))))
    (multiple-value-bind (written b) (round-trip all)
      (is (equalp all written))
      (is (lvi::buffer-binary b))
      (is (lvi::buffer-missing-eol b)))))

(test random-binary-round-trips
  (let ((state (sb-ext:seed-random-state 20261129)))
    (dotimes (trial 20)
      (let ((data (make-array (+ 1 (random 5000 state)) :element-type '(unsigned-byte 8))))
        (map-into data (lambda () (random 256 state)))
        (is (equalp data (round-trip data)) "trial ~D of ~D bytes changed" trial (length data))))))

(test binary-keeps-line-endings-and-final-byte
  ;; CRLF pairs in a binary file are not line endings to normalise...
  (let ((data (bytes #x61 #x0D #x0A #xFF #x0D #x0A)))
    (multiple-value-bind (written b) (round-trip data)
      (is (equalp data written))
      (is (eq :lf (lvi::buffer-line-ending b)))))
  ;; ...a NUL makes a file binary too, and no final newline is added to it.
  (let ((data (bytes #x61 #x00 #x62)))
    (multiple-value-bind (written b) (round-trip data)
      (is (equalp data written))
      (is (lvi::buffer-binary b))))
  ;; Text is still text: a missing final newline is added, as before.
  (multiple-value-bind (written b) (round-trip (octets "abc"))
    (is (equalp (octets (format nil "abc~%")) written))
    (is (not (lvi::buffer-binary b)))))

(test editing-a-binary-file-changes-only-what-was-edited
  (with-temp-dir (dir)
    (let* ((path (namestring (merge-pathnames "prog.bin" dir)))
           (data (bytes #x7F #x45 #x4C #x46 #x00 #xFF #xFE #x0A #x80 #x81 #x41 #x42 #x43 #x0A #xC3 #x28)))
      (write-octets path data)
      (let ((ed (make-test-editor "|")))
        (run-keys nil (format nil ":e ~A<CR>" path) :ed ed)
        (is (search "[binary]" (message ed)))
        ;; Change ABC to AXC on the second line.
        (run-keys nil "jfBrX:w<CR>" :ed ed)
        (is (search "written" (message ed)))
        (let ((expected (copy-seq data)))
          (setf (aref expected 11) (char-code #\X))
          (is (equalp expected (read-octets path))))))))

(test raw-bytes-on-screen-and-in-swap
  (with-temp-dir (dir)
    (let* ((path (namestring (merge-pathnames "raw.txt" dir)))
           (lvi::*swap-directory* (namestring (merge-pathnames "swap/" dir)))
           (data (bytes #x61 #xFF #x62 #x0A)))
      (write-octets path data)
      (let ((ed (make-test-editor "|" :rows 5 :cols 20)))
        (run-keys nil (format nil ":e ~A<CR>" path) :ed ed)
        ;; A raw byte shows as <ff> and is one character to the cursor.
        (let ((g (lvi::render ed)))
          (is (string= "a<ff>b" (string-right-trim " " (lvi::grid-row-string g 0)))))
        (run-keys nil "ll" :ed ed)
        (is (= 2 (lvi:cursor-col ed)))
        (is (= 5 (lvi::vcol-of (lvi:line-text (lvi:editor-buffer ed) 0) 2)))
        ;; The swap file keeps the byte, so recovery does too.
        (run-keys nil "x" :ed ed)
        (is (lvi::write-swap ed))
        (let ((info (lvi::read-swap (lvi::editor-swap-path ed))))
          (is (equalp (bytes #x61 #xFF) (lvi::encode-string (getf info :text)))))))))

(test the-editor-binary-round-trips
  ;; A real executable: the running Lisp itself.
  (let ((runtime sb-ext:*runtime-pathname*))
    (when (and runtime (probe-file runtime))
      (let ((data (read-octets runtime)))
        (multiple-value-bind (s raw) (lvi::decode-octets data)
          (is-true raw)
          (is (equalp data (lvi::encode-string s))))))))
