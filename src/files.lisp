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

;;; Encoding
;;;
;;; Files are UTF-8, but any file must survive being read and written back
;;; unchanged. A byte that is not part of a valid UTF-8 sequence becomes the
;;; character U+DC00 + byte (U+DC80..U+DCFF, lone low surrogates, which valid
;;; UTF-8 can never produce), and such a character is written back as that one
;;; byte. So decoding then encoding gives back exactly the bytes read.

(defconstant +raw-byte-base+ #xDC00)

(declaim (inline raw-byte-char-p))
(defun raw-byte-char-p (ch)
  "True if CH stands for a byte that was not valid UTF-8."
  (<= #xDC80 (char-code ch) #xDCFF))

(defun decode-octets (octets)
  "Decode OCTETS as UTF-8, keeping invalid bytes as raw-byte characters.
Second value is true if there were any."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (optimize speed))
  (let* ((n (length octets))
         (out (make-string n))
         (i 0) (j 0) (raw nil))
    (declare (type fixnum n i j))
    (flet ((cont-p (k)
             (and (< k n) (= (logand (aref octets k) #xC0) #x80)))
           (low6 (k) (logand (aref octets k) #x3F)))
      (declare (inline cont-p low6))
      (loop while (< i n) do
        (let ((b (aref octets i)))
          (cond
            ((< b #x80)
             (setf (schar out j) (code-char b))
             (incf i))
            ((and (<= #xC2 b #xDF) (cont-p (+ i 1)))
             (setf (schar out j) (code-char (logior (ash (logand b #x1F) 6) (low6 (+ i 1)))))
             (incf i 2))
            ;; No overlong forms (E0 80..9F) and no surrogates (ED A0..BF).
            ((and (<= #xE0 b #xEF) (cont-p (+ i 1)) (cont-p (+ i 2))
                  (let ((b1 (aref octets (+ i 1))))
                    (and (or (/= b #xE0) (>= b1 #xA0))
                         (or (/= b #xED) (< b1 #xA0)))))
             (setf (schar out j)
                   (code-char (logior (ash (logand b #x0F) 12) (ash (low6 (+ i 1)) 6) (low6 (+ i 2)))))
             (incf i 3))
            ;; No overlong forms (F0 80..8F) and nothing above U+10FFFF (F4 90..).
            ((and (<= #xF0 b #xF4) (cont-p (+ i 1)) (cont-p (+ i 2)) (cont-p (+ i 3))
                  (let ((b1 (aref octets (+ i 1))))
                    (and (or (/= b #xF0) (>= b1 #x90))
                         (or (/= b #xF4) (< b1 #x90)))))
             (setf (schar out j)
                   (code-char (logior (ash (logand b #x07) 18) (ash (low6 (+ i 1)) 12)
                                      (ash (low6 (+ i 2)) 6) (low6 (+ i 3)))))
             (incf i 4))
            (t
             (setf (schar out j) (code-char (+ +raw-byte-base+ b))
                   raw t)
             (incf i))))
        (incf j)))
    (values (if (= j n) out (subseq out 0 j)) raw)))

(defun encode-string (string)
  "Encode STRING as UTF-8, writing each raw-byte character as its byte."
  (declare (type string string))
  (let ((size 0))
    (declare (type fixnum size))
    (loop for ch across string
          do (let ((code (char-code ch)))
               (incf size (cond ((< code #x80) 1)
                                ((<= #xDC80 code #xDCFF) 1)
                                ((< code #x800) 2)
                                ((< code #x10000) 3)
                                (t 4)))))
    (let ((out (make-array size :element-type '(unsigned-byte 8)))
          (j 0))
      (declare (type fixnum j))
      (flet ((put (byte) (setf (aref out j) byte) (incf j)))
        (loop for ch across string
              do (let ((code (char-code ch)))
                   (cond ((< code #x80) (put code))
                         ((<= #xDC80 code #xDCFF) (put (- code +raw-byte-base+)))
                         ((< code #x800)
                          (put (logior #xC0 (ash code -6)))
                          (put (logior #x80 (logand code #x3F))))
                         ((< code #x10000)
                          (put (logior #xE0 (ash code -12)))
                          (put (logior #x80 (logand (ash code -6) #x3F)))
                          (put (logior #x80 (logand code #x3F))))
                         (t
                          (put (logior #xF0 (ash code -18)))
                          (put (logior #x80 (logand (ash code -12) #x3F)))
                          (put (logior #x80 (logand (ash code -6) #x3F)))
                          (put (logior #x80 (logand code #x3F))))))))
      out)))

(defun decode-text (octets)
  "UTF-8 decode. Second value is true if OCTETS held bytes that are not valid UTF-8."
  (decode-octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun binary-text-p (string raw)
  "True if STRING, decoded with RAW bytes or not, is not a text file: it has raw bytes or NULs."
  (or raw (and (find (code-char 0) string) t)))

(defun crlf-file-p (string)
  "True if every newline in STRING is preceded by a carriage return."
  (let ((nl (count #\Newline string)))
    (and (plusp nl)
         (= nl (loop for i from 1 below (length string)
                     count (and (char= (char string i) #\Newline)
                                (char= (char string (1- i)) #\Return)))))))

(defun file-text-to-buffer-text (string &optional binary)
  "Returns buffer text, line ending, and whether the final newline was missing.
A BINARY file keeps its carriage returns."
  (let* ((crlf (and (not binary) (crlf-file-p string)))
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

(defun open-private-output (path)
  "An octet output stream to a new file at PATH (a native namestring) that only
the user can read. Anything already there is removed first, and the file is
created exclusively, so a link planted at PATH is never written through."
  (ignore-errors (sb-posix:unlink path))
  (let ((fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) #o600)))
    (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8) :buffering :full)))

(defmacro with-private-output ((var path) &body body)
  `(let ((,var (open-private-output ,path)))
     (unwind-protect (progn ,@body)
       (close ,var))))

(defun file-size (path)
  (ignore-errors (sb-posix:stat-size (sb-posix:stat (namestring path)))))

(defun file-mtime (path)
  (ignore-errors (sb-posix:stat-mtime (sb-posix:stat (namestring path)))))

(defparameter *lazy-file-bytes* (* 8 1024 1024)
  "Files of at least this many bytes are read lazily (see filerope.lisp).")

(defun load-file-into-buffer (b path &key bytes)
  "Load PATH into B. Returns (values lines chars converted-p) or NIL for a new
file. With BYTES the buffer becomes a hex view: one character for each byte."
  (setf (buffer-pathname b) (pathname path)
        (buffer-hex b) nil)
  (when (and (probe-file path) (>= (or (file-size path) 0) (max 1 *lazy-file-bytes*)))
    ;; A large file: read it lazily if a private copy can be made.
    (multiple-value-bind (lines chars converted)
        (handler-case (load-file-lazily b path :bytes bytes)
          ;; ^C stops the load; it must not start again the slow way.
          (interrupted (e) (error e))
          (error () nil))
      (when lines
        (return-from load-file-into-buffer (values lines chars converted)))))
  (when bytes
    (let ((octets (if (probe-file path)
                      (read-file-octets path)
                      (make-array 0 :element-type '(unsigned-byte 8)))))
      (set-buffer-rope b (string-to-rope (bytes-to-chars octets)))
      (set-byte-mode-flags b)
      (setf (buffer-mtime b) (and (probe-file path) (file-mtime path)))
      (return-from load-file-into-buffer (values (line-count b) (length octets) t))))
  (if (probe-file path)
      (multiple-value-bind (raw converted) (decode-text (read-file-octets path))
        (multiple-value-bind (text ending missing)
            (file-text-to-buffer-text raw (binary-text-p raw converted))
          (set-buffer-string b text)
          (setf (buffer-binary b) (binary-text-p raw converted)
                (buffer-line-ending b) ending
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
          ;; A binary file never gains a final newline it did not have.
          ((and whole (buffer-missing-eol b) (or (buffer-binary b) (not (option :fixeol)))) body)
          (t (concatenate 'string body sep)))))

(defun write-octets-atomically (path octets)
  "Write OCTETS to PATH via a temporary file and rename, unless PATH is a link."
  (call-writing-atomically path (lambda (out) (write-sequence octets out)))
  (length octets))

(defun call-writing-atomically (path writer)
  "Call WRITER with an octet stream whose contents become PATH: via a
temporary file and rename, unless PATH is a link."
  (let* ((path (merge-pathnames path))
         (name (namestring path))
         (stat (ignore-errors (sb-posix:lstat name)))
         (in-place (and stat (or (= (logand (sb-posix:stat-mode stat) #o170000) #o120000)
                                 (> (sb-posix:stat-nlink stat) 1))))
         ;; Half a file is worse than a wait: writing is not stopped by ^C.
         (*interrupt-fn* nil))
    (flet ((write-to (target)
             (with-open-file (out target :direction :output :element-type '(unsigned-byte 8)
                                         :if-exists :supersede :if-does-not-exist :create)
               (funcall writer out)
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
              (sb-posix:rename tmp name)))))))

(defun write-buffer-streamed (b path)
  "Write all of B to PATH leaf by leaf, without building its text. Returns the bytes written."
  (let ((bytes 0)
        (crlf (eq (buffer-line-ending b) :crlf)))
    (call-writing-atomically
     path
     (lambda (out)
       (setf bytes (write-rope-octets (buffer-text b) out crlf))
       ;; The final newline, as LINES-FILE-TEXT decides it.
       (unless (or (zerop (buffer-length b))
                   (and (buffer-missing-eol b) (or (buffer-binary b) (not (option :fixeol)))))
         (let ((sep (if crlf #(13 10) #(10))))
           (write-sequence sep out)
           (incf bytes (length sep))))))
    bytes))

(defun write-buffer-lines (b path l1 l2 &key append whole)
  "Write lines L1..L2 of B to PATH. Returns (values lines bytes)."
  (when (and whole (not append) (buffer-sources b))
    (let ((bytes (write-buffer-streamed b path)))
      (return-from write-buffer-lines (values (if (zerop bytes) 0 (1+ (- l2 l1))) bytes))))
  (let* ((text (lines-file-text b l1 l2 :whole whole))
         (octets (encode-string text)))
    (if append
        (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :append :if-does-not-exist :create)
          (write-sequence octets out))
        (write-octets-atomically path octets))
    (values (if (zerop (length text)) 0 (1+ (- l2 l1))) (length octets))))
