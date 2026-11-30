;;;; hex/data.lisp — bytes as typed values, and checksums
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; In a hex buffer every character is one byte: bytes below 128 are the ASCII
;;;; characters and the rest are the raw-byte characters U+DC80..U+DCFF (see
;;;; files.lisp), so the buffer is written back exactly by ENCODE-STRING.

(in-package #:lvi)

;;; Bytes and byte characters

(declaim (inline byte-char char-byte))
(defun byte-char (byte)
  (code-char (if (< byte #x80) byte (+ +raw-byte-base+ byte))))

(defun char-byte (ch)
  (let ((code (char-code ch)))
    (if (< code #x80) code (logand code #xFF))))

(defun bytes-to-chars (octets &optional (start 0) (end (length octets)))
  "The byte-character string for OCTETS."
  (let ((s (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          do (setf (schar s j) (byte-char (aref octets i))))
    s))

(defun chars-to-bytes (string)
  "The octets of a byte-character string."
  (let ((v (make-array (length string) :element-type '(unsigned-byte 8))))
    (dotimes (i (length string) v)
      (setf (aref v i) (char-byte (char string i))))))

(defun text-to-byte-chars (string)
  "STRING, ordinary text or byte characters, as byte characters: text is encoded as UTF-8."
  (bytes-to-chars (encode-string string)))

;;; Integers

(defun bytes-integer (octets start n big-endian &optional signed)
  "The N-byte integer at START of OCTETS."
  (let ((v 0))
    (dotimes (i n)
      (let ((b (aref octets (+ start (if big-endian i (- n 1 i))))))
        (setf v (logior (ash v 8) b))))
    (if (and signed (logbitp (1- (* 8 n)) v))
        (- v (ash 1 (* 8 n)))
        v)))

(defun integer-bytes (value n big-endian)
  "VALUE as N bytes; it must fit as a signed or an unsigned number."
  (unless (<= (- (ash 1 (1- (* 8 n)))) value (1- (ash 1 (* 8 n))))
    (vi-error "~D does not fit in ~D bit~:P" value (* 8 n)))
  (let ((v (ldb (byte (* 8 n) 0) value))
        (out (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n out)
      (setf (aref out (if big-endian (- n 1 i) i)) (ldb (byte 8 (* 8 i)) v)))))

;;; Floats
;;;
;;; A float is carried as its bit pattern and only made into a Lisp float to be
;;; printed, so NaNs and infinities never reach arithmetic.

(defun float-bits-string (bits exponent-bits fraction-bits)
  "Text for the IEEE 754 value with these BITS."
  (let* ((sign (logbitp (+ exponent-bits fraction-bits) bits))
         (exponent (ldb (byte exponent-bits fraction-bits) bits))
         (fraction (ldb (byte fraction-bits 0) bits)))
    (cond ((and (= exponent (1- (ash 1 exponent-bits))) (zerop fraction))
           (if sign "-inf" "inf"))
          ((= exponent (1- (ash 1 exponent-bits))) "nan")
          (t
           (let* ((bias (1- (ash 1 (1- exponent-bits))))
                  (value (if (zerop exponent)
                             (* fraction (expt 2 (- 1 bias fraction-bits)))
                             (* (+ fraction (ash 1 fraction-bits))
                                (expt 2 (- exponent bias fraction-bits))))))
             (if (zerop value)
                 (if sign "-0.0" "0.0")
                 ;; The shortest text that reads back as the same value.
                 (let ((text (if (= fraction-bits 52)
                                 (let ((*read-default-float-format* 'double-float))
                                   (prin1-to-string (coerce value 'double-float)))
                                 (let ((*read-default-float-format* 'single-float))
                                   (prin1-to-string (coerce value 'single-float))))))
                   (concatenate 'string (if sign "-" "") text))))))))

(defun float-bits-value (bits exponent-bits fraction-bits)
  "The IEEE 754 value with these BITS as a Lisp float (a double for 64 bits, a
single otherwise), or :NAN, :INF or :-INF."
  (let* ((sign (logbitp (+ exponent-bits fraction-bits) bits))
         (exponent (ldb (byte exponent-bits fraction-bits) bits))
         (fraction (ldb (byte fraction-bits 0) bits))
         (prototype (if (= fraction-bits 52) 1d0 1f0)))
    (cond ((and (= exponent (1- (ash 1 exponent-bits))) (zerop fraction)) (if sign :-inf :inf))
          ((= exponent (1- (ash 1 exponent-bits))) :nan)
          (t
           (let* ((bias (1- (ash 1 (1- exponent-bits))))
                  (value (if (zerop exponent)
                             (* fraction (expt 2 (- 1 bias fraction-bits)))
                             (* (+ fraction (ash 1 fraction-bits))
                                (expt 2 (- exponent bias fraction-bits)))))
                  (float (float value prototype)))
             (if sign (- float) float))))))

(defun parse-real (text)
  "The number TEXT names, as a rational, or :INF, :-INF, :NAN or :-ZERO."
  (let ((s (string-downcase (trim-blanks text))))
    (cond ((member s '("inf" "+inf" "infinity") :test #'string=) :inf)
          ((member s '("-inf" "-infinity") :test #'string=) :-inf)
          ((string= s "nan") :nan)
          ((and (plusp (length s)) (every (lambda (ch) (or (digit-char-p ch) (find ch "+-.e"))) s))
           (handler-case
               (let ((*read-default-float-format* 'double-float) (*read-eval* nil))
                 (let ((v (read-from-string s)))
                   (cond ((not (realp v)) (vi-error "Not a number: ~A" text))
                         ;; A rational has no minus zero.
                         ((and (zerop v) (char= (char s 0) #\-)) :-zero)
                         (t (rational v)))))
             (vi-error (e) (error e))
             (error () (vi-error "Not a number: ~A" text))))
          (t (vi-error "Not a number: ~A" text)))))

(defun real-float-bits (value exponent-bits fraction-bits)
  "The IEEE 754 bits nearest to VALUE (a rational or :INF :-INF :NAN)."
  (let* ((top (+ exponent-bits fraction-bits))
         (max-exponent (1- (ash 1 exponent-bits)))
         (bias (1- (ash 1 (1- exponent-bits))))
         (inf (ash max-exponent fraction-bits)))
    (case value
      (:inf inf)
      (:-inf (logior (ash 1 top) inf))
      (:-zero (ash 1 top))
      (:nan (logior inf (ash 1 (1- fraction-bits))))
      (t
       (let ((sign (if (minusp value) (ash 1 top) 0))
             (a (abs value)))
         (if (zerop a)
             sign
             (let ((e (- (integer-length (numerator a)) (integer-length (denominator a)))))
               ;; Make 2^e <= a < 2^(e+1).
               (loop while (< a (expt 2 e)) do (decf e))
               (loop while (>= a (expt 2 (1+ e))) do (incf e))
               (if (< e (- 1 bias))
                   ;; Subnormal: a count of the smallest step. Rounding up to the
                   ;; first normal number gives the right bits by itself.
                   (logior sign (round (* a (expt 2 (+ bias fraction-bits -1)))))
                   (let ((m (round (* a (expt 2 (- fraction-bits e))))))
                     (when (= m (ash 1 (1+ fraction-bits)))
                       (setf m (ash 1 fraction-bits))
                       (incf e))
                     (if (> e bias)
                         (logior sign inf)
                         (logior sign (ash (+ e bias) fraction-bits)
                                 (- m (ash 1 fraction-bits)))))))))))))

;;; Types

(defstruct (vtype (:constructor make-vtype (name size kind &optional exponent-bits fraction-bits)))
  name size kind exponent-bits fraction-bits)

(defparameter *value-types*
  (list (make-vtype "u8" 1 :unsigned) (make-vtype "i8" 1 :signed)
        (make-vtype "u16" 2 :unsigned) (make-vtype "i16" 2 :signed)
        (make-vtype "u32" 4 :unsigned) (make-vtype "i32" 4 :signed)
        (make-vtype "u64" 8 :unsigned) (make-vtype "i64" 8 :signed)
        (make-vtype "f16" 2 :float 5 10)
        (make-vtype "f32" 4 :float 8 23)
        (make-vtype "f64" 8 :float 11 52)))

(defun parse-value-type (name default-big-endian)
  "The type named NAME (u32, i16be, f64le ...) and its byte order, or NIL."
  (let* ((s (string-downcase name))
         (n (length s))
         (suffix (and (> n 2) (subseq s (- n 2))))
         (big (cond ((equal suffix "be") t) ((equal suffix "le") nil) (t default-big-endian)))
         (base (if (member suffix '("be" "le") :test #'equal) (subseq s 0 (- n 2)) s))
         (type (find base *value-types* :key #'vtype-name :test #'string=)))
    (and type (values type big))))

(defun decode-value (type octets start big-endian)
  "The value of TYPE at START of OCTETS as text, or NIL if there are too few bytes."
  (when (<= (+ start (vtype-size type)) (length octets))
    (ecase (vtype-kind type)
      (:unsigned (princ-to-string (bytes-integer octets start (vtype-size type) big-endian)))
      (:signed (princ-to-string (bytes-integer octets start (vtype-size type) big-endian t)))
      (:float (float-bits-string (bytes-integer octets start (vtype-size type) big-endian)
                                 (vtype-exponent-bits type) (vtype-fraction-bits type))))))

(defun parse-integer-text (text)
  "An integer written in decimal, or with 0x, 0o or 0b."
  (let* ((s (remove #\_ (trim-blanks text)))
         (neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (body (string-left-trim "+-" s))
         (radix (cond ((string-prefix-p "0x" (string-downcase body)) 16)
                      ((string-prefix-p "0o" (string-downcase body)) 8)
                      ((string-prefix-p "0b" (string-downcase body)) 2)
                      (t 10)))
         (digits (if (= radix 10) body (subseq body 2)))
         (v (and (plusp (length digits))
                 (every (lambda (ch) (digit-char-p ch radix)) digits)
                 (parse-integer digits :radix radix))))
    (unless v (vi-error "Not an integer: ~A" text))
    (if neg (- v) v)))

(defun encode-value (type text big-endian)
  "The bytes of TEXT read as a value of TYPE."
  (ecase (vtype-kind type)
    ((:unsigned :signed)
     (let ((v (parse-integer-text text)))
       (when (and (eq (vtype-kind type) :unsigned) (minusp v))
         (vi-error "~A cannot be negative" (vtype-name type)))
       (integer-bytes v (vtype-size type) big-endian)))
    (:float
     (integer-bytes (real-float-bits (parse-real text) (vtype-exponent-bits type)
                                     (vtype-fraction-bits type))
                    (vtype-size type) big-endian))))

;;; Other readings of the bytes at the cursor

(defun unix-time-string (seconds)
  "SECONDS since 1970 as a UTC date, or NIL if it is not a plausible one."
  (when (<= 0 seconds 253402300799)     ; through the year 9999
    (multiple-value-bind (s mi h d mo y) (decode-universal-time (+ seconds 2208988800) 0)
      (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0DZ" y mo d h mi s))))

(defun decode-leb128 (octets start &optional signed)
  "The LEB128 integer at START, or NIL if it does not end within ten bytes."
  (let ((value 0) (shift 0))
    (loop for i from start below (min (length octets) (+ start 10))
          do (let ((b (aref octets i)))
               (setf value (logior value (ash (logand b #x7F) shift)))
               (incf shift 7)
               (when (zerop (logand b #x80))
                 (return (if (and signed (logbitp 6 b))
                             (- value (ash 1 shift))
                             value)))))))

(defun utf8-at (octets start)
  "Text describing the UTF-8 character at START, or NIL if the bytes are not one."
  (when (< start (length octets))
    (let ((s (decode-octets (subseq octets start (min (length octets) (+ start 4))))))
      (when (and (plusp (length s)) (not (<= #xD800 (char-code (char s 0)) #xDFFF)))
        (let ((code (char-code (char s 0))))
          (if (or (< code 32) (= code 127))
              (format nil "U+~4,'0X" code)
              (format nil "U+~4,'0X ~C" code (char s 0))))))))

(defun filetime-string (ticks)
  "A Windows FILETIME (100 ns steps since 1601) as a UTC date, or NIL."
  (let ((seconds (- (floor ticks 10000000) 11644473600)))
    (and (plusp ticks) (unix-time-string seconds))))

(defun dos-datetime-string (time date)
  "The 16-bit DOS TIME and DATE (as in FAT and zip) as text, or NIL if they are not a date."
  (let ((second (* 2 (ldb (byte 5 0) time))) (minute (ldb (byte 6 5) time)) (hour (ldb (byte 5 11) time))
        (day (ldb (byte 5 0) date)) (month (ldb (byte 4 5) date)) (year (+ 1980 (ldb (byte 7 9) date))))
    (when (and (< second 60) (< minute 60) (< hour 24) (<= 1 day 31) (<= 1 month 12))
      (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" year month day hour minute second))))

(defun ipv4-string (octets start)
  (when (<= (+ start 4) (length octets))
    (format nil "~D.~D.~D.~D" (aref octets start) (aref octets (+ start 1))
            (aref octets (+ start 2)) (aref octets (+ start 3)))))

(defun ipv6-string (octets start)
  "The sixteen bytes at START as an IPv6 address, its longest run of zero groups written ::."
  (when (<= (+ start 16) (length octets))
    (let* ((groups (loop for i below 8 collect (bytes-integer octets (+ start (* 2 i)) 2 t)))
           (best-start nil) (best-length 1))
      (loop with i = 0
            while (< i 8)
            do (if (zerop (nth i groups))
                   (let ((j i))
                     (loop while (and (< j 8) (zerop (nth j groups))) do (incf j))
                     (when (> (- j i) best-length) (setf best-start i best-length (- j i)))
                     (setf i j))
                   (incf i)))
      (if best-start
          (format nil "~(~{~X~^:~}::~{~X~^:~}~)" (subseq groups 0 best-start)
                  (subseq groups (+ best-start best-length)))
          (format nil "~(~{~X~^:~}~)" groups)))))

(defun guid-string (octets start big-endian)
  "The sixteen bytes at START as a GUID: its first three fields in the byte
order given (little-endian is how Windows stores one, big-endian is RFC 4122)."
  (when (<= (+ start 16) (length octets))
    (format nil "~(~8,'0x-~4,'0x-~4,'0x-~2,'0x~2,'0x-~{~2,'0x~}~)"
            (bytes-integer octets start 4 big-endian)
            (bytes-integer octets (+ start 4) 2 big-endian)
            (bytes-integer octets (+ start 6) 2 big-endian)
            (aref octets (+ start 8)) (aref octets (+ start 9))
            (loop for i from 10 below 16 collect (aref octets (+ start i))))))

(defun bits-string (octets start count)
  "The bits of up to COUNT bytes at START, a byte at a time."
  (format nil "~{~8,'0B~^ ~}"
          (coerce (subseq octets start (min (length octets) (+ start count))) 'list)))

;;; Checksums. Each is an object fed octets in pieces and then asked for its digest.

(defvar *crc32-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256 table)
      (let ((c i))
        (dotimes (k 8)
          (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table i) c)))))

(defun crc32-update (crc octets)
  "CRC is the running value, starting from #xFFFFFFFF."
  (declare (type (unsigned-byte 32) crc) (type (simple-array (unsigned-byte 8) (*)) octets)
           (optimize speed))
  (let ((table *crc32-table*))
    (declare (type (simple-array (unsigned-byte 32) (*)) table))
    (loop for b across octets
          do (setf crc (logxor (aref table (logand (logxor crc b) #xFF)) (ash crc -8))))
    crc))

(defmacro u32+ (&rest args) `(ldb (byte 32 0) (+ ,@args)))
(declaim (inline rotl32 rotr32))
(defun rotl32 (x n)
  (declare (type (unsigned-byte 32) x) (type (integer 0 31) n))
  (ldb (byte 32 0) (logior (ash x n) (ash x (- n 32)))))
(defun rotr32 (x n)
  (declare (type (unsigned-byte 32) x) (type (integer 0 31) n))
  (ldb (byte 32 0) (logior (ash x (- n)) (ash x (- 32 n)))))

(defstruct (digest (:constructor %make-digest))
  kind
  (state nil)
  (buffer (make-array 64 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (64)))
  (fill 0 :type fixnum)
  (length 0 :type integer))

(defparameter *md5-shifts*
  (coerce '(7 12 17 22 7 12 17 22 7 12 17 22 7 12 17 22
            5 9 14 20 5 9 14 20 5 9 14 20 5 9 14 20
            4 11 16 23 4 11 16 23 4 11 16 23 4 11 16 23
            6 10 15 21 6 10 15 21 6 10 15 21 6 10 15 21)
          '(simple-array (unsigned-byte 8) (*))))

(defparameter *md5-constants*
  (let ((k (make-array 64 :element-type '(unsigned-byte 32))))
    (dotimes (i 64 k)
      (setf (aref k i) (ldb (byte 32 0) (floor (* (abs (sin (float (1+ i) 1d0))) (expt 2 32))))))))

(defparameter *sha256-constants*
  (coerce
   '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
     #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
     #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
     #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
     #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
     #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
     #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
     #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
   '(simple-array (unsigned-byte 32) (*))))

(defun make-digest (kind)
  (%make-digest
   :kind kind
   :state (ecase kind
            (:md5 (coerce '(#x67452301 #xefcdab89 #x98badcfe #x10325476)
                          '(simple-array (unsigned-byte 32) (*))))
            (:sha256 (coerce '(#x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                               #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19)
                             '(simple-array (unsigned-byte 32) (*)))))))

(defun md5-block (state block)
  (declare (type (simple-array (unsigned-byte 32) (*)) state)
           (type (simple-array (unsigned-byte 8) (64)) block)
           (optimize speed))
  (let ((m (make-array 16 :element-type '(unsigned-byte 32)))
        (shifts *md5-shifts*) (constants *md5-constants*)
        (a (aref state 0)) (b (aref state 1)) (c (aref state 2)) (d (aref state 3)))
    (declare (type (unsigned-byte 32) a b c d)
             (type (simple-array (unsigned-byte 8) (*)) shifts)
             (type (simple-array (unsigned-byte 32) (*)) constants)
             (dynamic-extent m))
    (dotimes (i 16)
      (setf (aref m i) (logior (aref block (* 4 i))
                               (ash (aref block (+ 1 (* 4 i))) 8)
                               (ash (aref block (+ 2 (* 4 i))) 16)
                               (ash (aref block (+ 3 (* 4 i))) 24))))
    (dotimes (i 64)
      (let ((f 0) (g 0))
        (declare (type (unsigned-byte 32) f) (type (integer 0 15) g))
        (cond ((< i 16) (setf f (logior (logand b c) (logand (ldb (byte 32 0) (lognot b)) d))
                              g i))
              ((< i 32) (setf f (logior (logand d b) (logand (ldb (byte 32 0) (lognot d)) c))
                              g (mod (+ 1 (* 5 i)) 16)))
              ((< i 48) (setf f (logxor b c d)
                              g (mod (+ 5 (* 3 i)) 16)))
              (t (setf f (logxor c (logior b (ldb (byte 32 0) (lognot d))))
                       g (mod (* 7 i) 16))))
        (let ((sum (u32+ a f (aref constants i) (aref m g))))
          (setf a d
                d c
                c b
                b (u32+ b (rotl32 sum (aref shifts i)))))))
    (setf (aref state 0) (u32+ (aref state 0) a)
          (aref state 1) (u32+ (aref state 1) b)
          (aref state 2) (u32+ (aref state 2) c)
          (aref state 3) (u32+ (aref state 3) d))))

(defun sha256-block (state block)
  (declare (type (simple-array (unsigned-byte 32) (*)) state)
           (type (simple-array (unsigned-byte 8) (64)) block)
           (optimize speed))
  (let ((w (make-array 64 :element-type '(unsigned-byte 32)))
        (k *sha256-constants*))
    (declare (type (simple-array (unsigned-byte 32) (*)) k) (dynamic-extent w))
    (dotimes (i 16)
      (setf (aref w i) (logior (ash (aref block (* 4 i)) 24)
                               (ash (aref block (+ 1 (* 4 i))) 16)
                               (ash (aref block (+ 2 (* 4 i))) 8)
                               (aref block (+ 3 (* 4 i))))))
    (loop for i from 16 below 64
          do (let* ((x (aref w (- i 15)))
                    (y (aref w (- i 2)))
                    (s0 (logxor (rotr32 x 7) (rotr32 x 18) (ash x -3)))
                    (s1 (logxor (rotr32 y 17) (rotr32 y 19) (ash y -10))))
               (setf (aref w i) (u32+ (aref w (- i 16)) s0 (aref w (- i 7)) s1))))
    (let ((a (aref state 0)) (b (aref state 1)) (c (aref state 2)) (d (aref state 3))
          (e (aref state 4)) (f (aref state 5)) (g (aref state 6)) (h (aref state 7)))
      (declare (type (unsigned-byte 32) a b c d e f g h))
      (dotimes (i 64)
        (let* ((s1 (logxor (rotr32 e 6) (rotr32 e 11) (rotr32 e 25)))
               (ch (logxor (logand e f) (logand (ldb (byte 32 0) (lognot e)) g)))
               (t1 (u32+ h s1 ch (aref k i) (aref w i)))
               (s0 (logxor (rotr32 a 2) (rotr32 a 13) (rotr32 a 22)))
               (maj (logxor (logand a b) (logand a c) (logand b c)))
               (t2 (u32+ s0 maj)))
          (setf h g  g f  f e  e (u32+ d t1)  d c  c b  b a  a (u32+ t1 t2))))
      (setf (aref state 0) (u32+ (aref state 0) a) (aref state 1) (u32+ (aref state 1) b)
            (aref state 2) (u32+ (aref state 2) c) (aref state 3) (u32+ (aref state 3) d)
            (aref state 4) (u32+ (aref state 4) e) (aref state 5) (u32+ (aref state 5) f)
            (aref state 6) (u32+ (aref state 6) g) (aref state 7) (u32+ (aref state 7) h)))))

(defun digest-process (digest)
  (if (eq (digest-kind digest) :md5)
      (md5-block (digest-state digest) (digest-buffer digest))
      (sha256-block (digest-state digest) (digest-buffer digest))))

(defun digest-update (digest octets)
  (let ((block (digest-buffer digest)))
    (incf (digest-length digest) (length octets))
    (loop for b across octets
          do (setf (aref block (digest-fill digest)) b)
             (when (= (incf (digest-fill digest)) 64)
               (digest-process digest)
               (setf (digest-fill digest) 0)))
    digest))

(defun digest-hex (digest)
  "Finish DIGEST and return it as hex text."
  (let* ((bits (* 8 (digest-length digest)))
         (md5 (eq (digest-kind digest) :md5))
         (pad (let ((n (- 56 (mod (1+ (digest-length digest)) 64))))
                (if (minusp n) (+ n 64) n)))
         (tail (make-array (+ 1 pad 8) :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref tail 0) #x80)
    (dotimes (i 8)
      (setf (aref tail (+ 1 pad i))
            (ldb (byte 8 (* 8 (if md5 i (- 7 i)))) bits)))
    (digest-update digest tail)
    (with-output-to-string (out)
      (loop for word across (digest-state digest)
            do (dotimes (i 4)
                 (format out "~(~2,'0x~)" (ldb (byte 8 (* 8 (if md5 i (- 3 i)))) word)))))))
