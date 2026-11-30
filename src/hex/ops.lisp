;;;; hex/ops.lisp — arithmetic and re-encoding of selected bytes, and statistics
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defparameter +transform-limit+ (* 64 1024 1024)
  "Most bytes that a command which needs them all in memory will take.")

(defun selection-or-error (ed what)
  "(values start end) of the selection the ex command was typed from."
  (require-hex ed)
  (multiple-value-bind (s e selected) (hex-ex-range ed)
    (unless selected (ex-error "Select the bytes first (v): ~A works on a selection" what))
    (values s e)))

(defun transform-selection (ed what fn &key (unit 1))
  "Change the selected bytes in place. FN is given the octets of a piece (a
whole number of UNITs) and where the piece starts in the selection, and
alters them."
  (multiple-value-bind (s e) (selection-or-error ed what)
    (unless (zerop (mod (- e s) unit))
      (ex-error "The selection is ~D byte~:P, not a multiple of ~D" (- e s) unit))
    (let ((b (editor-buffer ed))
          (piece (* unit (max 1 (floor 65536 unit)))))
      (loop for pos from s below e by piece
            do (let* ((end (min e (+ pos piece)))
                      (octets (chars-to-bytes (buffer-substring b pos end))))
                 (funcall fn octets (- pos s))
                 (hex-replace-bytes ed pos end (bytes-to-chars octets)))))
    (hex-goto ed s)
    (set-message ed "~D byte~:P: ~A" (- e s) what)))

(defun replace-selection (ed what fn)
  "Replace the selected bytes with the octets FN makes of them; their number may change."
  (multiple-value-bind (s e) (selection-or-error ed what)
    (when (> (- e s) +transform-limit+) (ex-error "More than 64 MB: select less"))
    (let* ((b (editor-buffer ed))
           (new (funcall fn (chars-to-bytes (buffer-substring b s e)))))
      (hex-replace-bytes ed s e (bytes-to-chars new))
      (hex-goto ed s)
      (set-message ed "~D byte~:P became ~D: ~A" (- e s) (length new) what))))

;;; Bitwise operations with a key

(defun key-argument (inv usage)
  (let ((key (parse-hex-digits (exinv-args inv))))
    (unless key (ex-error "Usage: ~A HEXBYTES, over a selection (v); the bytes repeat as a key" usage))
    (chars-to-bytes key)))

(defmacro define-key-operation (name function doc)
  `(defex ,name (:args "hexbytes" :range :none) (ed inv)
     ,doc
     (let ((key (key-argument inv ,name)))
       (transform-selection
        ed (format nil "~A ~{~(~2,'0x~)~^ ~}" ,name (coerce key 'list))
        (lambda (octets at)
          (dotimes (i (length octets))
            (setf (aref octets i)
                  (,function (aref octets i) (aref key (mod (+ at i) (length key)))))))))))

(define-key-operation "xor" logxor
  "Hex view: exclusive-or the selection with a key of bytes, repeated: :xor 5a.")
(define-key-operation "and" logand
  "Hex view: and the selection with a key of bytes, repeated.")
(define-key-operation "or" logior
  "Hex view: or the selection with a key of bytes, repeated.")

(defex "not" (:range :none) (ed inv)
  "Hex view: invert every bit of the selection."
  (transform-selection ed "inverted"
                       (lambda (octets at)
                         (declare (ignore at))
                         (dotimes (i (length octets))
                           (setf (aref octets i) (logxor #xFF (aref octets i)))))))

;;; Arithmetic on the selection as numbers

(defun element-arguments (inv usage)
  "(values type big-endian number) from \"[TYPE] N\": the type defaults to u8."
  (let* ((words (split-words (exinv-args inv)))
         (type nil) (big (option :bigendian)))
    (when (= (length words) 2)
      (multiple-value-setq (type big) (parse-value-type (first words) (option :bigendian)))
      (unless (and type (not (eq (vtype-kind type) :float)))
        (ex-error "~A is not an integer type: use u8 i8 u16 i16 u32 i32 u64 i64, le or be" (first words)))
      (pop words))
    (unless (= (length words) 1) (ex-error "Usage: ~A [TYPE] N, over a selection (v)" usage))
    (values (or type (parse-value-type "u8" nil)) big (parse-integer-text (first words)))))

(defun map-elements (ed what type big fn)
  "Replace each TYPE-sized number in the selection with FN of it, kept to the type's bits."
  (let* ((size (vtype-size type)) (bits (* 8 size)))
    (transform-selection
     ed what
     (lambda (octets at)
       (declare (ignore at))
       (loop for i from 0 below (length octets) by size
             do (let ((new (integer-bytes (ldb (byte bits 0) (funcall fn (bytes-integer octets i size big)))
                                          size big)))
                  (replace octets new :start1 i))))
     :unit size)))

(defex "add" (:args "[type] n" :range :none) (ed inv)
  "Hex view: add a number to each byte of the selection: :add 1.
With an integer type the selection is read as numbers of that type: :add u16 -3."
  (multiple-value-bind (type big n) (element-arguments inv "add")
    (map-elements ed (format nil "~@D to each ~A" n (vtype-name type)) type big
                  (lambda (v) (+ v n)))))

(defex "shl" (:args "[type] n" :range :none) (ed inv)
  "Hex view: shift each byte of the selection left by a number of bits.
With an integer type the selection is read as numbers of that type: :shl u32 2."
  (multiple-value-bind (type big n) (element-arguments inv "shl")
    (when (minusp n) (ex-error "Shift by a number that is not negative"))
    (map-elements ed (format nil "each ~A shifted left ~D" (vtype-name type) n) type big
                  (lambda (v) (ash v n)))))

(defex "shr" (:args "[type] n" :range :none) (ed inv)
  "Hex view: shift each byte of the selection right by a number of bits.
With an integer type the selection is read as numbers of that type: :shr i32 1."
  (multiple-value-bind (type big n) (element-arguments inv "shr")
    (when (minusp n) (ex-error "Shift by a number that is not negative"))
    (let ((bits (* 8 (vtype-size type))) (signed (eq (vtype-kind type) :signed)))
      (map-elements ed (format nil "each ~A shifted right ~D" (vtype-name type) n) type big
                    (lambda (v)
                      ;; A signed type keeps its sign.
                      (ash (if (and signed (logbitp (1- bits) v)) (- v (ash 1 bits)) v) (- n)))))))

;;; Byte order

(defex "swap" (:args "[n]" :range :none) (ed inv)
  "Hex view: reverse the order of the bytes in each group of n (2) in the selection."
  (let* ((arg (trim-blanks (exinv-args inv)))
         (n (cond ((string= arg "") 2)
                  ((every #'digit-char-p arg) (parse-integer arg))
                  (t (ex-error "Usage: swap [N]: reverse the bytes of each group of N (2 if not given)")))))
    (unless (>= n 2) (ex-error "A group is 2 bytes or more"))
    (transform-selection ed (format nil "byte order swapped in groups of ~D" n)
                         (lambda (octets at)
                           (declare (ignore at))
                           (loop for i from 0 below (length octets) by n
                                 do (setf (subseq octets i (+ i n))
                                          (reverse (subseq octets i (+ i n))))))
                         :unit n)))

(defex "reverse" (:range :none) (ed inv)
  "Hex view: reverse the order of the selected bytes."
  (replace-selection ed "reversed" #'reverse))

;;; Text encodings of bytes

(defun base64-decode (octets)
  "The bytes that the base64 text in OCTETS stands for. Spaces and line breaks
are skipped; the URL-safe alphabet is taken too."
  (let ((out (make-array (ceiling (* 3 (length octets)) 4) :element-type '(unsigned-byte 8)
                                                           :fill-pointer 0))
        (acc 0) (bits 0) (ended nil))
    (loop for byte across octets
          do (let ((v (cond ((<= 65 byte 90) (- byte 65))
                            ((<= 97 byte 122) (- byte 71))
                            ((<= 48 byte 57) (+ byte 4))
                            ((or (= byte 43) (= byte 45)) 62)
                            ((or (= byte 47) (= byte 95)) 63)
                            ((= byte 61) (setf ended t) nil)
                            ((member byte '(9 10 13 32)) nil)
                            (t (ex-error "Not base64: the byte 0x~(~2,'0x~)" byte)))))
               (when v
                 (when ended (ex-error "Not base64: text after the = padding"))
                 (setf acc (logior (ash acc 6) v))
                 (incf bits 6)
                 (when (>= bits 8)
                   (decf bits 8)
                   (vector-push (ldb (byte 8 bits) acc) out)
                   (setf acc (ldb (byte bits 0) acc))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun encoding-argument (inv usage)
  (let ((arg (string-downcase (trim-blanks (exinv-args inv)))))
    (cond ((string= arg "base64") :base64)
          ((string= arg "hex") :hex)
          (t (ex-error "Usage: ~A base64 | hex, over a selection (v)" usage)))))

(defex "encode" (:complete '("base64" "hex") :args "base64 | hex" :range :none) (ed inv)
  "Hex view: replace the selection with its base64 or hex text; its length changes."
  (let ((kind (encoding-argument inv "encode")))
    (replace-selection ed (format nil "encoded as ~(~A~)" kind)
                       (lambda (octets)
                         (encode-string
                          (if (eq kind :base64)
                              (base64-encode octets)
                              (format nil "~{~(~2,'0x~)~}" (coerce octets 'list))))))))

(defex "decode" (:complete '("base64" "hex") :args "base64 | hex" :range :none) (ed inv)
  "Hex view: replace selected base64 or hex text with the bytes it stands for."
  (let ((kind (encoding-argument inv "decode")))
    (replace-selection ed (format nil "decoded from ~(~A~)" kind)
                       (lambda (octets)
                         (if (eq kind :base64)
                             (base64-decode octets)
                             (chars-to-bytes
                              (or (parse-hex-digits (bytes-to-chars octets))
                                  (ex-error "Not pairs of hex digits"))))))))

;;; Statistics

(defun count-byte-values (ed)
  "(values counts total selected) for the selection or the whole buffer."
  (let ((b (require-hex ed))
        (counts (make-array 256 :element-type 'fixnum :initial-element 0)))
    (multiple-value-bind (s e selected) (hex-ex-range ed)
      (map-buffer-octets b s e (lambda (octets)
                                 (declare (type (simple-array (unsigned-byte 8) (*)) octets))
                                 (loop for byte across octets do (incf (aref counts byte)))))
      (values counts (- e s) selected s e))))

(defun byte-entropy (counts total)
  "Bits of information per byte, from 0 to 8."
  (if (zerop total)
      0d0
      (- (loop for c across counts
               unless (zerop c)
                 sum (let ((p (/ (float c 1d0) total))) (* p (log p 2d0)))))))

(defun byte-label (byte)
  (format nil "~(~2,'0x~)~:[~; '~C'~]" byte (<= 33 byte 126) (code-char byte)))

(defex "entropy" (:range :none) (ed inv)
  "Hex view: show how many bits of information a byte carries, and the commonest bytes.
Of the selection, or of the whole buffer. Near 8 bits is compressed or
encrypted data."
  (multiple-value-bind (counts total selected) (count-byte-values ed)
    (when (zerop total) (ex-error "No bytes"))
    (let* ((entropy (byte-entropy counts total))
           (distinct (count-if #'plusp counts))
           (printable (loop for byte from 32 to 126 sum (aref counts byte)))
           (common (subseq (sort (loop for byte below 256
                                       when (plusp (aref counts byte)) collect byte)
                                 #'> :key (lambda (byte) (aref counts byte)))
                           0 (min 5 distinct))))
      (show-lines
       ed
       (list (format nil "~:[whole buffer~;selection~], ~D byte~:P" selected total)
             (format nil "entropy    ~,3F bits a byte  (~A)" entropy
                     (cond ((> entropy 7.5) "looks compressed, encrypted or random")
                           ((> entropy 6.0) "dense: code or packed data")
                           ((> entropy 3.5) "text or structured data")
                           (t "very regular: padding or few values")))
             (format nil "values     ~D of 256 occur" distinct)
             (format nil "printable  ~,1F%   zero ~,1F%" (/ (* 100.0 printable) total)
                     (/ (* 100.0 (aref counts 0)) total))
             (format nil "commonest  ~{~A~^   ~}"
                     (loop for byte in common
                           collect (format nil "~A ~,1F%" (byte-label byte)
                                           (/ (* 100.0 (aref counts byte)) total)))))))))

(defex "histogram" (:abbrev "histo" :range :none) (ed inv)
  "Hex view: list every byte value by how often it occurs; Enter goes to its first occurrence."
  (multiple-value-bind (counts total selected s e) (count-byte-values ed)
    (when (zerop total) (ex-error "No bytes"))
    (let* ((b (editor-buffer ed))
           (bytes (sort (loop for byte below 256 when (plusp (aref counts byte)) collect byte)
                        #'> :key (lambda (byte) (aref counts byte))))
           (most (aref counts (first bytes))))
      (show-hex-results
       ed
       (format nil "~D value~:P in ~:[the buffer~;the selection~] (~D byte~:P, ~,3F bits a byte): value, count, share; Enter goes to the first"
               (length bytes) selected total (byte-entropy counts total))
       (loop for byte in bytes
             for count = (aref counts byte)
             collect (format nil "~7A ~10D ~6,2F%  ~A" (byte-label byte) count (/ (* 100.0 count) total)
                             (make-string (max 1 (round (* 40 count) most)) :initial-element #\#)))
       (loop for byte in bytes
             collect (let ((at (hex-search-forward b (string (byte-char byte)) s)))
                       (if (and at (< at e)) (cons at 1) s)))))))
