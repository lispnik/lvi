;;;; hex/struct.lisp — :struct, reading bytes as named fields
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A template is a list of fields, each written TYPE NAME:
;;;;
;;;;   u32le magic            a value: u8..u64 i8..i64 f16 f32 f64, le or be
;;;;   time32 made            a number shown as a date: time32 time64 filetime dostime
;;;;   u16[4] xs              four of them
;;;;   char[8] name           text; bytes[8] raw bytes; pad[8] skipped
;;;;   cstr title             text up to a NUL byte
;;;;   u16 len, char[len] s   a count may be the name of an earlier field,
;;;;   bytes[size-8] body     with + - * / and a number,
;;;;   chunk[*] chunks        or * for as many as reach the end of the file
;;;;   u8 kind:3, u8 flag:1   bit fields: fields of one type in a row share
;;;;                          its bytes, lowest bits first (highest if big-endian)
;;;;   u8 kind = 1:file 2:dir names for values
;;;;   point origin           a field whose type is a named template
;;;;   point[n] path          and an array of them
;;;;   u32 off -> entry[n]    a pointer: the value is the offset in the file of
;;;;                          what follows the arrow (~> counts from the start
;;;;                          of the record the field is in)
;;;;
;;;; Templates are named by :structdef, or in a file read by :structload:
;;;;
;;;;   struct point { i16 x, i16 y }
;;;;   struct shape {
;;;;     char[4] tag          # one field a line, or separated by , or ;
;;;;     u8 n
;;;;     point[n] path
;;;;   }
;;;;   magic shape 53485031   # :struct auto reads shape where a file starts so
;;;;
;;;; hex/formats.lisp holds templates for some common file formats.

(in-package #:lvi)

(defvar *struct-definitions* (make-hash-table :test 'equal)
  "Template name -> list of field texts.")
(defvar *struct-magics* '()
  "(template octets offset): the template :struct auto reads for a file with those bytes there.")
(defvar *struct-files-loaded* nil)
(defparameter *struct-max-lines* 20000 "Lines of fields listed by one :struct.")
(defparameter +struct-max-depth+ 16)
(defparameter +struct-shown-items+ 32 "Elements of an array, or bytes, shown on one line.")

(defstruct field
  kind type big name bits struct
  count               ; NIL, an integer, :REST, or (field-name operator number)
  count-text
  enum                ; ((value . name) ...)
  show                ; :unix :filetime or :dos, for a number that is a date
  target              ; for a pointer: the field at the offset this one holds
  relative)           ; true if that offset counts from the start of the record

(defparameter *reserved-type-names*
  '("char" "str" "string" "bytes" "hex" "pad" "skip" "cstr" "asciiz" "zstr"
    "time32" "time64" "filetime" "dostime" "auto"))

(defun parse-field-count (text)
  (cond ((null text) nil)
        ((every #'digit-char-p text) (parse-integer text))
        ((string= text "*") :rest)
        (t (multiple-value-bind (match regs)
               (cl-ppcre:scan-to-strings "^([A-Za-z_][A-Za-z0-9_]*)\\s*(?:([-+*/])\\s*(\\d+))?$" text)
             (unless match (ex-error "Cannot read the count [~A]: a number, a field, field+N, or *" text))
             (list (aref regs 0)
                   (and (aref regs 1) (char (aref regs 1) 0))
                   (and (aref regs 2) (parse-integer (aref regs 2))))))))

(defun parse-field-enum (text)
  "((value . name) ...) from \"1:file 2:dir\"."
  (mapcar (lambda (word)
            (let ((colon (position #\: word)))
              (unless (and colon (plusp colon) (< (1+ colon) (length word)))
                (ex-error "Names for values are written VALUE:NAME, as in 1:file 2:dir, not \"~A\"" word))
              (cons (parse-integer-text (subseq word 0 colon)) (subseq word (1+ colon)))))
          (split-words text)))

(defun parse-date-type (tname big-endian)
  "(values vtype big show) if TNAME is a date type such as time32 or dostimebe."
  (multiple-value-bind (match regs)
      (cl-ppcre:scan-to-strings "^(time32|time64|filetime|dostime)(le|be)?$" tname)
    (when match
      (let ((base (aref regs 0)) (suffix (aref regs 1)))
        (values (parse-value-type (if (member base '("time32" "dostime") :test #'string=) "u32" "u64") nil)
                (cond ((equal suffix "be") t) ((equal suffix "le") nil) (t big-endian))
                (cond ((string= base "filetime") :filetime)
                      ((string= base "dostime") :dos)
                      (t :unix)))))))

(defun parse-struct-field (text big-endian)
  "A field such as \"u32le magic\", \"char[8] name\", \"u16[n] xs\", \"u8 flag:1\",
\"u8 kind = 1:a 2:b\", \"point p\" or \"u32 off -> point[n]\"."
  (let ((whole (trim-blanks text)) (target nil) (relative nil) (enum nil))
    ;; A pointer: what is at the offset follows the arrow.
    (multiple-value-bind (match regs) (cl-ppcre:scan-to-strings "^(.*?)\\s*(->|~>)\\s*(.+)$" text)
      (when match
        (setf text (aref regs 0)
              relative (string= (aref regs 1) "~>")
              target (parse-struct-field (aref regs 2) big-endian))
        (unless (string= (field-name target) "")
          (ex-error "After the arrow write only a type: \"~A\"" whole))))
    (multiple-value-bind (match regs) (cl-ppcre:scan-to-strings "^(.*?)\\s*=\\s*(.+)$" text)
      (when match
        (setf text (aref regs 0) enum (parse-field-enum (aref regs 1)))))
    (multiple-value-bind (match regs)
        (cl-ppcre:scan-to-strings
         "^\\s*([A-Za-z_][A-Za-z0-9_]*)\\s*(?:\\[\\s*([^\\]]*?)\\s*\\])?\\s*([A-Za-z_][A-Za-z0-9_.]*)?\\s*(?::\\s*(\\d+))?\\s*$"
         text)
      (unless match (ex-error "Cannot read the field \"~A\": write TYPE NAME, as in u32le magic" whole))
      (let* ((tname (string-downcase (aref regs 0)))
             (count-text (aref regs 1))
             (count (parse-field-count count-text))
             (name (or (aref regs 2) ""))
             (bits (and (aref regs 3) (parse-integer (aref regs 3)))))
        (flet ((plain (field)
                 (when bits (ex-error "Only an integer field can have bits: \"~A\"" whole))
                 (when enum (ex-error "Only an integer field can have names for its values: \"~A\"" whole))
                 (when target (ex-error "Only an integer field can be a pointer: \"~A\"" whole))
                 (setf (field-count-text field) count-text)
                 field))
          (cond ((member tname '("char" "str" "string") :test #'string=)
                 (plain (make-field :kind :chars :count (or count 1) :name name)))
                ((member tname '("bytes" "hex") :test #'string=)
                 (plain (make-field :kind :bytes :count (or count 1) :name name)))
                ((member tname '("pad" "skip") :test #'string=)
                 (plain (make-field :kind :pad :count (or count 1) :name name)))
                ((member tname '("cstr" "asciiz" "zstr") :test #'string=)
                 (when count (ex-error "cstr takes no count: it ends at a NUL byte"))
                 (plain (make-field :kind :cstr :name name)))
                (t
                 (multiple-value-bind (type big show) (parse-date-type tname big-endian)
                   (unless type
                     (multiple-value-setq (type big) (parse-value-type tname big-endian)))
                   (cond ((null type)
                          ;; Not a type: the name of a template, looked up when it is read.
                          (plain (make-field :kind :struct :struct (aref regs 0) :count count :name name)))
                         ((and (or bits enum target) (eq (vtype-kind type) :float))
                          (ex-error "Only an integer field can have bits, names or an arrow: \"~A\"" whole))
                         ((and (or bits target) count)
                          (ex-error "An array cannot have bits or be a pointer: \"~A\"" whole))
                         ((and bits (not (<= 1 bits (* 8 (vtype-size type)))))
                          (ex-error "Bits are 1 to ~D of one ~A: \"~A\""
                                    (* 8 (vtype-size type)) (vtype-name type) whole))
                         ((and bits target)
                          (ex-error "A bit field cannot be a pointer: \"~A\"" whole))
                         (t
                          (when target
                            (setf (field-name target) (concatenate 'string name "->")))
                          (make-field :kind :value :type type :big big :count count :count-text count-text
                                      :name name :bits bits :enum enum :show show
                                      :target target :relative relative)))))))))))

(defun split-struct-fields (text)
  (remove "" (mapcar #'trim-blanks (cl-ppcre:split "[,;\\n]" text)) :test #'string=))

(defun parse-struct-fields (text)
  (mapcar (lambda (f) (parse-struct-field f (option :bigendian))) (split-struct-fields text)))

;;; Named templates

(defun define-struct (name text)
  (unless (cl-ppcre:scan "^[A-Za-z_][A-Za-z0-9_]*$" name)
    (ex-error "A template's name is letters, digits and _: ~A" name))
  (when (or (parse-value-type name nil)
            (member (string-downcase name) *reserved-type-names* :test #'string=))
    (ex-error "~A is a type: choose another name" name))
  (let ((fields (split-struct-fields text)))
    (unless fields (ex-error "The template ~A has no fields" name))
    ;; Read them now so that a mistake is reported where it was made.
    (dolist (f fields) (parse-struct-field f nil))
    (setf (gethash name *struct-definitions*) fields)))

(defun define-struct-magic (name octets &optional (offset 0))
  "Have :struct auto read template NAME for a file that has OCTETS at OFFSET."
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (setf *struct-magics*
          (cons (list name octets offset)
                (remove-if (lambda (m) (and (equalp (second m) octets) (= (third m) offset)))
                           *struct-magics*)))))

(defun load-struct-text (text)
  "Define every template (struct NAME { fields }) and magic (magic NAME HEX [at
OFFSET]) in TEXT. Returns how many templates."
  (let ((clean (cl-ppcre:regex-replace-all "(?m)(#|//).*$" text ""))
        (n 0))
    (cl-ppcre:do-register-groups (name body)
        ("struct\\s+([A-Za-z_][A-Za-z0-9_]*)\\s*\\{([^}]*)\\}" clean)
      (define-struct name body)
      (incf n))
    (cl-ppcre:do-register-groups (name digits offset)
        ("(?m)^\\s*magic\\s+([A-Za-z_][A-Za-z0-9_]*)\\s+((?:[0-9a-fA-F]{2}\\s*)+?)(?:\\s*at\\s+(\\d+))?\\s*$"
         (cl-ppcre:regex-replace-all "struct\\s+\\w+\\s*\\{[^}]*\\}" clean ""))
      (define-struct-magic name (chars-to-bytes (parse-hex-digits digits))
                           (if offset (parse-integer offset) 0)))
    n))

(defun load-struct-file (path)
  (load-struct-text (decode-text (read-file-octets path))))

(defun load-default-struct-files ()
  "Once: read ~/.lvi-structs and ./.lvi-structs if they are there."
  (unless *struct-files-loaded*
    (setf *struct-files-loaded* t)
    (dolist (path (list (merge-pathnames ".lvi-structs" (user-homedir-pathname))
                        (merge-pathnames ".lvi-structs")))
      (when (probe-file path)
        (ignore-errors (load-struct-file path))))))

(defun struct-fields-named (name)
  (load-default-struct-files)
  (let ((texts (or (gethash name *struct-definitions*)
                   (ex-error "Unknown type or template: ~A  (:structdef lists the templates)" name))))
    (parse-struct-fields (format nil "~{~A~^,~}" texts))))

(defex "structdef" (:abbrev "structd" :args "[name [fields]]" :range :none :bang t) (ed inv)
  "Give a list of :struct fields a name, which is then a type: :structdef point i16 x, i16 y.
With only a name it shows that template, with none it lists them all, and !
removes one."
  (load-default-struct-files)
  (multiple-value-bind (match regs)
      (cl-ppcre:scan-to-strings "^\\s*(\\S+)\\s*(.*)$" (exinv-args inv))
    (cond ((not match)
           (let ((names (sort (loop for k being the hash-keys of *struct-definitions* collect k) #'string<)))
             (unless names
               (ex-error "No templates: :structdef NAME TYPE NAME, ...  or :structload FILE"))
             (show-lines ed (loop for name in names
                                  collect (format nil "~A: ~{~A~^, ~}" name (gethash name *struct-definitions*))))))
          ((exinv-bang inv)
           (unless (remhash (aref regs 0) *struct-definitions*)
             (ex-error "No template ~A" (aref regs 0))))
          ((string= (trim-blanks (aref regs 1)) "")
           (let ((fields (or (gethash (aref regs 0) *struct-definitions*)
                             (ex-error "No template ~A" (aref regs 0)))))
             (show-lines ed (list (format nil "~A: ~{~A~^, ~}" (aref regs 0) fields)))))
          (t (define-struct (aref regs 0) (aref regs 1))
             (set-message ed "Template ~A defined: :struct ~A reads it at the cursor"
                          (aref regs 0) (aref regs 0))))))

(defex "structload" (:complete :file :abbrev "structl" :args "[file]" :range :none) (ed inv)
  "Read :struct templates from a file, written as  struct NAME { TYPE NAME, ... }.
Without a file, ~/.lvi-structs. That file and ./.lvi-structs are read without
asking the first time a template is needed."
  (let* ((name (or (file-arg ed (exinv-args inv))
                   (namestring (merge-pathnames ".lvi-structs" (user-homedir-pathname)))))
         (n (handler-case (load-struct-file (ex-pathname ed name))
              (ex-error (e) (error e))
              (error (e) (ex-error "~A: ~A" name e)))))
    (setf *struct-files-loaded* t)
    (set-message ed "~D template~:P read from ~A" n name)))

;;; Reading fields

(defun shown-items (items)
  (format nil "~{~A~^ ~}~:[~; ...~]"
          (subseq items 0 (min (length items) +struct-shown-items+))
          (> (length items) +struct-shown-items+)))

(defun printable-bytes (octets)
  (map 'string (lambda (byte) (if (<= 32 byte 126) (code-char byte) #\.)) octets))

(defun field-type-text (f &optional resolved)
  "The type of F as text, with RESOLVED, if given, as the count that was worked out."
  (let ((count (or resolved (field-count-text f))))
    (ecase (field-kind f)
      (:value (format nil "~A~:[le~;be~]~@[[~A]~]~@[:~D~]"
                      (case (field-show f)
                        (:unix (if (= (vtype-size (field-type f)) 4) "time32" "time64"))
                        (:filetime "filetime")
                        (:dos "dostime")
                        (t (vtype-name (field-type f))))
                      (field-big f) count (field-bits f)))
      (:chars (format nil "char[~A]" (or count 1)))
      (:bytes (format nil "bytes[~A]" (or count 1)))
      (:pad (format nil "pad[~A]" (or count 1)))
      (:cstr "cstr")
      (:struct (format nil "~A~@[[~A]~]" (field-struct f) count)))))

(defstruct (struct-reader (:conc-name sr-))
  rope                ; the bytes, one character each
  size
  emit                ; called with a line for each field, or NIL
  data                ; true if the values are wanted: text and bytes are then read whole
  (lines 0))

(defparameter +struct-data-limit+ (* 16 1024 1024) "Most bytes one text or bytes field is read as data.")

(defun sr-octets (reader at n)
  (let ((size (sr-size reader)))
    (chars-to-bytes (rope-substring (sr-rope reader) (min at size) (min size (+ at n))))))

(defun sr-line (reader at bytes name type value &optional writer)
  "A line of the list. WRITER, if the field can be changed, takes the new value
as text and returns (values offset length byte-characters) to put in its place."
  (when (sr-emit reader)
    (when (>= (incf (sr-lines reader)) *struct-max-lines*)
      ;; Enough: what has been read is shown.
      (throw 'struct-full t))
    (funcall (sr-emit reader) at bytes name type value writer)))

(defun field-count-value (reader f scopes at unit)
  "The number of elements of F, each UNIT bytes, read at AT: its count, the
value of the field its count names, or with * as many as reach the end."
  (let ((count (field-count f)))
    (cond ((null count) nil)
          ((integerp count) count)
          ((eq count :rest) (floor (max 0 (- (sr-size reader) at)) (max 1 unit)))
          (t (destructuring-bind (name operator number) count
               (let ((cell (some (lambda (scope) (assoc name (car scope) :test #'string=)) scopes)))
                 (unless cell
                   (ex-error "The count \"~A\" of ~A is not an integer field before it" name
                             (if (string= (field-name f) "") (field-type-text f) (field-name f))))
                 (let ((value (or (cdr cell) 0)))
                   (max 0 (case operator
                            (#\+ (+ value number))
                            (#\- (- value number))
                            (#\* (* value number))
                            (#\/ (if (zerop number) 0 (floor value number)))
                            (t value))))))))))

(defun field-key (name)
  "The keyword a field called NAME has in the data READ-HEXSTRUCT returns: hdr_len is :HDR-LEN."
  (intern (substitute #\- #\_ (string-upcase name)) :keyword))

(defun value-datum (type octets at big)
  "The value of TYPE at AT of OCTETS as a Lisp number."
  (let ((size (vtype-size type)))
    (ecase (vtype-kind type)
      (:unsigned (bytes-integer octets at size big))
      (:signed (bytes-integer octets at size big t))
      (:float (float-bits-value (bytes-integer octets at size big)
                                (vtype-exponent-bits type) (vtype-fraction-bits type))))))

(defun integer-note (f value)
  "What to say after the integer VALUE of field F: the name of the value, or its date."
  (or (cdr (assoc value (field-enum f)))
      (case (field-show f)
        (:unix (unix-time-string value))
        (:filetime (filetime-string value))
        (:dos (dos-datetime-string (ldb (byte 16 0) value) (ldb (byte 16 16) value))))))

(defun parse-field-integer (f text)
  "TEXT as a value for integer field F: a number, or one of the names of its values."
  (let ((named (rassoc (trim-blanks text) (field-enum f) :test #'string-equal)))
    (if named (car named) (parse-integer-text text))))

;;; Writers: closures that turn new text for a field into bytes to put in the file.

(defun scalar-writer (f at)
  (let ((type (field-type f)) (big (field-big f)))
    (lambda (text)
      (let ((octets (if (eq (vtype-kind type) :float)
                        (encode-value type (trim-blanks text) big)
                        (let ((v (parse-field-integer f text)))
                          (when (and (eq (vtype-kind type) :unsigned) (minusp v))
                            (vi-error "~A cannot be negative" (vtype-name type)))
                          (integer-bytes v (vtype-size type) big)))))
        (values at (vtype-size type) (bytes-to-chars octets))))))

(defun array-writer (f at n)
  (let ((type (field-type f)) (big (field-big f)))
    (lambda (text)
      (let ((words (split-words text)))
        (unless (= (length words) n) (vi-error "~D values are needed, separated by spaces" n))
        (values at (* n (vtype-size type))
                (bytes-to-chars (apply #'concatenate '(vector (unsigned-byte 8))
                                       (mapcar (lambda (w) (encode-value type w big)) words))))))))

(defun bits-writer (reader f unit-at shift)
  (let* ((type (field-type f)) (size (vtype-size type)) (big (field-big f)) (bits (field-bits f)))
    (lambda (text)
      (let ((v (parse-field-integer f text))
            (octets (sr-octets reader unit-at size)))
        (unless (<= (if (eq (vtype-kind type) :signed) (- (ash 1 (1- bits))) 0) v (1- (ash 1 bits)))
          (vi-error "~D does not fit in ~D bit~:P" v bits))
        (values unit-at size
                (bytes-to-chars
                 (integer-bytes (dpb (ldb (byte bits 0) v) (byte bits shift)
                                     (bytes-integer octets 0 size big))
                                size big)))))))

(defun text-writer (at n)
  "For char[N]: shorter text is filled out with NUL bytes."
  (lambda (text)
    (let ((chars (parse-text-pattern text)))
      (when (> (length chars) n) (vi-error "The field holds ~D byte~:P; that is ~D" n (length chars)))
      (values at n (concatenate 'string chars
                                (make-string (- n (length chars)) :initial-element (code-char 0)))))))

(defun bytes-writer (at n)
  (lambda (text)
    (let ((chars (or (parse-hex-digits text) (vi-error "Pairs of hex digits are needed"))))
      (unless (= (length chars) n) (vi-error "The field holds ~D byte~:P; that is ~D" n (length chars)))
      (values at n chars))))

(defun cstr-writer (at n)
  "For a cstr of N bytes before its NUL: the file's length changes with the text's."
  (lambda (text)
    (let ((chars (parse-text-pattern text)))
      (when (find (code-char 0) chars) (vi-error "The text of a cstr cannot hold a NUL byte"))
      (values at n chars))))

(defun read-fields (reader fields at prefix scopes depth)
  "Read FIELDS at offset AT, emitting a line for each. SCOPES holds the integer
fields read so far, innermost template first. Returns the offset after them
and the fields' values as an alist."
  (when (> depth +struct-max-depth+) (ex-error "Templates nested too deeply (does one contain itself?)"))
  (let ((scope (list '()))
        (base at)
        (data '())
        (pointers '())
        ;; The storage unit that bit fields are being taken from.
        (unit nil) (unit-at 0) (unit-used 0) (unit-value nil))
    (push scope scopes)
    (flet ((full-name (f) (concatenate 'string prefix (field-name f)))
           (note (f value)
             (unless (string= (field-name f) "")
               (push (cons (field-name f) value) (car scope))))
           (datum (f value)
             (unless (string= (field-name f) "")
               (push (cons (field-key (field-name f)) value) data)))
           (whole (at n)
             ;; The bytes to show are few; as data a field is read whole.
             (cond ((not (sr-data reader)) (sr-octets reader at (min n (* 4 +struct-shown-items+))))
                   ((> n +struct-data-limit+) (ex-error "A field of ~D bytes is too large to read" n))
                   (t (sr-octets reader at n)))))
      (dolist (f fields)
        (unless (field-bits f) (setf unit nil))
        (ecase (field-kind f)
          (:value
           (let* ((type (field-type f)) (size (vtype-size type)) (big (field-big f)))
             (cond
               ((field-bits f)
                (let ((bits (field-bits f)))
                  (unless (and unit (eq (field-type unit) type) (eq (field-big unit) big)
                               (<= (+ unit-used bits) (* 8 size)))
                    (let ((octets (sr-octets reader at size)))
                      (setf unit f unit-at at unit-used 0
                            unit-value (and (= (length octets) size) (bytes-integer octets 0 size big)))
                      (incf at size)))
                  (let* ((shift (if big (- (* 8 size) unit-used bits) unit-used))
                         (value (and unit-value (ldb (byte bits shift) unit-value))))
                    (when (and value (eq (vtype-kind type) :signed) (logbitp (1- bits) value))
                      (decf value (ash 1 bits)))
                    (incf unit-used bits)
                    (note f value)
                    (datum f value)
                    (sr-line reader unit-at size (full-name f) (field-type-text f)
                             (if value
                                 (format nil "~D  (0b~v,'0B)~@[  ~A~]" value bits (ldb (byte bits 0) value)
                                         (integer-note f value))
                                 "(past the end of the file)")
                             (and value (bits-writer reader f unit-at shift))))))
               (t
                (let* ((n (field-count-value reader f scopes at size))
                       (total (* size (or n 1)))
                       (octets (sr-octets reader at total))
                       (present (= (length octets) total))
                       (integer (and (null n) present (not (eq (vtype-kind type) :float))
                                     (bytes-integer octets 0 size big (eq (vtype-kind type) :signed)))))
                  (sr-line reader at total (full-name f) (field-type-text f n)
                           (cond ((not present) "(past the end of the file)")
                                 (n (shown-items (loop for i below n
                                                       collect (decode-value type octets (* i size) big))))
                                 ((eq (vtype-kind type) :float) (decode-value type octets 0 big))
                                 (t (format nil "~A  (0x~(~X~))~@[  ~A~]" (decode-value type octets 0 big)
                                            (bytes-integer octets 0 size big)
                                            (integer-note f integer))))
                           (cond ((not present) nil)
                                 (n (and (<= n +struct-shown-items+) (array-writer f at n)))
                                 (t (scalar-writer f at))))
                  (datum f (cond ((not present) nil)
                                 (n (loop for i below n collect (value-datum type octets (* i size) big)))
                                 (t (value-datum type octets 0 big))))
                  (when integer (note f integer))
                  (when (and (null n) (not present)) (note f nil))
                  (when (and (field-target f) integer)
                    (push (cons (field-target f) (if (field-relative f) (+ base integer) integer))
                          pointers))
                  (incf at total))))))
          ((:chars :bytes :pad)
           (let* ((n (field-count-value reader f scopes at 1))
                  (past (> (+ at n) (sr-size reader)))
                  (octets (and (not (eq (field-kind f) :pad)) (whole at n))))
             (unless (eq (field-kind f) :pad)
               (datum f (cond (past nil)
                              ((eq (field-kind f) :chars)
                               (decode-octets (subseq octets 0 (position 0 octets))))
                              (t octets)))
               (sr-line reader at n (full-name f)
                        (format nil "~(~A~)[~D]" (if (eq (field-kind f) :chars) "char" "bytes") n)
                        (cond (past "(past the end of the file)")
                              ((eq (field-kind f) :chars)
                               (format nil "\"~A\"~:[~;...~]"
                                       (printable-bytes
                                        (subseq octets 0 (min (or (position 0 octets) (length octets))
                                                              (* 4 +struct-shown-items+))))
                                       (and (> n (* 4 +struct-shown-items+)) (not (position 0 octets)))))
                              (t (format nil "~{~(~2,'0x~)~^ ~}~:[~; ...~]"
                                         (coerce (subseq octets 0 (min (length octets) +struct-shown-items+)) 'list)
                                         (> n +struct-shown-items+))))
                        (cond ((or past (zerop n)) nil)
                              ((eq (field-kind f) :chars) (text-writer at n))
                              ((<= n +struct-shown-items+) (bytes-writer at n)))))
             (incf at n)))
          (:cstr
           (let* ((size (sr-size reader))
                  (end (or (rope-search-forward (sr-rope reader) (string (byte-char 0)) at) size))
                  (n (min size (1+ end)))
                  (octets (whole at (max 0 (- end at)))))
             (datum f (and (< at size) (decode-octets octets)))
             (sr-line reader at (max 0 (- n at)) (full-name f) "cstr"
                      (if (>= at size)
                          "(past the end of the file)"
                          (format nil "\"~A\"~:[~;...~]"
                                  (printable-bytes (subseq octets 0 (min (length octets)
                                                                         (* 4 +struct-shown-items+))))
                                  (> (- end at) (* 4 +struct-shown-items+))))
                      (and (< at size) (cstr-writer at (- end at))))
             (setf at (max at n))))
          (:struct
           (let ((inner (struct-fields-named (field-struct f)))
                 (n (if (eq (field-count f) :rest)
                        most-positive-fixnum
                        (field-count-value reader f scopes at 1)))
                 (name (full-name f)))
             (if n
                 (let ((elements '()))
                   (dotimes (i n)
                     (when (>= at (sr-size reader)) (return))
                     (multiple-value-bind (next values)
                         (read-fields reader inner at (format nil "~A[~D]." name i) scopes (1+ depth))
                       (when (= next at) (return))
                       (setf at next)
                       (push values elements)))
                   (datum f (nreverse elements)))
                 (multiple-value-bind (next values)
                     (read-fields reader inner at
                                  (cond ((string= name "") "")
                                        ;; What a pointer leads to needs no dot after its arrow.
                                        ((string= (field-name f) "") name)
                                        (t (concatenate 'string name ".")))
                                  scopes (1+ depth))
                   (setf at next)
                   (if (string= (field-name f) "")
                       ;; A template read without a name: its fields are this record's.
                       (setf data (append (reverse values) data))
                       (datum f values))))))))
      ;; What the pointers lead to is read last, when every count is known.
      (dolist (pointer (nreverse pointers))
        (destructuring-bind (target . address) pointer
          ;; An offset of zero in a record that is itself at zero means "none".
          (when (and (<= 0 address) (/= address base) (< address (sr-size reader)))
            (multiple-value-bind (next values)
                (read-fields reader (list target) address prefix scopes (1+ depth))
              (declare (ignore next))
              (setf data (append (reverse values) data))))))
      (values at (nreverse data)))))

;;; Recognising a file

(defvar *format-detectors* '()
  "Functions of a byte rope that return (values template offset big-endian description) or NIL.")

(defun rope-starts-with-p (rope octets &optional (offset 0))
  (and (<= (+ offset (length octets)) (rope-chars rope))
       (equalp octets (chars-to-bytes (rope-substring rope offset (+ offset (length octets)))))))

(defun detect-format (rope)
  "What :struct auto reads for the bytes in ROPE: (values template offset big-endian description).
BIG-ENDIAN is T or NIL, or :KEEP to leave the 'bigendian' option as it is."
  (load-default-struct-files)
  (dolist (magic *struct-magics*)
    (destructuring-bind (name octets offset) magic
      (when (rope-starts-with-p rope octets offset)
        (return-from detect-format (values name 0 :keep name)))))
  (dolist (detector *format-detectors*)
    (multiple-value-bind (name offset big description) (funcall detector rope)
      (when name (return-from detect-format (values name offset big description))))))

(defmacro with-byte-order ((big) &body body)
  "Run BODY with the 'bigendian' option as BIG says (:KEEP leaves it)."
  (let ((old (gensym)) (new (gensym)))
    `(let ((,old (option :bigendian)) (,new ,big))
       (unless (eq ,new :keep) (setf (option :bigendian) (and ,new t)))
       (unwind-protect (progn ,@body)
         (setf (option :bigendian) ,old)))))

;;; The command

(defun struct-results (b args start)
  "Read the template or fields ARGS in buffer B at START. Returns the title,
the lines, each line's offset (or (offset . bytes)) and each line's writer."
  (let ((records 1) (big :keep) (description nil))
    ;; A leading number is how many records to read.
    (multiple-value-bind (match regs) (cl-ppcre:scan-to-strings "^(\\d+)\\s+(.*)$" args)
      (when match
        (setf records (max 1 (parse-integer (aref regs 0))) args (aref regs 1))))
    (when (string-equal (trim-blanks args) "auto")
      (multiple-value-bind (name offset order what) (detect-format (buffer-text b))
        (unless name
          (ex-error "No template is known for a file that begins ~{~(~2,'0x~)~^ ~}  (see :help templates)"
                    (coerce (chars-to-bytes (buffer-substring b 0 (min 8 (buffer-length b)))) 'list)))
        (setf args name start offset big order description what)))
    (with-byte-order (big)
      (let* ((fields (parse-struct-fields args))
             (rows '())
             (reader (make-struct-reader
                      :rope (buffer-text b) :size (buffer-length b)
                      :emit (lambda (at bytes name type value writer)
                              (push (list at bytes name type value writer) rows))))
             (at start) (first-size nil) (read 0) (full nil))
        (unless fields (ex-error "No fields"))
        (setf full
              (catch 'struct-full
                (dotimes (r records)
                  (when (>= at (buffer-length b)) (return))
                  (when (> records 1) (push (list at nil (format nil "record ~D at 0x~(~X~)" r at)) rows))
                  (let ((next (read-fields reader fields at "" '() 0)))
                    (when (= next at) (ex-error "The fields take no bytes"))
                    (unless first-size (setf first-size (- next at)))
                    (setf at next)
                    (incf read)))
                nil))
        (setf rows (nreverse rows))
        (let ((name-width (reduce #'max rows :key (lambda (row) (if (second row) (length (third row)) 0))
                                             :initial-value 4))
              (type-width (reduce #'max rows :key (lambda (row) (if (second row) (length (fourth row)) 0))
                                             :initial-value 4)))
          (values
           (if full
               (format nil "~@[~A: ~]the first ~D fields from 0x~(~X~) (there are more)"
                       description (length rows) start)
               (format nil "~@[~A: ~]~D byte~:P a record, from 0x~(~X~)~@[, ~D records~]~@[, ~D bytes in all~]"
                       description (or first-size 0) start (and (> records 1) read)
                       ;; Records with counted fields need not all be the same size.
                       (and (/= (- at start) (* read (or first-size 0))) (- at start))))
           (loop for (offset bytes name type value) in rows
                 collect (if bytes
                             (format nil "0x~(~8,'0X~)  ~vA  ~vA  ~A" offset name-width name type-width type value)
                             name))
           (loop for (offset bytes) in rows
                 collect (if (and bytes (plusp bytes)) (cons offset bytes) offset))
           (loop for row in rows collect (sixth row))))))))

(defex "struct" (:abbrev "stru" :args "[count] type name, ... | auto" :range :none) (ed inv)
  "Hex view: read the bytes at the cursor as named fields, shown as a list.
Fields are TYPE NAME, separated by commas: u32le magic, u8 n, char[n] name. A
template's name stands for its fields, and a count before them reads that many
records. :struct auto, or :struct alone the first time, recognises ELF,
Mach-O, PNG, ZIP and gzip files. Enter on a line of the list goes to the
field. :help struct-fields lists the forms a field takes."
  (let* ((b (require-hex ed))
         (args (trim-blanks (exinv-args inv)))
         (args (cond ((string/= args "") (setf (editor-last-struct ed) args))
                     ((editor-last-struct ed))
                     ;; Nothing asked for and nothing to repeat: see what the file is.
                     (t "auto")))
         (start (cursor-offset ed)))
    (multiple-value-bind (title lines offsets writers) (struct-results b args start)
      (show-hex-results ed title lines offsets
                        :writers writers
                        :refresh (lambda () (struct-results b args start))))))

(defex "field" (:abbrev "fie" :args "value" :range :none :bar nil) (ed inv)
  "In the list :struct shows: give the field on the cursor's line a new value.
A number, the name of one of its values, text, hex digits, or the values of
an array. It is written into the file's buffer, as one undo step there."
  (let* ((buffer (editor-buffer ed))
         (list (or (buffer-hexlist buffer)
                   (ex-error "Use :field VALUE on a line of the list that :struct shows")))
         (target (hexlist-target list))
         (writers (hexlist-writers list))
         (line (cursor-line ed))
         (writer (and (< line (length writers)) (aref writers line)))
         (text (exinv-args inv)))
    (unless writer (ex-error "This line is not a field that can be changed here"))
    (when (string= (trim-blanks text) "") (ex-error "Usage: field VALUE   (the new value of the field on this line)"))
    (unless (and target (hex-buffer-p target)) (ex-error "The file is no longer in the hex view"))
    (multiple-value-bind (offset length chars) (funcall writer text)
      (when (> (+ offset length) (buffer-length target)) (ex-error "The file has changed: read the fields again"))
      (let ((before (buffer-text target))
            (w (find (editor-history-origin ed) (other-windows ed))))
        (buffer-replace target offset (+ offset length) chars)
        ;; One step to undo, in the file's own history.
        (unless (eq before (buffer-text target))
          (record-undo target before (if w (win-line w) 0) (if w (win-col w) 0))))
      ;; Read the fields again: other lines may depend on this one.
      (multiple-value-bind (title lines offsets writers) (funcall (hexlist-refresh list))
        (set-buffer-string buffer (format nil "~A~{~%~A~}" title lines))
        (set-hexlist-lines list offsets writers)
        (setf *undo-touched* t)
        (set-cursor ed (min line (last-line buffer)) 0)
        (hexlist-preview ed)
        (set-message ed "~D byte~:P written at 0x~(~X~); u in the window below undoes it"
                     (length chars) offset)))))

;;; From Lisp
;;;
;;; DEFHEXSTRUCT defines a template in Lisp syntax and READ-HEXSTRUCT returns
;;; what one reads as data, for init files, hooks and commands:
;;;
;;;   (defhexstruct point (x :i16) (y :i16))
;;;   (defhexstruct shape
;;;     (tag (:char 4))
;;;     (n :u8)
;;;     (path (point n))             ; a count can be an earlier field
;;;     (kind :u8 :bits 3)
;;;     (name :cstr))
;;;   (read-hexstruct 'shape)        ; at the cursor of the current buffer
;;;   => ((:tag . "SHP1") (:n . 3) (:path ((:x . 10) (:y . 20)) ...) ...)

(defun hexstruct-name (name)
  "The template name for NAME, a string or a symbol: MY-HEADER is my_header."
  (if (stringp name)
      name
      (substitute #\_ #\- (string-downcase (symbol-name name)))))

(defun hexstruct-type-text (type)
  "The text for a Lisp type: TYPE or (TYPE COUNT), COUNT a number, a field, (FIELD - 8) or *."
  (multiple-value-bind (base count) (if (consp type) (values (first type) (second type)) (values type nil))
    (when (and (consp type) (or (null count) (cddr type)))
      (error "A field's type is TYPE or (TYPE COUNT): ~S" type))
    (format nil "~A~@[[~A]~]" (hexstruct-name base)
            (cond ((null count) nil)
                  ((integerp count) count)
                  ((consp count)
                   (destructuring-bind (field operator number) count
                     (format nil "~A~A~D" (hexstruct-name field) (symbol-name operator) number)))
                  (t (hexstruct-name count))))))

(defun hexstruct-field-text (spec)
  "The field text for the Lisp field SPEC: (NAME TYPE &key BITS ENUM -> ~>)."
  (destructuring-bind (name type &key bits enum ((:-> pointer)) ((:~> relative))) spec
    (format nil "~A~@[ ~A~]~@[:~D~]~@[ = ~{~A~^ ~}~]~@[ -> ~A~]~@[ ~~> ~A~]"
            (hexstruct-type-text type)
            (and name (hexstruct-name name))
            bits
            (loop for (value . label) in enum
                  collect (format nil "~D:~A" value (if (stringp label) label (hexstruct-name label))))
            (and pointer (hexstruct-type-text pointer))
            (and relative (hexstruct-type-text relative)))))

(defun define-hexstruct (name fields)
  "Define the template NAME from Lisp field specs (see DEFHEXSTRUCT). Returns NAME."
  (define-struct (hexstruct-name name)
    (format nil "~{~A~^,~}" (mapcar #'hexstruct-field-text fields)))
  name)

(defmacro defhexstruct (name &body fields)
  "Define a :struct template. Each field is (NAME TYPE &key BITS ENUM -> ~>):

  (x :i16)  (id :u32be)  (ratio :f64)     a number, le or be if it matters
  (made :time32)                          a date: :time32 :time64 :filetime :dostime
  (xs (:u16 4))                           an array
  (tag (:char 4))  (raw (:bytes 8))       text and raw bytes
  (nil (:pad 2))                          bytes to skip
  (title :cstr)                           text up to a NUL byte
  (n :u8) (text (:char n))                a count can be an earlier field,
  (body (:bytes (size - 8)))              a field and a number,
  (chunks (chunk *))                      or * for all that reach the end
  (kind :u8 :bits 3) (on :u8 :bits 1)     bit fields sharing a byte
  (kind :u8 :enum ((1 . file) (2 . dir))) names for values
  (origin point)  (path (point n))        another template, and an array of them
  (off :u32 :-> (entry n))                a pointer to an offset in the file
                                          (:~> counts from the start of the record)

A hyphen in a name is an underscore in the template: MY-LEN is my_len in :struct."
  `(define-hexstruct ',name ',fields))

(defun define-hexmagic (name octets &key (offset 0))
  "Have :struct auto read the template NAME for a file with OCTETS (a vector,
or a string of hex digits) at OFFSET."
  (define-struct-magic (hexstruct-name name)
                       (if (stringp octets)
                           (chars-to-bytes (or (parse-hex-digits octets) (ex-error "Not hex digits: ~A" octets)))
                           octets)
                       offset)
  name)

(defun hexstruct-source-rope (in)
  "The byte rope to read from IN: a buffer (in either view) or a vector of octets."
  (etypecase in
    (buffer (values (rope-in-view in (buffer-text in) (buffer-view-tag in) t)))
    (vector (string-to-rope (bytes-to-chars (coerce in '(simple-array (unsigned-byte 8) (*))))))))

(defun read-hexstruct (name &key in offset count)
  "Read the template NAME (a symbol or a string) and return its fields as an
alist keyed by keywords, with the offset after it as a second value. NAME may
be :AUTO, to read whatever template the bytes are recognised as (NIL if none).

IN is a buffer or a vector of octets; by default the current buffer, which
need not be in the hex view. OFFSET is in bytes; by default the cursor in a hex
view and 0 otherwise. With COUNT, that many records are read (fewer if the
bytes run out) and a list of alists is returned.

Numbers are integers and floats (:NAN, :INF and :-INF for those), text fields
are strings, bytes fields are octet vectors, arrays are lists, a nested
template is an alist, and a field past the end of the bytes is NIL. What a
pointer field P leads to is under the key :P->. A mistake in the template is
signalled as an EX-ERROR."
  (let* ((in (or in (editor-buffer *editor*)))
         (rope (hexstruct-source-rope in))
         (big :keep)
         (offset (or offset
                     (if (and (typep in 'buffer) (buffer-hex in) *editor* (eq in (editor-buffer *editor*)))
                         (cursor-offset *editor*)
                         0))))
    (when (eq name :auto)
      (multiple-value-bind (template start order) (detect-format rope)
        (unless template (return-from read-hexstruct nil))
        (setf name template offset start big order)))
    (with-byte-order (big)
      (let ((fields (struct-fields-named (hexstruct-name name)))
            (reader (make-struct-reader :rope rope :size (rope-chars rope) :data t))
            (at offset)
            (records '()))
        (dotimes (i (or count 1))
          (when (and count (>= at (rope-chars rope))) (return))
          (multiple-value-bind (next values) (read-fields reader fields at "" '() 0)
            (when (and count (= next at)) (ex-error "The template ~A takes no bytes" name))
            (setf at next)
            (push values records)))
        (values (if count (nreverse records) (first records)) at)))))
