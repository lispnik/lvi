;;;; hex/commands.lisp — ex commands for the hex view
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defex "hex" (:range :none) (ed inv)
  "Show the buffer as bytes: rows of offset, hex and text, with an inspector under them.
It is the same buffer, one character for each byte, so undo, registers and
windows work as before and the file is written back exactly. :help hexview
lists the keys."
  (switch-buffer-mode ed t)
  (set-message ed "Hex view: Tab changes pane, r R overwrite, i a insert, :nohex goes back"))

(defex "nohex" (:range :none) (ed inv)
  "Go back from the hex view to text; unsaved changes and the undo history are kept."
  (switch-buffer-mode ed nil))

(defun hex-ex-range (ed)
  "The bytes an ex command acts on: the selection it was typed from, or the whole buffer."
  (if *hex-selection*
      (values (car *hex-selection*) (cdr *hex-selection*) t)
      (values 0 (buffer-length (editor-buffer ed)) nil)))

(defun map-buffer-octets (b start end fn)
  "Call FN with the octets of [START,END) a piece at a time."
  (loop for pos from start below end by 65536
        do (funcall fn (chars-to-bytes (buffer-substring b pos (min end (+ pos 65536)))))))

;;; Going places

(defun hex-bookmark-offset (b name)
  (let ((tr (cdr (assoc name (buffer-hex-bookmarks b) :test #'string=))))
    (and tr (tracker-valid tr) (tracker-offset tr))))

(defex "go" (:args "offset | +N | -N | name" :range :none) (ed inv)
  "Hex view: go to an offset, or to a bookmark by name.
An offset is decimal, or hex with 0x; +N and -N are relative to the cursor.
A number alone after : does the same: :1024 :0x400 :+16."
  (let* ((b (require-hex ed))
         (arg (trim-blanks (exinv-args inv)))
         (off (or (parse-offset arg (cursor-offset ed))
                  (hex-bookmark-offset b arg)
                  (ex-error "No offset or bookmark: ~A" arg))))
    (set-jump-mark ed)
    (hex-goto ed off)))

(defex "bookmark" (:abbrev "bo" :args "[name]" :range :none :bang t) (ed inv)
  "Hex view: give the offset under the cursor a name, for :go; ! removes the name.
Without a name it lists the bookmarks."
  (let ((b (require-hex ed))
        (name (trim-blanks (exinv-args inv))))
    (cond ((string= name "") (show-bookmarks ed))
          ((exinv-bang inv)
           (let ((entry (or (assoc name (buffer-hex-bookmarks b) :test #'string=)
                            (ex-error "No bookmark ~A" name))))
             (remove-trackers b (list (cdr entry)))
             (setf (buffer-hex-bookmarks b) (remove entry (buffer-hex-bookmarks b)))))
          ((parse-offset name) (ex-error "A bookmark needs a name that is not a number"))
          (t
           (let ((entry (assoc name (buffer-hex-bookmarks b) :test #'string=)))
             (if entry
                 (setf (tracker-offset (cdr entry)) (cursor-offset ed)
                       (tracker-valid (cdr entry)) t)
                 (setf (buffer-hex-bookmarks b)
                       (append (buffer-hex-bookmarks b)
                               (list (cons name (add-tracker b (cursor-offset ed)))))))
             (set-message ed "Bookmark ~A at 0x~(~X~)" name (cursor-offset ed)))))))

(defun show-bookmarks (ed)
  (let* ((b (require-hex ed))
         (marks (sort (loop for (name . tr) in (buffer-hex-bookmarks b)
                            when (tracker-valid tr) collect (cons name (tracker-offset tr)))
                      #'< :key #'cdr)))
    (unless marks (ex-error "No bookmarks: :bookmark NAME sets one at the cursor"))
    (show-hex-results ed "Bookmarks (Enter goes to one)"
                      (loop for (name . off) in marks
                            collect (format nil "0x~(~8,'0X~)  ~A" off name))
                      (mapcar #'cdr marks))))

(defex "bookmarks" (:range :none) (ed inv)
  "Hex view: list the bookmarks; Enter on one goes to it."
  (show-bookmarks ed))

(defex "hexorigin" (:args "[offset]" :range :none :bang t) (ed inv)
  "Hex view: begin a row at the cursor, or at an offset, so records line up after a header.
! begins rows at offset 0 again."
  (let ((b (require-hex ed))
        (arg (trim-blanks (exinv-args inv))))
    (setf (buffer-hex-origin b)
          (cond ((exinv-bang inv) 0)
                ((string= arg "") (cursor-offset ed))
                (t (or (parse-offset arg) (ex-error "Not an offset: ~A" arg))))
          (window-top ed) 0)
    (set-message ed "Rows start at offset 0x~(~X~)" (buffer-hex-origin b))))

;;; The results window: a list of offsets to jump to
;;;
;;; What the list knows about itself is a HEXLIST among the properties of the
;;; list's own buffer, so each results window has its own.

(defstruct hexlist
  target              ; the buffer the offsets are in
  (offsets #())       ; for each line: NIL, an offset, or (offset . bytes) to mark
  pane                ; the pane Enter leaves the cursor in, if it matters
  return              ; (line col top) of the window below when the list opened
  (writers #())       ; for each line of a :struct list: a function that changes its field, or NIL
  refresh)            ; a function that reads the list's lines again

(defun buffer-hexlist (b)
  "The HEXLIST of results buffer B, or NIL if B is not one."
  (and (eq (buffer-kind b) :hexlist) (buffer-property b :hexlist)))

(defun current-hexlist (ed)
  (or (buffer-hexlist (editor-buffer ed)) (vi-error "Not a list of results")))

(defun set-hexlist-lines (list offsets writers)
  "Give LIST the offset and writer of each line; the title line has neither."
  (setf (hexlist-offsets list) (coerce (cons nil offsets) 'vector)
        (hexlist-writers list) (coerce (cons nil writers) 'vector)))

(defun show-hex-results (ed title lines offsets &key pane writers refresh)
  "Show LINES under TITLE in a window above this one. OFFSETS gives each line
its offset, or (offset . bytes) to mark that many bytes. Moving in the list
shows the place in the window below; Enter goes there, in PANE if given.
WRITERS and REFRESH let :field change a line's value (see struct.lisp)."
  (let ((alt (editor-alternate-buffer ed))
        (b (make-buffer))
        (list (make-hexlist :target (editor-buffer ed) :pane pane :refresh refresh
                            ;; Where the window was, to put it back if the list is closed without choosing.
                            :return (list (cursor-line ed) (cursor-col ed) (window-top ed)))))
    (set-hexlist-lines list offsets writers)
    (setf (buffer-kind b) :hexlist
          (buffer-property b :hexlist) list)
    (set-buffer-string b (format nil "~A~{~%~A~}" title lines))
    (ensure-layout ed)
    (let ((origin (editor-current-win ed)))
      (split-window ed :stacked)
      (setf (editor-history-origin ed) origin))
    (switch-to-buffer ed b)
    (setf (editor-alternate-buffer ed) alt
          (win-fixed (editor-current-win ed)) (max 3 (min 12 (+ 2 (length lines))))
          (editor-mode ed) :normal
          (window-top ed) 0)
    (layout-windows ed)
    (set-cursor ed (if lines 1 0) 0)
    (hexlist-preview ed)
    (set-message ed "The window below follows the list; Enter goes there, ~:[/ searches~;:field VALUE changes a field~], :q closes"
                 (some #'identity writers))))

(defun hexlist-entry (ed)
  "(values offset bytes) for the line the cursor is on in the results window, or NIL."
  (let* ((offsets (hexlist-offsets (current-hexlist ed)))
         (line (cursor-line ed))
         (entry (and (< line (length offsets)) (aref offsets line))))
    (cond ((consp entry) (values (car entry) (cdr entry)))
          (entry (values entry nil)))))

(defun hexlist-preview (ed)
  "Show the current line's offset in the window the results came from, without leaving the list."
  (let* ((target (hexlist-target (current-hexlist ed)))
         (w (find (editor-history-origin ed) (other-windows ed))))
    (when (and w target (eq (win-buffer w) target) (hex-buffer-p target))
      (multiple-value-bind (off bytes) (hexlist-entry ed)
        (when off
          (multiple-value-bind (l c) (offset-pos target (min off (buffer-length target)))
            (setf (win-line w) l (win-col w) c))
          (setf (buffer-hex-highlight target) (and bytes (cons off (+ off bytes)))))))))

(defun hexlist-closing (ed)
  "The results window is being closed without a choice: the window below goes back to where it was."
  (let* ((list (current-hexlist ed))
         (target (hexlist-target list))
         (w (find (editor-history-origin ed) (other-windows ed)))
         (place (hexlist-return list)))
    (when (and w target place (eq (win-buffer w) target))
      (destructuring-bind (line col top) place
        (setf (win-line w) line (win-col w) col (win-top w) top))
      (setf (buffer-hex-highlight target) nil))
    (setf (hexlist-return list) nil)))

(defun hexlist-accept (ed)
  "Enter in the results window."
  (let* ((list (current-hexlist ed))
         (target (hexlist-target list))
         (pane (hexlist-pane list)))
    (multiple-value-bind (off bytes) (hexlist-entry ed)
      (unless off (vi-error "No offset on this line"))
      ;; A choice was made: closing the window must not put the one below back.
      (setf (hexlist-return list) nil)
      (if (rest (editor-windows ed))
          (close-window ed)
          (show-file-buffer ed target))
      (unless (eq (editor-buffer ed) target)
        (if (member target (file-buffers ed))
            (show-file-buffer ed target)
            (vi-error "That buffer is gone")))
      (set-jump-mark ed)
      (cond ((hex-buffer-p target)
             (hex-goto ed off)
             (when pane (setf (buffer-hex-pane target) pane))
             ;; The bytes stay marked until the next command.
             (setf (buffer-hex-highlight target) (and bytes (cons off (+ off bytes)))))
            (t (goto-offset ed (min off (buffer-length target))))))))

;;; Typed values

(defun split-words (text)
  (cl-ppcre:split "\\s+" (trim-blanks text)))

(defun typed-bytes (ed words)
  "The byte characters for a type and its values: u32 1 2 3, f64 1.5, hex 89 50, text hello."
  (declare (ignorable ed))
  (let* ((kind (string-downcase (or (first words) (ex-error "A type is needed: u8 ... f64, hex or text"))))
         (rest (rest words)))
    (unless rest (ex-error "A value is needed after ~A" kind))
    (cond ((string= kind "hex")
           (or (parse-hex-digits (format nil "~{~A~}" rest))
               (ex-error "Pairs of hex digits are needed")))
          ((string= kind "text")
           (parse-text-pattern (format nil "~{~A~^ ~}" rest)))
          (t
           (multiple-value-bind (type big) (parse-value-type kind (option :bigendian))
             (unless type (ex-error "Unknown type ~A: use u8 i8 u16 i16 u32 i32 u64 i64 f16 f32 f64 (le or be may follow), hex or text" kind))
             (bytes-to-chars
              (apply #'concatenate '(vector (unsigned-byte 8))
                     (mapcar (lambda (v) (encode-value type v big)) rest))))))))

(defex "poke" (:args "type value ..." :range :none) (ed inv)
  "Hex view: write values at the cursor, over the bytes there.
A type and its values: u8 to u64 and i8 to i64, f16 f32 f64, each with le or
be after it for the byte order (else 'bigendian' decides); hex and hex digits;
text and characters. :poke u32 1234, :poke f64be 3.14, :poke hex de ad."
  (let* ((b (require-hex ed))
         (chars (typed-bytes ed (split-words (exinv-args inv))))
         (off (cursor-offset ed)))
    (declare (ignorable b))
    (hex-overwrite ed off chars)
    (hex-goto ed off)
    (set-message ed "~D byte~:P written at 0x~(~X~)" (length chars) off)))

(defex "find" (:abbrev "fin" :args "type value ..." :range :none :bang t) (ed inv)
  "Hex view: search forward for the bytes of a value, written as for :poke; ! searches backward."
  (let* ((b (require-hex ed))
         (pattern (typed-bytes ed (split-words (exinv-args inv))))
         (forward (not (exinv-bang inv))))
    (setf (buffer-hex-search b) (cons pattern forward))
    (hex-find ed pattern forward)))

(defex "fill" (:args "hexbytes" :range :none) (ed inv)
  "Hex view: fill the selection with a pattern of bytes, repeated: :fill 00ff."
  (let ((b (require-hex ed))
        (pattern (or (parse-hex-digits (exinv-args inv))
                     (ex-error "Usage: fill HEXBYTES, over a selection (v)"))))
    (declare (ignorable b))
    (multiple-value-bind (s e selected) (hex-ex-range ed)
      (unless selected (ex-error "Select the bytes to fill first (v)"))
      (let ((chars (make-string (- e s))))
        (dotimes (i (length chars))
          (setf (schar chars i) (char pattern (mod i (length pattern)))))
        (hex-replace-bytes ed s e chars)
        (hex-goto ed s)
        (set-message ed "~D byte~:P filled" (- e s))))))

;;; Checksums

(defex "sum" (:range :none) (ed inv)
  "Hex view: show the CRC32, MD5 and SHA-256 of the selection, or of the whole buffer."
  (let ((b (require-hex ed)))
    (multiple-value-bind (s e selected) (hex-ex-range ed)
      (let ((crc #xFFFFFFFF) (md5 (make-digest :md5)) (sha (make-digest :sha256)))
        (map-buffer-octets b s e (lambda (octets)
                                   (setf crc (crc32-update crc octets))
                                   (digest-update md5 octets)
                                   (digest-update sha octets)))
        (show-lines ed (list (format nil "~:[whole buffer~;selection~], ~D byte~:P" selected (- e s))
                             (format nil "crc32   ~(~8,'0x~)" (logxor crc #xFFFFFFFF))
                             (format nil "md5     ~A" (digest-hex md5))
                             (format nil "sha256  ~A" (digest-hex sha))))))))

;;; Strings
;;;
;;; :strings reads the bytes once through several scanners, one for each
;;; encoding asked for. A scanner is a closure fed (byte offset) for every byte
;;; and then (NIL end) once; it calls EMIT with (start bytes chars kind text
;;; terminated) for each run of MIN-LENGTH characters or more.

(defparameter *max-string-results* 100000)
(defparameter +string-text-limit+ 400 "Characters of a string kept for the list.")

(defun make-utf8-scanner (min-length utf8 emit)
  "Runs of printable ASCII and, with UTF8, of well-formed multi-byte characters."
  (let ((run (make-string-output-stream)) (start 0) (end 0) (chars 0) (wide nil)
        (need 0) (pending '()) (pending-start 0))
    (declare (type fixnum start end chars need pending-start min-length)
             (optimize speed))
    (labels ((finish (terminator)
               (when (>= chars min-length)
                 (funcall emit start (- end start) chars (if wide :utf8 :ascii)
                          (get-output-stream-string run) (eql terminator 0)))
               (get-output-stream-string run)
               (setf chars 0 wide nil))
             (add (ch from to)
               (when (zerop chars) (setf start from))
               (when (< chars +string-text-limit+) (write-char ch run))
               (incf chars)
               (setf end to)))
      (lambda (byte offset)
        (declare (type (or null (unsigned-byte 8)) byte) (type fixnum offset))
        (block feed
          (when (null byte) (return-from feed (finish nil)))
          ;; Most bytes of a binary are neither text nor the end of any.
          (when (and (zerop chars) (zerop need)
                     (not (<= #x20 byte #x7E)) (not (and utf8 (<= #xC2 byte #xF4))))
            (return-from feed))
          (when (plusp need)
            (cond ((= (logand byte #xC0) #x80)
                   (push byte pending)
                   (when (zerop (decf need))
                     (multiple-value-bind (s raw)
                         (decode-octets (coerce (reverse pending) '(simple-array (unsigned-byte 8) (*))))
                       (if (and (not raw) (= (length s) 1) (>= (char-code (char s 0)) #xA0))
                           (progn (add (char s 0) pending-start (1+ offset)) (setf wide t))
                           (finish byte)))
                     (setf pending '()))
                   (return-from feed))
                  (t (finish byte)
                     (setf need 0 pending '()))))
          (cond ((<= #x20 byte #x7E) (add (code-char byte) offset (1+ offset)))
                ((and utf8 (<= #xC2 byte #xF4))
                 (setf pending (list byte) pending-start offset
                       need (cond ((< byte #xE0) 1) ((< byte #xF0) 2) (t 3))))
                (t (finish byte))))))))

(declaim (inline utf16-unit-char-p))
(defun utf16-unit-char-p (byte)
  (declare (type (unsigned-byte 8) byte))
  (or (<= #x20 byte #x7E) (>= byte #xA0)))

(defun make-utf16-scanner (min-length big-endian emit)
  "Runs of UTF-16 code units below U+0100: a character byte paired with a zero byte."
  (let ((run (make-string-output-stream)) (start 0) (end 0) (chars 0)
        (in-run nil) (held nil) (previous nil) (previous-offset 0))
    (declare (type fixnum start end chars previous-offset min-length)
             (type (or null (unsigned-byte 8)) held previous)
             (optimize speed))
    (labels ((finish (terminated)
               (when (>= chars min-length)
                 (funcall emit start (- end start) chars (if big-endian :utf16be :utf16le)
                          (get-output-stream-string run) terminated))
               (get-output-stream-string run)
               (setf chars 0 in-run nil held nil))
             (add (byte to)
               (when (< chars +string-text-limit+) (write-char (code-char byte) run))
               (incf chars)
               (setf end to))
             ;; The first and second byte of a unit, by byte order.
             (first-ok (byte)
               (declare (type (unsigned-byte 8) byte))
               (if big-endian (zerop byte) (utf16-unit-char-p byte)))
             (second-ok (byte)
               (declare (type (unsigned-byte 8) byte))
               (if big-endian (utf16-unit-char-p byte) (zerop byte))))
      (declare (inline first-ok second-ok))
      (lambda (byte offset)
        (declare (type (or null (unsigned-byte 8)) byte) (type fixnum offset))
        (block feed
          (when (null byte) (return-from feed (finish nil)))
          (when in-run
            (cond ((null held)
                   (when (first-ok byte)
                     (setf held byte)
                     (return-from feed))
                   (finish (zerop byte)))
                  ((second-ok byte)
                   (add (if big-endian byte held) (1+ offset))
                   (setf held nil)
                   (return-from feed))
                  (t (finish (and big-endian (zerop byte))))))
          ;; Not in a run: any two neighbouring bytes may begin one.
          (if (and previous (first-ok previous) (second-ok byte))
              (let ((unit (if big-endian byte previous)))
                (setf in-run t start previous-offset previous nil)
                (add unit (1+ offset)))
              (setf previous byte previous-offset offset)))))))

(defun parse-strings-arguments (text)
  "(values min-length kinds scanner terminated-only) from the arguments of :strings."
  (let* ((slash (position #\/ text))
         (pattern (and slash
                       (let ((close (position #\/ text :start (1+ slash) :from-end t)))
                         (subseq text (1+ slash) (if (and close (> close slash)) close (length text))))))
         (min-length 4) (kinds '()) (terminated nil))
    (dolist (word (split-words (subseq text 0 (or slash (length text)))))
      (let ((w (string-downcase word)))
        (cond ((string= w ""))
              ((every #'digit-char-p w) (setf min-length (max 1 (parse-integer w))))
              ((string= w "ascii") (push :ascii kinds))
              ((string= w "utf8") (push :utf8 kinds))
              ((member w '("utf16" "utf16le") :test #'string=) (push :utf16le kinds))
              ((string= w "utf16be") (push :utf16be kinds))
              ((string= w "all") (setf kinds (list :ascii :utf8 :utf16le :utf16be)))
              ((string= w "z") (setf terminated t))
              (t (ex-error "Usage: strings [minlen] [ascii utf8 utf16 utf16be all] [z] [/pattern/]")))))
    (values min-length
            (or kinds (list :ascii :utf8 :utf16le))
            (and pattern (string/= pattern "")
                 (handler-case
                     (cl-ppcre:create-scanner pattern
                                              :case-insensitive-mode (notany #'upper-case-p pattern))
                   (error () (ex-error "Bad pattern: ~A" pattern))))
            terminated)))

(defun drop-shadowed-utf16 (found)
  "FOUND without the UTF-16 strings that another UTF-16 string covers. The
bytes of a string in one byte order also read, one byte along, as nearly the
same string in the other order; the longer reading is kept, and little-endian
when they are equally long."
  (let ((wide (remove-if-not (lambda (f) (member (fourth f) '(:utf16le :utf16be))) found)))
    (flet ((covered-by-p (f g)
             (let ((overlap (- (min (+ (first f) (second f)) (+ (first g) (second g)))
                               (max (first f) (first g)))))
               (and (not (eq f g))
                    (>= overlap (- (second f) 2))
                    (or (> (third g) (third f))
                        (and (= (third g) (third f))
                             (eq (fourth g) :utf16le) (eq (fourth f) :utf16be)))))))
      (remove-if (lambda (f)
                   (and (member (fourth f) '(:utf16le :utf16be))
                        (some (lambda (g) (covered-by-p f g)) wide)))
                 found))))

(defex "strings" (:abbrev "stri" :args "[minlen] [encodings] [z] [/re/]" :range :none :bar nil) (ed inv)
  "Hex view: list the strings in the selection or the buffer, with offset, encoding and length.
ASCII, UTF-8 and little-endian UTF-16 unless encodings are named (ascii utf8
utf16 utf16be all). A number is the shortest length to list, z keeps only
strings that a zero byte follows, and /pattern/ those that match. The window
below shows the string under the cursor in place; Enter goes to it."
  (let ((b (require-hex ed)) (found '()) (total 0))
    (multiple-value-bind (min-length kinds pattern terminated-only)
        (parse-strings-arguments (exinv-args inv))
      (multiple-value-bind (s e) (hex-ex-range ed)
        (let* ((emit (lambda (start bytes chars kind text terminated)
                       (when (and (member kind kinds)
                                  (or terminated (not terminated-only))
                                  (or (null pattern) (cl-ppcre:scan pattern text)))
                         (incf total)
                         (when (<= total *max-string-results*)
                           (push (list start bytes chars kind text) found)))))
               (scanners (append
                          (when (or (member :ascii kinds) (member :utf8 kinds))
                            (list (make-utf8-scanner min-length (and (member :utf8 kinds) t) emit)))
                          (when (member :utf16le kinds) (list (make-utf16-scanner min-length nil emit)))
                          (when (member :utf16be kinds) (list (make-utf16-scanner min-length t emit))))))
          (loop for pos from s below e by 65536
                do (let ((chunk (buffer-substring b pos (min e (+ pos 65536)))))
                     (declare (type (simple-array character (*)) chunk))
                     (loop for ch across chunk
                           for o of-type fixnum from pos
                           do (let ((byte (char-byte ch)))
                                (dolist (scanner scanners)
                                  (funcall (the function scanner) byte o))))))
          (dolist (scanner scanners) (funcall scanner nil e)))))
    (setf found (sort (drop-shadowed-utf16 found) #'< :key #'first))
    (unless found (ex-error "No strings found"))
    (show-hex-results
     ed
     (format nil "~D string~:P~:[~; (the first ~D found are listed)~]: offset, encoding, characters, text"
             (length found) (> total *max-string-results*) *max-string-results*)
     (loop for (start nil chars kind text) in found
           collect (format nil "0x~(~8,'0X~)  ~(~7A~) ~5D  ~A~:[~;...~]" start kind chars
                           (subseq text 0 (min 120 (length text))) (> chars 120)))
     (loop for (start bytes) in found collect (cons start bytes))
     :pane :text)))

;;; Export and import

(defun xxd-lines (octets base)
  "OCTETS as lines of an xxd dump whose first offset is BASE."
  (loop for pos from 0 below (length octets) by 16
        collect (let ((row (subseq octets pos (min (length octets) (+ pos 16)))))
                  (format nil "~(~8,'0x~): ~A ~A" (+ base pos)
                          (with-output-to-string (out)
                            (dotimes (i 16)
                              (if (< i (length row))
                                  (format out "~(~2,'0x~)" (aref row i))
                                  (write-string "  " out))
                              (when (oddp i) (write-char #\Space out))))
                          (map 'string (lambda (byte) (if (<= 32 byte 126) (code-char byte) #\.)) row)))))

(defun parse-xxd-line (line)
  "The octets on one line of an xxd dump, as a list."
  (let* ((colon (position #\: line))
         (body (if colon (subseq line (1+ colon)) line))
         ;; The hex part ends at the two spaces before the text column.
         (end (or (search "  " body :start2 (min 1 (length body))) (length body)))
         (digits (remove #\Space (subseq body 0 end))))
    (when (and (evenp (length digits)) (every (lambda (ch) (digit-char-p ch 16)) digits))
      (loop for i from 0 below (length digits) by 2
            collect (parse-integer digits :start i :end (+ i 2) :radix 16)))))

(defex "yankas" (:complete '("c" "hex" "base64" "xxd") :abbrev "yanka" :args "c | hex | base64 | xxd" :range :none) (ed inv)
  "Hex view: copy the selection or the buffer into a register as text: c, hex, base64 or xxd."
  (let* ((b (require-hex ed))
         (format (string-downcase (trim-blanks (exinv-args inv)))))
    (multiple-value-bind (s e) (hex-ex-range ed)
      (when (> (- e s) (* 16 1024 1024)) (ex-error "More than 16 MB: select less"))
      (let* ((octets (chars-to-bytes (buffer-substring b s e)))
             (text (cond ((string= format "c")
                          (format nil "unsigned char data[~D] = {~%~{  ~A~^,~%~}~%};~%" (length octets)
                                  (loop for pos from 0 below (length octets) by 12
                                        collect (format nil "~{0x~(~2,'0x~)~^, ~}"
                                                        (coerce (subseq octets pos (min (length octets) (+ pos 12)))
                                                                'list)))))
                         ((string= format "hex")
                          (format nil "~{~(~2,'0x~)~^ ~}" (coerce octets 'list)))
                         ((string= format "base64") (base64-encode octets))
                         ((string= format "xxd") (format nil "~{~A~%~}" (xxd-lines octets s)))
                         (t (ex-error "Usage: yankas c | hex | base64 | xxd")))))
        (register-store ed nil text nil)
        (when (editor-clipboard-fn ed) (funcall (editor-clipboard-fn ed) text))
        (set-message ed "~D byte~:P yanked as ~A" (length octets) format)))))

(defex "pastehex" (:abbrev "pasteh" :range :none :bang t) (ed inv)
  "Hex view: insert the bytes that the hex digits in a register spell; ! writes over bytes instead."
  (let* ((b (require-hex ed))
         (r (or (register-get ed nil) (ex-error "Nothing to paste")))
         (chars (or (parse-hex-digits (reg-text r))
                    (ex-error "The register does not hold pairs of hex digits")))
         (off (cursor-offset ed)))
    (declare (ignorable b))
    (if (exinv-bang inv)
        (hex-overwrite ed off chars)
        (hex-replace-bytes ed off off chars))
    (hex-goto ed off)
    (set-message ed "~D byte~:P ~:[inserted~;written~]" (length chars) (exinv-bang inv))))

(defun write-octets-plainly (path octets)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede :if-does-not-exist :create)
    (write-sequence octets out)))

(defun hex-write-selection (ed name)
  "Write the selected bytes to the file NAME."
  (let ((b (editor-buffer ed)))
    (destructuring-bind (s . e) *hex-selection*
      (with-open-file (out (ex-pathname ed name) :direction :output :element-type '(unsigned-byte 8)
                                                 :if-exists :supersede :if-does-not-exist :create)
        (map-buffer-octets b s e (lambda (octets) (write-sequence octets out))))
      (set-message ed "\"~A\" ~D byte~:P written" name (- e s)))))

(defex "xxdwrite" (:complete :file :abbrev "xxdw" :args "file" :range :none) (ed inv)
  "Hex view: write the selection or the buffer to a file as an xxd dump."
  (let ((b (require-hex ed))
        (name (or (file-arg ed (exinv-args inv)) (ex-error "No file name"))))
    (multiple-value-bind (s e) (hex-ex-range ed)
      (with-open-file (out (ex-pathname ed name) :direction :output :if-exists :supersede
                                                 :if-does-not-exist :create)
        (loop for pos from s below e by 65536
              do (dolist (line (xxd-lines (chars-to-bytes (buffer-substring b pos (min e (+ pos 65536)))) pos))
                   (write-line line out))))
      (set-message ed "\"~A\" ~D byte~:P written as an xxd dump" name (- e s)))))

(defex "xxdread" (:complete :file :abbrev "xxdr" :args "file" :range :none) (ed inv)
  "Hex view: insert the bytes of an xxd dump, read from a file, at the cursor."
  (let* ((b (require-hex ed))
         (name (or (file-arg ed (exinv-args inv)) (ex-error "No file name")))
         (text (handler-case (decode-text (read-file-octets (ex-pathname ed name)))
                 (error (e) (ex-error "~A: ~A" name e))))
         (octets (loop for line in (split-lines text) append (parse-xxd-line line)))
         (off (cursor-offset ed)))
    (declare (ignorable b))
    (unless octets (ex-error "No xxd dump in ~A" name))
    (hex-replace-bytes ed off off (bytes-to-chars (coerce octets '(vector (unsigned-byte 8)))))
    (hex-goto ed off)
    (set-message ed "~D byte~:P inserted from ~A" (length octets) name)))
