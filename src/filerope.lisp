;;;; filerope.lisp — reading large files lazily
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A file of *LAZY-FILE-BYTES* or more is not decoded into memory. Opening it
;;;; makes one pass that copies it to a private file in the swap directory and
;;;; notes, for each chunk of about 32 KB, how many characters and newlines it
;;;; holds. The buffer's rope is then built from file leaves naming those
;;;; chunks; a chunk is decoded when its text is needed and a few decoded
;;;; chunks are kept. Editing splits the file leaf it touches, so memory grows
;;;; with what was changed, not with the size of the file.
;;;;
;;;; The private copy (created readable by the user only, in the swap
;;;; directory) is what makes this safe: nothing else writes to it, so
;;;; the byte offsets stay true while the original is rewritten by :w or by
;;;; another program. It also lets a swap file record only the changed pieces.
;;;;
;;;; Chunks end between characters and never between a CR and its LF. For a
;;;; file with CRLF line endings the source is marked CRLF: decoding drops the
;;;; CRs, and each newline of the text stands for two bytes of the file.

(in-package #:lvi)

(defparameter +file-chunk-bytes+ 32768)
(defparameter *leaf-cache-max* 128 "Decoded chunks kept; all are dropped when it fills.")

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; Sources

(defstruct (file-source (:constructor %make-file-source (path stream crlf)))
  path                ; native namestring of the private copy
  stream
  (crlf nil)          ; true if a newline of the text is CR LF in the file
  (bytes nil)         ; true if each byte is one character (a hex view), not UTF-8
  (out nil)           ; for a scratch file: the stream that appends to it
  (size 0)            ; and how many bytes it holds
  (twin-of nil))      ; the source whose file this one reads in the other way

(defun open-file-source (path &key crlf bytes)
  (let* ((stream (open (uiop:parse-native-namestring path) :element-type '(unsigned-byte 8)))
         (source (%make-file-source path stream crlf)))
    (setf (file-source-bytes source) bytes)
    (sb-ext:finalize source (lambda () (ignore-errors (close stream))) :dont-save t)
    source))

(defun close-file-source (source &key delete)
  (ignore-errors (close (file-source-stream source)))
  (when (file-source-out source) (ignore-errors (close (file-source-out source) :abort t)))
  (when delete
    (ignore-errors (delete-file (uiop:parse-native-namestring (file-source-path source))))))

(defun read-source-octets (source start bytes)
  (let ((stream (file-source-stream source))
        (out (make-array bytes :element-type '(unsigned-byte 8))))
    (check-interrupt)
    ;; What was just appended to a scratch file must be on disk to be read.
    (let ((writer (or (file-source-out source)
                      (and (file-source-twin-of source)
                           (file-source-out (file-source-twin-of source))))))
      (when writer (finish-output writer)))
    (file-position stream start)
    (unless (= bytes (read-sequence out stream))
      (error "~A is shorter than expected" (file-source-path source)))
    out))

;;; Decoding

(defun count-crlf (s)
  "Number of newlines in S that follow a carriage return."
  (declare (type text s) (optimize speed))
  (let ((n 0))
    (declare (type fixnum n))
    (loop for i of-type fixnum from 1 below (length s)
          when (and (char= (schar s i) #\Newline) (char= (schar s (1- i)) #\Return))
            do (incf n))
    n))

(defun strip-crlf (s)
  "S without the carriage returns that precede newlines."
  (declare (type text s) (optimize speed))
  (let* ((n (length s))
         (out (make-string n))
         (j 0))
    (declare (type fixnum n j))
    (dotimes (i n)
      (let ((ch (schar s i)))
        (unless (and (char= ch #\Return) (< (1+ i) n) (char= (schar s (1+ i)) #\Newline))
          (setf (schar out j) ch)
          (incf j))))
    (if (= j n) out (subseq out 0 j))))

(defun decode-file-range (source start bytes)
  (let ((octets (read-source-octets source start bytes)))
    (if (file-source-bytes source)
        (bytes-to-chars octets)
        (let ((s (decode-octets octets)))
          (if (file-source-crlf source) (strip-crlf s) s)))))

(defun encoded-length (s start end crlf)
  "Bytes that characters [START,END) of S take in a file."
  (declare (type text s) (type fixnum start end) (optimize speed))
  (let ((n 0))
    (declare (type fixnum n))
    (loop for i of-type fixnum from start below end
          do (let ((code (char-code (schar s i))))
               (incf n (cond ((= code 10) (if crlf 2 1))
                             ((< code #x80) 1)
                             ((<= #xDC80 code #xDCFF) 1)
                             ((< code #x800) 2)
                             ((< code #x10000) 3)
                             (t 4)))))
    n))

;;; The text of a file leaf

(defvar *leaf-cache* (make-hash-table :test 'eq))
(defvar *hot-leaf* nil)
(defvar *hot-text* nil)

(defun file-leaf-text (leaf)
  (if (eq leaf *hot-leaf*)
      *hot-text*
      (let ((s (or (gethash leaf *leaf-cache*)
                   (progn
                     ;; Every pass over a large file comes through here.
                     (check-interrupt)
                     (when (>= (hash-table-count *leaf-cache*) *leaf-cache-max*)
                       (clrhash *leaf-cache*))
                     (setf (gethash leaf *leaf-cache*)
                           (decode-file-range (%leaf-source leaf) (%leaf-start leaf)
                                              (%leaf-bytes leaf)))))))
        (setf *hot-leaf* leaf *hot-text* s)
        s)))

(defparameter +min-file-piece+ 256 "A shorter piece of a split file leaf is kept in memory.")

(defun split-file-leaf (leaf k)
  "The two halves of file LEAF around character K, as ropes. A small leaf comes
into memory. A large one is cut into file leaves of +LEAF-MAX+ characters, with
only the piece around K in memory, so that later edits nearby each decode a
small piece instead of the whole chunk again."
  (let* ((s (leaf-text leaf))
         (chars (rope-chars leaf)))
    (if (<= chars +leaf-max+)
        (values (make-leaf (subseq s 0 k)) (make-leaf (subseq s k)))
        (let* ((source (%leaf-source leaf))
               (crlf (file-source-crlf source))
               (at (%leaf-start leaf))
               (left (make-array 8 :adjustable t :fill-pointer 0))
               (right (make-array 8 :adjustable t :fill-pointer 0)))
          (loop for cs from 0 below chars by +leaf-max+
                do (let* ((ce (min chars (+ cs +leaf-max+)))
                          (bytes (encoded-length s cs ce crlf)))
                     (flet ((piece ()
                              (if (< (- ce cs) +min-file-piece+)
                                  (make-leaf (subseq s cs ce))
                                  (%make-file-leaf source at bytes (- ce cs)
                                                   (count-newlines s cs ce)))))
                       (cond ((<= ce k) (vector-push-extend (piece) left))
                             ((>= cs k) (vector-push-extend (piece) right))
                             (t (vector-push-extend (make-leaf (subseq s cs k)) left)
                                (vector-push-extend (make-leaf (subseq s k ce)) right))))
                     (incf at bytes)))
          (values (leaves-to-rope left) (leaves-to-rope right))))))

(defun rope-file-backed-p (r)
  (cond ((branch-p r) (or (rope-file-backed-p (branch-left r)) (rope-file-backed-p (branch-right r))))
        (t (file-leaf-p r))))

;;; Opening a file

(defun chunk-end (buf pos fill)
  "Where the chunk starting at POS ends: about +FILE-CHUNK-BYTES+ on, moved
past the rest of a character and past the LF of a CR LF."
  (declare (type octets buf) (type fixnum pos fill))
  (let ((e (min fill (+ pos +file-chunk-bytes+))))
    (loop repeat 3
          while (and (< e fill) (= (logand (aref buf e) #xC0) #x80))
          do (incf e))
    (when (and (< e fill) (= (aref buf (1- e)) 13) (= (aref buf e) 10))
      (incf e))
    e))

(defun scan-and-copy-file (path copy-path)
  "Copy PATH to COPY-PATH, describing it chunk by chunk. Returns a list of
(start bytes chars newlines crlfs) and whether the file had invalid UTF-8,
had NULs, and its last byte. With no COPY-PATH the file is only described."
  (let* ((buf (make-array (* 16 +file-chunk-bytes+) :element-type '(unsigned-byte 8)))
         (size (length buf))
         (fill 0) (pos 0) (base 0) (eof nil)
         (chunks '()) (raw nil) (nul nil) (last-byte nil))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((out (and copy-path (open-private-output copy-path))))
       (unwind-protect
        (loop
          (check-interrupt)
          ;; Move what is left to the front and fill the rest of the block.
          (unless eof
            (loop for i from pos below fill
                  for j from 0
                  do (setf (aref buf j) (aref buf i)))
            (incf base pos)
            (setf fill (- fill pos) pos 0)
            (let ((n (read-sequence buf in :start fill)))
              (when out (write-sequence buf out :start fill :end n))
              (when (< n size) (setf eof t))
              (when (plusp n) (setf last-byte (aref buf (1- n))))
              (setf fill n)))
          (loop while (if eof (< pos fill) (>= (- fill pos) (+ +file-chunk-bytes+ 8)))
                do (let ((end (chunk-end buf pos fill)))
                     (multiple-value-bind (s chunk-raw) (decode-octets (subseq buf pos end))
                       (when chunk-raw (setf raw t))
                       (when (find (code-char 0) s) (setf nul t))
                       (push (list (+ base pos) (- end pos) (length s)
                                   (count-newlines s 0 (length s)) (count-crlf s))
                             chunks))
                     (setf pos end)))
          (when (and eof (= pos fill)) (return)))
         (when out (close out)))))
    (values (nreverse chunks) raw nul last-byte)))

(defun chunks-to-rope (chunks source final-newline)
  "The rope of file leaves for CHUNKS. The file's final newline is left out."
  (let ((crlf (file-source-crlf source))
        (leaves (make-array (length chunks) :fill-pointer 0))
        (last (first (last chunks))))
    (dolist (c chunks)
      (destructuring-bind (start bytes chars lines crlfs) c
        (when crlf (decf chars crlfs))
        (when (and final-newline (eq c last))
          (decf bytes (if crlf 2 1))
          (decf chars)
          (decf lines))
        (when (plusp chars)
          (vector-push (%make-file-leaf source start bytes chars lines) leaves))))
    (leaves-to-rope leaves)))

(defvar *source-counter* 0)

(defun private-copy-path (b)
  (format nil "~A~A.~D-~D.base" (ensure-swap-directory) (swap-base-name b)
          (sb-posix:getpid) (incf *source-counter*)))

(defun sweep-orphan-copies ()
  "Delete private copies left by editors that died, unless a swap file for the
same file is still there to be recovered with them."
  (ignore-errors
   (dolist (f (uiop:directory-files (uiop:parse-native-namestring (swap-directory))))
     (let ((name (uiop:native-namestring f)))
       (multiple-value-bind (match regs)
           (cl-ppcre:scan-to-strings "^(.*)\\.(\\d+)-\\d+\\.base$" name)
         (when (and match
                    (not (pid-alive-p (parse-integer (aref regs 1))))
                    (notany (lambda (c) (native-probe (format nil "~A.sw~C" (aref regs 0) c)))
                            "ponmlkjihgfedcba"))
           (ignore-errors (delete-file f))))))))

(defun copy-file-in-chunks (path copy-path)
  "Copy PATH to COPY-PATH, describing it in chunks of bytes: a list of (start
bytes chars newlines crlfs) in which each byte is one character."
  (let ((buf (make-array +file-chunk-bytes+ :element-type '(unsigned-byte 8)))
        (pos 0) (chunks '()))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (with-private-output (out copy-path)
        (loop
          (check-interrupt)
          (let ((n (read-sequence buf in)))
            (when (zerop n) (return))
            (write-sequence buf out :end n)
            (push (list pos n n (count 10 buf :end n) 0) chunks)
            (incf pos n)))))
    (nreverse chunks)))

(defun load-file-lazily (b path &key bytes)
  "Give B a rope of file leaves over a private copy of PATH. Returns the
number of lines and characters and whether the file is binary. With BYTES
the buffer is a hex view: one character for each byte."
  (sweep-orphan-copies)
  (when bytes
    (let ((copy (private-copy-path b)))
      (handler-bind ((error (lambda (e) (declare (ignore e))
                              (ignore-errors (delete-file (uiop:parse-native-namestring copy))))))
        (let* ((chunks (copy-file-in-chunks path copy))
               (source (open-file-source copy :bytes t)))
          (set-buffer-rope b (chunks-to-rope chunks source nil))
          (set-byte-mode-flags b)
          (setf (buffer-sources b) (list source)
                (buffer-mtime b) (file-mtime path))
          (return-from load-file-lazily
            (values (line-count b) (reduce #'+ chunks :key #'third) t))))))
  (let ((copy (private-copy-path b)))
    (handler-bind ((error (lambda (e) (declare (ignore e))
                            (ignore-errors (delete-file (uiop:parse-native-namestring copy))))))
      (multiple-value-bind (chunks raw nul last-byte) (scan-and-copy-file path copy)
        (multiple-value-bind (text source binary crlf final-newline)
            (text-rope-over-copy copy chunks raw nul last-byte)
          (set-buffer-rope b text)
          (setf (buffer-sources b) (list source)
                (buffer-binary b) binary
                (buffer-line-ending b) (if crlf :crlf :lf)
                (buffer-missing-eol b) (not final-newline)
                (buffer-mtime b) (file-mtime path))
          (values (line-count b) (reduce #'+ chunks :key #'third) raw))))))

(defun text-rope-over-copy (copy chunks raw nul last-byte)
  "The text rope for a private COPY that SCAN-AND-COPY-FILE described. Returns
it with its source, and whether the file is binary, has CRLF line endings, and
ends with a newline."
  (let* ((binary (and (or raw nul) t))
         (newlines (reduce #'+ chunks :key #'fourth))
         (crlf (and (not binary) (plusp newlines)
                    (= newlines (reduce #'+ chunks :key #'fifth))))
         (final-newline (eql last-byte 10))
         (source (open-file-source copy :crlf crlf)))
    (values (chunks-to-rope chunks source final-newline) source binary crlf final-newline)))

(defun release-buffer-sources (b)
  "Close and delete the private copies behind B. Its text is unusable afterwards."
  (dolist (source (buffer-sources b))
    (close-file-source source :delete t))
  (setf (buffer-sources b) '())
  (clrhash *leaf-cache*)
  (setf *hot-leaf* nil *hot-text* nil))

;;; Writing

(defun encode-text-for-file (s crlf)
  (encode-string
   (if (and crlf (find #\Newline s))
       (with-output-to-string (out)
         (loop for ch across s
               do (when (char= ch #\Newline) (write-char #\Return out))
                  (write-char ch out)))
       s)))

(defun write-rope-octets (r out crlf)
  "Write rope R to the octet stream OUT as file bytes: file leaves are copied
straight from their source, the rest is encoded. Returns the number of bytes."
  (let ((total 0))
    (map-rope-leaves
     (lambda (leaf)
       (let ((octets (if (and (file-leaf-p leaf)
                              (eq (and (file-source-crlf (%leaf-source leaf)) t) (and crlf t)))
                         (read-source-octets (%leaf-source leaf) (%leaf-start leaf) (%leaf-bytes leaf))
                         (encode-text-for-file (leaf-text leaf) crlf))))
         (write-sequence octets out)
         (incf total (length octets))))
     r)
    total))

;;; The scratch file
;;;
;;; Text that edits bring into memory would otherwise stay there, and a change
;;; to every line of a large file would hold the whole file. So once a buffer
;;; holds more than *SPILL-CHARS* characters in memory, they are appended to a
;;; scratch file in the swap directory and their leaves replaced by file leaves
;;; over it. Every rope the buffer keeps (the text, the saved text, each undo
;;; and redo step) is rewritten together, so shared pieces are written once and
;;; stay shared, and undo history costs disk space, not memory.

(defparameter *spill-chars* (* 16 1024 1024)
  "A file buffer holding more characters than this in memory moves them to its scratch file.")

(defparameter +spill-piece-chars+ 32768 "Longest run of text written as one file leaf.")

(defun buffer-scratch (b)
  "B's scratch file source, created on first use."
  (or (find-if (lambda (source)
                 (and (file-source-out source)
                      (eq (file-source-bytes source) (and (buffer-hex b) t))))
               (buffer-sources b))
      (let* ((path (private-copy-path b))
             (out (open-private-output path))
             ;; A hex view's text is bytes, and is written and read back as bytes.
             (source (open-file-source path :bytes (and (buffer-hex b) t))))
        (setf (file-source-out source) out)
        (sb-ext:finalize source (lambda () (ignore-errors (close out :abort t))) :dont-save t)
        (setf (buffer-sources b) (append (buffer-sources b) (list source)))
        source)))

(defun spill-text (s lines source)
  "Append string S to the scratch SOURCE and return a file leaf for it, or NIL
if S would not read back as itself (lone surrogates, or raw bytes that happen
to join into a character)."
  (let ((octets (encode-string s)))
    (when (string= s (if (file-source-bytes source) (bytes-to-chars octets) (decode-octets octets)))
      (let ((start (file-source-size source)))
        (write-sequence octets (file-source-out source))
        (incf (file-source-size source) (length octets))
        (%make-file-leaf source start (length octets) (length s) lines)))))

(defun spill-rope (r source memo)
  "R with its in-memory text moved to SOURCE. MEMO maps nodes already rewritten
to their replacements, so ropes that share structure still do afterwards."
  (cond ((zerop (rope-mem r)) r)
        ((gethash r memo))
        (t
         (setf (gethash r memo)
               (or
                ;; A subtree entirely in memory becomes one file leaf, if it is not too long.
                (and (= (rope-mem r) (rope-chars r))
                     (<= (rope-chars r) +spill-piece-chars+)
                     (spill-text (rope-substring r 0 (rope-chars r)) (rope-lines r) source))
                (if (leaf-p r)
                    r
                    (let ((left (spill-rope (branch-left r) source memo))
                          (right (spill-rope (branch-right r) source memo)))
                      (if (and (eq left (branch-left r)) (eq right (branch-right r)))
                          r
                          (rope-concat left right)))))))))

(defun spill-buffer (b)
  "Move B's in-memory text, and that of its undo history, to its scratch file."
  (without-interruption (spill-buffer-1 b)))

(defun spill-buffer-1 (b)
  (let* ((source (buffer-scratch b))
         (memo (make-hash-table :test 'eq)))
    (labels ((rewrite (r) (and r (spill-rope r source memo)))
             (rewrite-entry (entry)
               ;; A step made in the other view holds other text (bytes, or
               ;; characters) than this scratch file takes: it stays as it is.
               (if (or (null (fourth entry))
                       (eq (first (fourth entry)) (first (buffer-view-tag b))))
                   (cons (rewrite (first entry)) (rest entry))
                   entry)))
      (let ((text (rewrite (buffer-text b)))
            (saved (rewrite (buffer-saved-text b)))
            (swap-root (rewrite (buffer-swap-root b)))
            (seen-root (rewrite (buffer-seen-root b)))
            (undo (mapcar #'rewrite-entry (buffer-undo-list b)))
            (redo (mapcar #'rewrite-entry (buffer-redo-list b))))
        (finish-output (file-source-out source))
        (setf (buffer-text b) text
              (buffer-saved-text b) saved
              (buffer-swap-root b) swap-root
              (buffer-seen-root b) seen-root
              (buffer-undo-list b) undo
              (buffer-redo-list b) redo
              ;; The undo tree is made again from the lists when it is next wanted.
              (buffer-undo-nodes b) '()
              ;; These remember ropes that are no longer the buffer's.
              (buffer-syntax-cache b) nil
              (slot-value b 'cache-root) nil)))))

(defun maybe-spill-buffer (b)
  "Called after every edit."
  (when (and (> (rope-mem (buffer-text b)) *spill-chars*)
             (eq (buffer-kind b) :file)
             (not (buffer-no-spill b)))
    (handler-case
        (progn (spill-buffer b)
               ;; Text that cannot be spilled is not worth trying again on every edit.
               (when (> (rope-mem (buffer-text b)) *spill-chars*)
                 (setf (buffer-no-spill b) t)))
      ;; No swap directory, or the disk is full: keep the text in memory from now on.
      (error () (setf (buffer-no-spill b) t)))))
