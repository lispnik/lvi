;;;; src/buffer.lisp — the text buffer and its file I/O.
;;;;
;;;; A buffer is an adjustable vector of strings, one per line, with no
;;;; newlines stored in the strings themselves.  The single invariant that the
;;;; rest of the editor leans on everywhere is that THE VECTOR IS NEVER EMPTY:
;;;; a buffer holding no text is one empty string, not zero lines.  That one
;;;; rule removes an entire class of edge case from the motions, from DD, and
;;;; from the renderer.

(in-package #:lvi)

;;; --- Conditions ------------------------------------------------------------

(define-condition lvi-error (error)
  ((message :initarg :message :reader lvi-error-message))
  (:report (lambda (condition stream)
             (write-string (lvi-error-message condition) stream)))
  (:documentation
   "Every user-visible failure in lvi.  The editor catches these and shows
LVI-ERROR-MESSAGE on the status line rather than letting a Lisp debugger take
over a terminal that is in raw mode."))

(defun lvi-error (format-control &rest format-arguments)
  "Signal an LVI-ERROR whose message is FORMAT-CONTROL applied to FORMAT-ARGUMENTS."
  (error 'lvi-error
         :message (apply #'format nil format-control format-arguments)))

;;; --- The buffer ------------------------------------------------------------

(defstruct (buffer (:constructor %make-buffer))
  "A sequence of text lines, plus where they came from and whether they have
changed since."
  (lines (make-array 1 :adjustable t :fill-pointer 1 :initial-element ""))
  (filename nil :type (or null string))
  (modifiedp nil :type boolean)
  (new-file-p nil :type boolean))

(defun make-empty-buffer (&key filename new-file-p)
  "Return a buffer holding a single empty line.

FILENAME is the path the buffer will write to by default; NEW-FILE-P marks a
buffer whose file does not exist yet, which the status line reports."
  (%make-buffer :lines (make-array 1 :adjustable t :fill-pointer 1
                                     :initial-element "")
                :filename filename
                :new-file-p (and new-file-p t)))

(defun buffer-from-lines (list &key filename new-file-p)
  "Return a buffer whose lines are the strings in LIST.

An empty LIST yields a single empty line, preserving the never-empty invariant."
  (let* ((list (or list (list "")))
         (n (length list)))
    (%make-buffer :lines (make-array n :adjustable t :fill-pointer n
                                       :initial-contents list)
                  :filename filename
                  :new-file-p (and new-file-p t))))

(defun buffer-line-count (buffer)
  "Return the number of lines in BUFFER, which is always at least one."
  (fill-pointer (buffer-lines buffer)))

(defun buffer-line (buffer n)
  "Return line N of BUFFER, or the empty string if N is out of range.

Out-of-range access returns \"\" rather than signalling: callers are motions
and the renderer, and for them a missing line is legitimately empty."
  (let ((lines (buffer-lines buffer)))
    (if (and (>= n 0) (< n (fill-pointer lines)))
        (aref lines n)
        "")))

(defun (setf buffer-line) (new-value buffer n)
  "Replace line N of BUFFER with NEW-VALUE and mark the buffer modified."
  (setf (aref (buffer-lines buffer) n) new-value
        (buffer-modifiedp buffer) t)
  new-value)

(defun buffer-line-length (buffer n)
  "Return the length of line N of BUFFER."
  (length (buffer-line buffer n)))

(defun buffer-last-line (buffer)
  "Return the index of the last line of BUFFER."
  (1- (buffer-line-count buffer)))

(defun buffer-text (buffer)
  "Return the whole of BUFFER as one string, lines separated by newlines.

There is no trailing newline; SAVE-BUFFER adds one per line when writing."
  (with-output-to-string (out)
    (loop with lines = (buffer-lines buffer)
          for i below (fill-pointer lines)
          unless (zerop i) do (write-char #\Newline out)
          do (write-string (aref lines i) out))))

;;; --- File I/O --------------------------------------------------------------

(defun split-text-into-lines (text)
  "Split TEXT on newlines into a list of lines.

A trailing newline does NOT produce a phantom empty last line -- \"a\\nb\\n\"
and \"a\\nb\" both give (\"a\" \"b\").  A lone carriage return at the end of a
line is dropped so that CRLF files load without a stray #\\Return on every
line.  The empty string gives one empty line, never zero."
  (let ((lines '())
        (start 0)
        (length (length text)))
    (loop
      (let* ((newline (position #\Newline text :start start))
             (end (or newline length)))
        ;; Drop the CR of a CRLF pair, but leave a bare CR in the middle of a
        ;; line alone -- that is data, not a line ending.
        (when (and (> end start) (char= (char text (1- end)) #\Return))
          (decf end))
        (push (subseq text start end) lines)
        (if newline
            (setf start (1+ newline))
            (return))))
    ;; "a\nb\n" split above yields ("a" "b" "") -- that final empty segment is
    ;; an artefact of the terminating newline, not a line of the file.  It can
    ;; only be empty when the text ended in a newline, so dropping it is safe.
    (let ((result (nreverse lines)))
      (if (and (cdr result) (string= "" (car (last result))))
          (butlast result)
          result))))

(defun load-buffer (path)
  "Return a buffer holding the contents of PATH.

A PATH that does not exist yields an empty buffer flagged NEW-FILE-P, exactly
as vi opens a file that is not there yet.  A path that exists but cannot be
read, or that is a directory, signals LVI-ERROR."
  (let ((filename (namestring path)))
    (cond
      ((null (probe-file path))
       (make-empty-buffer :filename filename :new-file-p t))
      ((uiop:directory-pathname-p (probe-file path))
       (lvi-error "\"~A\" is a directory" filename))
      (t
       (let ((text (handler-case
                       (uiop:read-file-string path :external-format :utf-8)
                     (error (e)
                       (lvi-error "\"~A\" cannot be read: ~A" filename e)))))
         (buffer-from-lines (split-text-into-lines text) :filename filename))))))

(defun buffer-from-text (text &key filename)
  "Return a buffer holding TEXT, split into lines.  Chiefly for tests."
  (buffer-from-lines (split-text-into-lines text) :filename filename))

(defun utf8-length (string)
  "Return the number of octets STRING occupies when encoded as UTF-8.

Computed rather than measured so that SAVE-BUFFER can report a byte count
without re-reading the file it has just written."
  (loop for ch across string
        sum (let ((code (char-code ch)))
              (cond ((< code #x80) 1)
                    ((< code #x800) 2)
                    ((< code #x10000) 3)
                    (t 4)))))

(defun save-buffer (buffer &optional path)
  "Write BUFFER to PATH, or to its own filename when PATH is omitted.

Every line is written followed by a newline, so a saved file always ends in
one.  Clears the modified flag and adopts PATH as the buffer's filename.
Returns (values LINES-WRITTEN OCTETS-WRITTEN) for the report on the status
line.  Signals LVI-ERROR when there is no filename to write to, or when the
write fails."
  (let ((target (or path (buffer-filename buffer))))
    (when (null target)
      (lvi-error "E32: No file name"))
    (handler-case
        (with-open-file (out target :direction :output
                                    :if-exists :supersede
                                    :if-does-not-exist :create
                                    :external-format :utf-8)
          (loop with lines = (buffer-lines buffer)
                for i below (fill-pointer lines)
                do (write-string (aref lines i) out)
                   (write-char #\Newline out)))
      (error (e)
        (lvi-error "\"~A\" cannot be written: ~A" target e)))
    (setf (buffer-filename buffer) (namestring target)
          (buffer-modifiedp buffer) nil
          (buffer-new-file-p buffer) nil)
    (values (buffer-line-count buffer)
            (loop with lines = (buffer-lines buffer)
                  for i below (fill-pointer lines)
                  sum (1+ (utf8-length (aref lines i)))))))
