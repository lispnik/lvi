;;;; swap.lisp — swap files for crash recovery
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A modified file buffer is written to $XDG_STATE_HOME/lvi/swap/ (default
;;;; ~/.local/state/lvi/swap/) after 200 changes or 4 seconds of idle time. The
;;;; name encodes the file's path (/ becomes %); if a swap file already exists
;;;; when a file is opened, the editor uses .swo, .swn, ... and reports it, so
;;;; :recover can restore the old one. Writing the buffer removes the swap file.
;;;;
;;;; A swap file is a header, an empty line, and the text. For a buffer read
;;;; lazily (filerope.lisp) the header says "lvi-swap 2" and the body lists the
;;;; pieces of the buffer instead: S lines name the private file copies, F
;;;; lines are byte ranges of them, and T lines carry text that was changed.
;;;; Such a swap file is as large as the changes, not as the file, and recovery
;;;; needs the private copy. That is deleted when the editor exits normally;
;;;; one left by a crash stays for as long as a swap file for its file does.

(in-package #:lvi)

(defvar *swap-directory* nil "Override the swap directory (tests).")
(defparameter +swap-changes+ 200)
(defparameter +swap-idle-seconds+ 4)
(defparameter +swap-chunk-chars+ 65536 "Characters encoded per write when saving a swap file.")

(defun swap-directory ()
  (or *swap-directory*
      (let ((state (uiop:getenvp "XDG_STATE_HOME")))
        (concatenate 'string
                     (if state
                         (string-right-trim "/" (uiop:getenv "XDG_STATE_HOME"))
                         (concatenate 'string (string-right-trim "/" (namestring (user-homedir-pathname)))
                                      "/.local/state"))
                     "/lvi/swap/"))))

(defun ensure-swap-directory ()
  (let ((dir (swap-directory)))
    (ensure-directories-exist (uiop:parse-native-namestring dir))
    (ignore-errors (sb-posix:chmod dir #o700))
    dir))

(defun swap-base-name (b)
  (let ((p (buffer-pathname b)))
    (if p
        (substitute #\% #\/ (namestring (merge-pathnames p)))
        ;; Unnamed buffers after the first need names of their own.
        (format nil "%noname-~D~@[-~D~]" (sb-posix:getpid)
                (and (buffer-number b) (> (buffer-number b) 1) (buffer-number b))))))

(defun swap-candidates (b)
  "Possible swap file names for B: .swp, .swo, .swn ... .swa"
  (let ((dir (swap-directory)) (base (swap-base-name b)))
    (loop for c across "ponmlkjihgfedcba"
          collect (format nil "~A~A.sw~C" dir base c))))

(defun native-probe (path) (probe-file (uiop:parse-native-namestring path)))

(defun choose-swap-path (ed)
  "Pick the first unused swap name for the current buffer. Returns any existing ones."
  (let* ((cands (swap-candidates (editor-buffer ed)))
         (existing (remove-if-not #'native-probe cands)))
    (setf (editor-swap-path ed) (find-if-not #'native-probe cands)
          (editor-swap-root ed) nil
          (editor-swap-changes ed) 0)
    existing))

(defun file-buffer-p (b) (eq (buffer-kind b) :file))

(defun write-swap (ed)
  "Write the current buffer to its swap file."
  (let ((b (editor-buffer ed))
        (path (editor-swap-path ed)))
    (when (and path (option :swapfile) (file-buffer-p b))
      (ensure-swap-directory)
      (let ((*interrupt-fn* nil))
      (let* ((pieces (and (buffer-sources b) t))
             (header (format nil "lvi-swap ~D~%hex: ~D~%pid: ~D~%file: ~A~%line: ~D~%col: ~D~%time: ~D~%~%"
                             (if pieces 2 1)
                             (if (buffer-hex b) 1 0)
                             (sb-posix:getpid)
                             (if (buffer-pathname b) (namestring (merge-pathnames (buffer-pathname b))) "")
                             (cursor-line ed) (cursor-col ed) (get-universal-time)))
             (tmp (concatenate 'string path ".tmp"))
             (text (buffer-text b))
             (len (rope-chars text)))
        (with-private-output (out tmp)
          (write-sequence (encode-string header) out)
          (if pieces
              (write-swap-pieces text out)
          ;; Encode in pieces: a whole-buffer copy of a large file exhausts the heap.
          (loop for start from 0 below len by +swap-chunk-chars+
                do (write-sequence
                    (encode-string
                     (rope-substring text start (min len (+ start +swap-chunk-chars+))))
                    out))))
        (sb-posix:rename tmp path)
        (setf (editor-swap-root ed) (buffer-text b)
              (editor-swap-changes ed) 0)
        path)))))

(defun write-swap-pieces (r out)
  "Describe rope R on OUT: its sources, then each leaf as a file range or as text."
  (let ((sources '()))
    (flet ((line (fmt &rest args)
             (write-sequence (encode-string (apply #'format nil fmt args)) out)))
      (map-rope-leaves (lambda (leaf)
                         (when (file-leaf-p leaf) (pushnew (%leaf-source leaf) sources)))
                       r)
      (setf sources (nreverse sources))
      (dolist (source sources)
        (line "S ~D ~A~%" (cond ((file-source-bytes source) 2) ((file-source-crlf source) 1) (t 0))
              (file-source-path source)))
      (map-rope-leaves
       (lambda (leaf)
         (if (file-leaf-p leaf)
             (line "F ~D ~D ~D ~D ~D~%" (position (%leaf-source leaf) sources)
                   (%leaf-start leaf) (%leaf-bytes leaf) (rope-chars leaf) (rope-lines leaf))
             (let ((octets (encode-string (leaf-text leaf))))
               (line "T ~D~%" (length octets))
               (write-sequence octets out)
               (write-byte 10 out))))
       r))))

(defun discard-buffer-files (b)
  "B is going away: remove its swap file and the private copies of its file."
  (remove-buffer-swap b)
  (release-buffer-sources b))

(defun remove-buffer-swap (b)
  (let ((path (buffer-swap-path b)))
    (when (and path (native-probe path))
      (ignore-errors (delete-file (uiop:parse-native-namestring path))))
    (setf (buffer-swap-root b) nil)))

(defun remove-swap (ed)
  (remove-buffer-swap (editor-buffer ed)))

(defun swap-after-command (ed)
  "Called after each command: count changes, write after +swap-changes+,
remove the swap file once the buffer is unmodified."
  (let ((b (editor-buffer ed)))
    (when (file-buffer-p b)
      (cond ((not (buffer-modified-p b))
             (when (editor-swap-root ed) (remove-swap ed)))
            ((not (eq (buffer-text b) (editor-seen-root ed)))
             (when (>= (incf (editor-swap-changes ed)) +swap-changes+)
               (ignore-errors (write-swap ed))))))
    (setf (editor-seen-root ed) (buffer-text b))))

(defun swap-idle (ed)
  "Called after +swap-idle-seconds+ without input."
  (let ((b (editor-buffer ed)))
    (when (and (file-buffer-p b) (buffer-modified-p b)
               (not (eq (buffer-text b) (editor-swap-root ed))))
      (ignore-errors (write-swap ed)))))

(defun swap-file-p (path)
  "True if PATH starts like a swap file. Reads only its first bytes."
  (ignore-errors
   (with-open-file (in (uiop:parse-native-namestring path) :element-type '(unsigned-byte 8))
     (let ((head (make-array 8 :element-type '(unsigned-byte 8))))
       (and (= 8 (read-sequence head in))
            (equalp head (encode-string "lvi-swap")))))))

(defun parse-swap-header (header)
  "Plist of the fields in HEADER, the lines before the empty one."
  (let ((plist '()))
    (dolist (line (rest (split-lines header)))
      (let ((colon (position #\: line)))
        (when colon
          (let ((key (intern (string-upcase (subseq line 0 colon)) :keyword))
                (value (trim-blanks (subseq line (1+ colon)))))
            (setf (getf plist key)
                  (if (member key '(:pid :line :col :time))
                      (or (parse-integer value :junk-allowed t) 0)
                      value))))))
    plist))

(defun read-swap-pieces (octets sep hex)
  "The body of a version 2 swap file: (values pieces sources). A source is
(flag . path) with flag 0, 1 for CRLF or 2 for bytes; HEX says the text is bytes."
  (let ((pos (+ sep 2)) (n (length octets)) (pieces '()) (sources '()))
    (loop while (< pos n) do
      (let* ((eol (or (position 10 octets :start pos) n))
             (line (decode-text (subseq octets pos eol)))
             (args (subseq line 2)))
        (setf pos (1+ eol))
        (ecase (char line 0)
          (#\S (push (cons (or (digit-char-p (char args 0)) 0) (subseq args 2)) sources))
          (#\F (push (cons :file (mapcar #'parse-integer (cl-ppcre:split " " args))) pieces))
          (#\T (let ((len (parse-integer args)))
                 (push (cons :text (if hex
                                       (bytes-to-chars octets pos (+ pos len))
                                       (decode-text (subseq octets pos (+ pos len)))))
                       pieces)
                 (setf pos (+ pos len 1)))))))
    (values (nreverse pieces) (nreverse sources))))

(defun read-swap (path)
  "Returns a plist :pid :file :line :col :time and either :text or, for a
version 2 swap file, :pieces and :sources. NIL if PATH is not a swap file."
  (when (swap-file-p path)
    (let* ((octets (read-file-octets (uiop:parse-native-namestring path)))
           (sep (search #(10 10) octets)))
      (when sep
        (let* ((plist (parse-swap-header (decode-text (subseq octets 0 sep))))
               (hex (equal (getf plist :hex) "1")))
          (setf (getf plist :hex) hex)
          (if (equalp (subseq octets 0 (min 10 sep)) (encode-string "lvi-swap 2"))
              (multiple-value-bind (pieces sources) (read-swap-pieces octets sep hex)
                (list* :version 2 :pieces pieces :sources sources plist))
              (list* :text (if hex
                               (bytes-to-chars octets (+ sep 2))
                               (decode-text (subseq octets (+ sep 2))))
                     plist)))))))

(defun private-copy-name-p (path)
  "True if PATH names a private copy directly inside the swap directory."
  (let ((dir (swap-directory)))
    (and (string-prefix-p dir path)
         (> (length path) (+ (length dir) 5))
         (string= ".base" path :start2 (- (length path) 5))
         (not (find #\/ path :start (length dir))))))

(defun recover-pieces (b info)
  "Rebuild B's text from the pieces of a version 2 swap file. Nothing in the
swap file is trusted: its sources must be private copies in the swap directory,
and every byte range is read and must hold the characters and lines it claims."
  (let* ((sources (mapcar (lambda (s)
                            (unless (private-copy-name-p (cdr s))
                              (vi-error "Cannot recover: ~A is not in the swap directory" (cdr s)))
                            (handler-case (open-file-source (cdr s) :crlf (eql (car s) 1)
                                                                    :bytes (eql (car s) 2))
                              (error () (vi-error "Cannot recover: ~A is missing" (cdr s)))))
                          (getf info :sources)))
         (sizes (mapcar (lambda (source) (file-length (file-source-stream source))) sources))
         (pieces (getf info :pieces))
         (leaves (make-array (length pieces) :fill-pointer 0)))
    (dolist (p pieces)
      (if (eq (car p) :file)
          (destructuring-bind (index start bytes chars lines) (cdr p)
            (unless (and (< -1 index (length sources))
                         (<= 0 start) (plusp bytes) (<= (+ start bytes) (nth index sizes))
                         (let ((s (decode-file-range (nth index sources) start bytes)))
                           (and (= chars (length s))
                                (= lines (count-newlines s 0 (length s))))))
              (dolist (source sources) (close-file-source source))
              (vi-error "Cannot recover: the swap file does not match its copy of the file"))
            (vector-push (%make-file-leaf (nth index sources) start bytes chars lines) leaves))
          (when (plusp (length (cdr p)))
            (vector-push (make-leaf (cdr p)) leaves))))
    ;; The copies become this buffer's, under names with our pid, and go when it does.
    (dolist (source sources)
      (let ((new (private-copy-path b)))
        (sb-posix:rename (file-source-path source) new)
        (setf (file-source-path source) new)))
    (setf (buffer-text b) (leaves-to-rope leaves)
          (buffer-sources b) (append sources (buffer-sources b)))
    (when (some #'file-source-crlf sources)
      (setf (buffer-line-ending b) :crlf))))

(defun pid-alive-p (pid)
  (and (plusp pid)
       (handler-case (progn (sb-posix:kill pid 0) t)
         (sb-posix:syscall-error (e) (= (sb-posix:syscall-errno e) sb-posix:eperm)))))

(defun check-swap-on-open (ed)
  "After loading a file: pick our swap name and warn about existing ones."
  (let ((existing (choose-swap-path ed)))
    (when existing
      (let ((info (ignore-errors (read-swap (first existing)))))
        (set-error-message
         ed
         (if (and info (pid-alive-p (getf info :pid)) (/= (getf info :pid) (sb-posix:getpid)))
             (format nil "Swap file exists: another lvi (pid ~D) is editing this file" (getf info :pid))
             "Found a swap file from an earlier session: :recover restores it, :discard deletes it"))))))

(defun swap-file-copies (info)
  "The private copies a swap file read by READ-SWAP needs, as native namestrings."
  (remove-if-not #'private-copy-name-p (mapcar #'cdr (getf info :sources))))

(defun discard-stale-swaps (ed)
  "Delete the swap files earlier sessions left for the current buffer's file,
with the private copies they need. Returns how many swap files went."
  (let ((b (editor-buffer ed)) (gone 0))
    (dolist (file (remove (editor-swap-path ed) (remove-if-not #'native-probe (swap-candidates b))
                          :test #'equal))
      (let ((info (ignore-errors (read-swap file))))
        (when (and info (pid-alive-p (getf info :pid)) (/= (getf info :pid) (sb-posix:getpid)))
          (vi-error "Another lvi (pid ~D) is using ~A" (getf info :pid) (file-namestring file)))
        (dolist (copy (and info (swap-file-copies info)))
          (ignore-errors (delete-file (uiop:parse-native-namestring copy))))
        (when (ignore-errors (delete-file (uiop:parse-native-namestring file)) t)
          (incf gone))))
    (sweep-orphan-copies)
    gone))

(defun recover-buffer (ed &optional path)
  "Load the newest existing swap file (other than ours) into the current buffer."
  (let* ((b (editor-buffer ed))
         (cands (if path (list path)
                    (remove (editor-swap-path ed) (remove-if-not #'native-probe (swap-candidates b))
                            :test #'equal)))
         (file (or (first cands) (vi-error "No swap file found for ~A" (buffer-display-name b))))
         (info (or (read-swap file) (vi-error "~A is not an lvi swap file" file))))
    ;; The swap file's text is in the view it was written from.
    (unless (eq (and (getf info :hex) t) (hex-buffer-p b))
      (switch-buffer-mode ed (and (getf info :hex) t)))
    (if (eql (getf info :version) 2)
        (recover-pieces b info)
        (buffer-replace b 0 (buffer-length b) (getf info :text)))
    (set-cursor ed (getf info :line 0) (getf info :col 0))
    ;; Our own swap now holds the recovered text; the old one can go.
    (ignore-errors (write-swap ed))
    (ignore-errors (delete-file (uiop:parse-native-namestring file)))
    (set-message ed "Recovered from ~A; :w to keep it" (file-namestring file))))

(defun list-swap-files ()
  "Lines describing every swap file, for lvi -r."
  (let ((dir (swap-directory)))
    (if (not (native-probe dir))
        (list (format nil "No swap files in ~A" dir))
        (or (loop for f in (directory (merge-pathnames "*.*" (uiop:parse-native-namestring dir)))
                  for info = (and (not (equal (pathname-type f) "base"))
                                  (ignore-errors (read-swap (namestring f))))
                  when info
                    collect (format nil "~A~%    file: ~A~%    pid: ~D~:[~; (still running)~]~@[~%    with its copy of the file: ~A~]"
                                    (file-namestring f)
                                    (let ((name (getf info :file))) (if (string= name "") "[No Name]" name))
                                    (getf info :pid) (pid-alive-p (getf info :pid))
                                    (let ((bytes (loop for copy in (swap-file-copies info)
                                                       sum (or (file-size copy) 0))))
                                      (and (plusp bytes) (megabytes bytes)))))
            (list (format nil "No swap files in ~A" dir))))))
