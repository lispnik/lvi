;;;; repl.lisp — Swank server, Swank client and the REPL buffer
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; lvi can run a Swank server (--swank PORT, :swank) and can connect as a
;;;; client to any Swank server (:repl host:port), including its own. The client
;;;; speaks the SLIME wire protocol: a six-digit hex byte count, then an
;;;; s-expression. A reader thread receives messages and queues them onto the
;;;; editor thread, so evaluating code that calls back into the editor (with
;;;; LVI:IN-EDITOR) never deadlocks.

(in-package #:lvi)

;;; Server

(defvar *swank-port* nil "Port of the Swank server lvi is running, if any.")

(defun start-swank-server (&optional (port 4005))
  (when *swank-port*
    (vi-error "Swank server already running on port ~D" *swank-port*))
  (let ((create (find-symbol "CREATE-SERVER" "SWANK")))
    (unless create (vi-error "Swank is not available in this build"))
    (let ((actual (let ((*standard-output* (make-broadcast-stream))
                        (*error-output* (make-broadcast-stream)))
                    (let ((req (find-symbol "SWANK-REQUIRE" "SWANK")))
                      (when req (ignore-errors (funcall req '(:swank-repl)))))
                    (funcall create :port port :dont-close t :style :spawn))))
      (setf *swank-port* actual))))

;;; Reading protocol s-expressions without interning foreign symbols

(defun sexp-delimiter-p (ch)
  (or (member ch '(#\Space #\Tab #\Newline #\Return #\( #\) #\" #\'))))

(defun parse-sexp (s &optional (i 0))
  "Read one s-expression from S at I. Keywords are interned, T and NIL are
themselves, numbers are numbers, other symbols become uninterned symbols.
Returns (values object next-index)."
  (let ((n (length s)))
    (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Newline #\Return))) do (incf i))
    (when (>= i n) (error "Unexpected end of Swank message"))
    (let ((ch (char s i)))
      (cond
        ((char= ch #\()
         (let ((items '()) (tail nil) (j (1+ i)))
           (loop
             (loop while (and (< j n) (member (char s j) '(#\Space #\Tab #\Newline #\Return))) do (incf j))
             (when (>= j n) (error "Unterminated list in Swank message"))
             (cond ((char= (char s j) #\)) (return))
                   ((and (char= (char s j) #\.) (< (1+ j) n) (sexp-delimiter-p (char s (1+ j))))
                    (multiple-value-setq (tail j) (parse-sexp s (1+ j))))
                   (t (multiple-value-bind (obj k) (parse-sexp s j)
                        (push obj items) (setf j k)))))
           (let ((list (nreverse items)))
             (when tail (setf (cdr (last list)) tail))
             (values list (1+ j)))))
        ((char= ch #\")
         (let ((out (make-string-output-stream)) (j (1+ i)))
           (loop
             (when (>= j n) (error "Unterminated string in Swank message"))
             (let ((c (char s j)))
               (cond ((char= c #\\) (write-char (char s (1+ j)) out) (incf j 2))
                     ((char= c #\") (return))
                     (t (write-char c out) (incf j)))))
           (values (get-output-stream-string out) (1+ j))))
        ((char= ch #\')
         (multiple-value-bind (obj j) (parse-sexp s (1+ i))
           (values (list 'quote obj) j)))
        (t
         (let ((j i))
           (loop while (and (< j n) (not (sexp-delimiter-p (char s j))))
                 do (incf j (if (char= (char s j) #\\) 2 1)))
           (let* ((tok (subseq s i (min j n)))
                  (up (string-upcase tok)))
             (values (cond ((string= up "NIL") nil)
                           ((string= up "T") t)
                           ((and (plusp (length tok)) (char= (char tok 0) #\:))
                            (intern (subseq up 1) :keyword))
                           ((every (lambda (c) (or (digit-char-p c) (find c "+-"))) tok)
                            (or (parse-integer tok :junk-allowed t) (make-symbol up)))
                           (t (make-symbol (string-trim "|" up))))
                     (min j n)))))))))

(defun lisp-string (s)
  "S as a Lisp string literal."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across s
          do (when (find c "\"\\") (write-char #\\ out))
             (write-char c out))
    (write-char #\" out)))

;;; Connection

(defclass swank-connection ()
  ((host :initarg :host :reader conn-host)
   (port :initarg :port :reader conn-port)
   (socket :initarg :socket :reader conn-socket)
   (stream :initarg :stream :reader conn-stream)
   (lock :initform (sb-thread:make-mutex :name "swank write") :reader conn-lock)
   (reader :initform nil :accessor conn-reader)
   (next-id :initform 1 :accessor conn-next-id)
   (pending :initform (make-hash-table) :reader conn-pending)
   (package :initform "COMMON-LISP-USER" :accessor conn-package)
   (prompt :initform "CL-USER" :accessor conn-prompt)
   (lisp :initform "Lisp" :accessor conn-lisp)
   (pid :initform nil :accessor conn-pid)
   (mode :initform :simple :accessor conn-mode
         :documentation ":listener when the server has swank-repl (streamed output,
stdin through :read-string), else :simple (eval-and-grab-output).")
   (closed :initform nil :accessor conn-closed)))

(defun resolve-host (host)
  (let ((parts (ignore-errors (mapcar #'parse-integer (uiop:split-string host :separator ".")))))
    (if (and (= (length parts) 4) (every (lambda (p) (and p (<= 0 p 255))) parts))
        (coerce parts '(vector (unsigned-byte 8)))
        (sb-bsd-sockets:host-ent-address (sb-bsd-sockets:get-host-by-name host)))))

(defun send-packet (conn string)
  (let* ((octets (sb-ext:string-to-octets string :external-format :utf-8))
         (header (sb-ext:string-to-octets (format nil "~6,'0x" (length octets)) :external-format :ascii))
         (stream (conn-stream conn)))
    (sb-thread:with-mutex ((conn-lock conn))
      (write-sequence header stream)
      (write-sequence octets stream)
      (finish-output stream))))

(defun read-packet* (stream)
  (let ((header (make-array 6 :element-type '(unsigned-byte 8))))
    (unless (= 6 (read-sequence header stream)) (error 'end-of-file :stream stream))
    (let* ((len (parse-integer (map 'string #'code-char header) :radix 16))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (unless (= len (read-sequence buf stream)) (error 'end-of-file :stream stream))
      (sb-ext:octets-to-string buf :external-format '(:utf-8 :replacement #\?)))))

(defun swank-connect (host port)
  (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
         (address (handler-case (resolve-host host)
                    (error () (vi-error "Unknown host: ~A" host)))))
    (handler-case (sb-bsd-sockets:socket-connect socket address port)
      (error (e)
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (vi-error "Can't connect to ~A:~D: ~A" host port e)))
    (let* ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                                             :element-type '(unsigned-byte 8)
                                                             :buffering :full))
           (conn (make-instance 'swank-connection :host host :port port :socket socket :stream stream))
           (secret (merge-pathnames ".slime-secret" (user-homedir-pathname))))
      (when (probe-file secret)
        (send-packet conn (with-open-file (in secret) (or (read-line in nil) ""))))
      (setf (conn-reader conn)
            (sb-thread:make-thread (lambda () (swank-reader-loop conn))
                                   :name (format nil "lvi swank reader ~A:~D" host port)))
      conn)))

(defun swank-reader-loop (conn)
  (handler-case
      (loop
        (let ((msg (parse-sexp (read-packet* (conn-stream conn)))))
          (call-in-editor (lambda () (swank-dispatch conn msg)) :wait nil)))
    (error (e)
      (unless (conn-closed conn)
        (call-in-editor (lambda () (swank-connection-lost conn e)) :wait nil)))))

(defun swank-close (conn)
  (setf (conn-closed conn) t)
  (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn))))

(defun swank-rex (conn form callback &key (thread "t") package)
  "Send (:emacs-rex FORM PACKAGE THREAD ID); CALLBACK gets (:ok value) or (:abort reason)."
  (when (conn-closed conn) (vi-error "Not connected"))
  (let ((id (conn-next-id conn)))
    (incf (conn-next-id conn))
    (setf (gethash id (conn-pending conn)) callback)
    (send-packet conn (format nil "(:emacs-rex ~A ~A ~A ~D)"
                              form (lisp-string (or package (conn-package conn))) thread id))
    id))

;;; The REPL

(defclass repl ()
  ((connection :initarg :connection :accessor repl-connection)
   (buffer :initarg :buffer :accessor repl-buffer)
   (input :initform nil :accessor repl-input
          :documentation "Tracker at the start of the input after the prompt.")
   (busy :initform nil :accessor repl-busy)
   (debug :initform '() :accessor repl-debug
          :documentation "Stack of (thread level restart-count) for active debuggers.")
   (reply :initform nil :accessor repl-reply
          :documentation "A pending read request: (kind thread tag).")
   (history :initform '() :accessor repl-history)
   (hpos :initform -1 :accessor repl-hpos)))

(defun current-repl (ed) (editor-repl ed))

(defun repl-buffer-p (ed)
  (eq (buffer-kind (editor-buffer ed)) :repl))

(defun repl-input-start (repl)
  (let ((tr (repl-input repl)))
    (if (and tr (tracker-valid tr))
        (min (tracker-offset tr) (buffer-length (repl-buffer repl)))
        (buffer-length (repl-buffer repl)))))

(defun repl-append (ed repl text)
  "Append TEXT to the REPL transcript, keeping a cursor at the end at the end."
  (let* ((b (repl-buffer repl))
         (here (eq b (editor-buffer ed)))
         (at-end (and here (>= (cursor-offset ed) (buffer-length b))))
         (old-last (last-line b)))
    (buffer-replace b (buffer-length b) (buffer-length b) text)
    ;; Other windows showing the transcript follow it if they were at its end.
    (dolist (w (other-windows ed))
      (when (and (eq (win-buffer w) b) (>= (win-line w) old-last))
        (multiple-value-bind (l c) (offset-pos b (buffer-length b))
          (setf (win-line w) l (win-col w) c))))
    (when at-end
      (multiple-value-bind (l c) (offset-pos b (buffer-length b))
        (setf (cursor-line ed) l (cursor-col ed) c)))))

(defun repl-output (ed repl text)
  "Show TEXT from the Lisp: at the end while evaluating, else above the prompt."
  (when (plusp (length text))
    (let ((b (repl-buffer repl)))
      (if (or (repl-busy repl) (null (repl-input repl)))
          (repl-append ed repl text)
          (let* ((start (line-start b (offset-line b (repl-input-start repl))))
                 (text (if (char= (char text (1- (length text))) #\Newline)
                           text
                           (concatenate 'string text (string #\Newline)))))
            (buffer-replace b start start text))))))

(defun repl-prompt-string (repl)
  (let ((level (length (repl-debug repl))))
    (format nil "~:[~*~;[~D] ~]~A> " (plusp level) level (conn-prompt (repl-connection repl)))))

(defun repl-new-prompt (ed repl)
  (let* ((b (repl-buffer repl))
         (s (buffer-string b))
         (nl (if (or (zerop (length s)) (char= (char s (1- (length s))) #\Newline)) "" (string #\Newline))))
    (repl-append ed repl (concatenate 'string nl (repl-prompt-string repl)))
    (when (repl-input repl) (remove-trackers b (list (repl-input repl))))
    (setf (repl-input repl) (add-tracker b (buffer-length b) t))))

(defun swank-connection-lost (conn condition)
  (let* ((ed *editor*) (repl (and ed (current-repl ed))))
    (setf (conn-closed conn) t)
    (when (and repl (eq (repl-connection repl) conn))
      (repl-output ed repl (format nil "; Disconnected from ~A:~D (~A)~%" (conn-host conn) (conn-port conn) condition))
      (setf (repl-busy repl) nil))))

(defun format-condition-lines (condition restarts frames)
  (destructuring-bind (desc type &rest extras) condition
    (declare (ignore extras))
    (append (list (format nil "; ~A" desc) (format nil "; ~A" type) "; Restarts:")
            (loop for (name text) in restarts for i from 0
                  collect (format nil ";  ~D: [~A] ~A" i name text))
            (list "; Backtrace:")
            (loop for f in (subseq frames 0 (min 12 (length frames)))
                  collect (format nil ";  ~D: ~A" (first f) (second f))))))

(defun swank-dispatch (conn msg)
  "Handle one message from the Swank server (on the editor thread)."
  (let* ((ed *editor*)
         (repl (and ed (current-repl ed)))
         (mine (and repl (eq (repl-connection repl) conn))))
    (case (first msg)
      (:return
       (destructuring-bind (result id) (rest msg)
         (let ((cb (gethash id (conn-pending conn))))
           (remhash id (conn-pending conn))
           (when cb (funcall cb result)))))
      (:write-string
       ;; swank-repl waits for this acknowledgment (flow control).
       (when (fourth msg)
         (send-packet conn (format nil "(:write-done ~S)" (fourth msg))))
       (when mine
         (if (eq (third msg) :repl-result)
             (let* ((b (repl-buffer repl))
                    (n (buffer-length b))
                    (fresh (and (plusp n) (char/= (buffer-char b (1- n)) #\Newline))))
               (repl-append ed repl (if fresh
                                        (concatenate 'string (string #\Newline) (second msg))
                                        (second msg))))
             (repl-output ed repl (second msg)))))
      (:debug
       (destructuring-bind (thread level condition restarts frames &rest ignore) (rest msg)
         (declare (ignore ignore))
         (if mine
             (progn
               (push (list thread level (length restarts)) (repl-debug repl))
               (repl-append ed repl
                            (format nil "~%~{~A~%~}" (format-condition-lines condition restarts frames)))
               (repl-new-prompt ed repl)
               (set-message ed "Debugger level ~D: type a restart number at the prompt" level))
             (progn
               ;; No REPL buffer: show it and abort.
               (show-lines ed (format-condition-lines condition restarts frames))
               (swank-rex conn "(swank:throw-to-toplevel)" (lambda (r) (declare (ignore r)))
                          :thread thread)))))
      (:debug-activate nil)
      (:debug-return
       (when mine
         (let ((level (third msg)))
           (setf (repl-debug repl) (remove-if (lambda (d) (>= (second d) level)) (repl-debug repl)))
           (when (and (null (repl-debug repl)) (editor-message ed)
                      (search "Debugger level" (editor-message ed)))
             (setf (editor-message ed) nil)))))
      (:ping
       (send-packet conn (format nil "(:emacs-pong ~S ~S)" (second msg) (third msg))))
      (:new-package
       (setf (conn-package conn) (second msg) (conn-prompt conn) (third msg)))
      ((:read-string :read-from-minibuffer :y-or-n-p :read-aborted)
       (when mine
         (if (eq (first msg) :read-aborted)
             (setf (repl-reply repl) nil)
             (progn
               (setf (repl-reply repl) (list (first msg) (second msg) (third msg)))
               (when (fourth msg) (repl-append ed repl (format nil "~A" (fourth msg))))
               (setf (repl-input repl) (add-tracker (repl-buffer repl) (buffer-length (repl-buffer repl)) t))))))
      (:eval
       (send-packet conn (format nil "(:emacs-return ~S ~S (:abort \"lvi cannot evaluate Emacs Lisp\"))"
                                 (second msg) (third msg))))
      (:invalid-rpc
       (if mine (repl-output ed repl (format nil "; Invalid RPC: ~A~%" (third msg)))
           (set-error-message ed (format nil "Invalid RPC: ~A" (third msg)))))
      (t nil))))

;;; Input

(defun repl-input-text (repl)
  (let ((b (repl-buffer repl)))
    (buffer-substring b (repl-input-start repl) (buffer-length b))))

(defun input-complete-p (text)
  "True when TEXT holds a balanced form (parens closed, no open string)."
  (let ((st (make-lstate)))
    (loop for line in (split-lines text) for i from 0 do (lisp-scan-line st i line))
    (and (null (lstate-stack st))
         (not (lstate-in-string st))
         (zerop (lstate-block-depth st))
         (not (string-blank-p (substitute #\Space #\Newline text))))))

(defun in-package-form (text)
  (multiple-value-bind (match regs)
      (cl-ppcre:scan-to-strings "(?i)^\\s*\\(\\s*(?:cl:|common-lisp:)?in-package\\s+[#:']*\\\"?([^\\s)\\\"]+)\\\"?\\s*\\)\\s*$" text)
    (and match (aref regs 0))))

(defun wrap-error-output (text)
  "Wrap the form in TEXT so warnings written to *ERROR-OUTPUT* come back with the output."
  (format nil "(let ((*error-output* *standard-output*))~%~A~%)" text))

(defun repl-finish (ed repl text)
  (repl-append ed repl text)
  (setf (repl-busy repl) nil)
  (repl-new-prompt ed repl))

(defun repl-submit (ed)
  "Send the input after the prompt to the Lisp."
  (let* ((repl (or (current-repl ed) (vi-error "Not connected")))
         (conn (repl-connection repl))
         (text (string-right-trim '(#\Space #\Tab #\Newline) (repl-input-text repl)))
         (b (repl-buffer repl)))
    (repl-append ed repl (string #\Newline))
    (multiple-value-bind (l c) (offset-pos b (buffer-length b))
      (setf (cursor-line ed) l (cursor-col ed) c))
    (when (plusp (length text))
      (setf (repl-history repl) (cons text (remove text (repl-history repl) :test #'string=))
            (repl-hpos repl) -1))
    (let ((reply (repl-reply repl))
          (debug (first (repl-debug repl))))
      (cond
        (reply
         (setf (repl-reply repl) nil)
         (destructuring-bind (kind thread tag) reply
           (send-packet conn
                        (ecase kind
                          (:read-string (format nil "(:emacs-return-string ~S ~S ~A)" thread tag
                                                (lisp-string (format nil "~A~%" text))))
                          (:read-from-minibuffer (format nil "(:emacs-return ~S ~S ~A)" thread tag (lisp-string text)))
                          (:y-or-n-p (format nil "(:emacs-return ~S ~S ~A)" thread tag
                                             (if (string-prefix-p "y" (string-downcase text)) "t" "nil")))))))
        ((and debug (every #'digit-char-p text) (plusp (length text)))
         (let ((n (parse-integer text)))
           (unless (< n (third debug)) (vi-error "No restart ~D" n))
           (swank-rex conn (format nil "(swank:invoke-nth-restart-for-emacs ~D ~D)" (second debug) n)
                      (lambda (r) (declare (ignore r)))
                      :thread (first debug))))
        ((and debug (member text '("q" "abort" ":abort") :test #'string-equal))
         (swank-rex conn "(swank:throw-to-toplevel)" (lambda (r) (declare (ignore r)))
                    :thread (first debug)))
        ((string= text "")
         (repl-new-prompt ed repl))
        ((eq (conn-mode conn) :listener)
         (setf (repl-busy repl) t)
         (swank-rex conn (format nil "(swank-repl:listener-eval ~A)" (lisp-string (format nil "~A~%" text)))
                    (lambda (result)
                      (if (eq (first result) :ok)
                          (repl-finish ed repl "")
                          (repl-finish ed repl (format nil "; Evaluation aborted on ~A~%" (second result)))))
                    :thread ":repl-thread"))
        ((in-package-form text)
         (setf (repl-busy repl) t)
         (swank-rex conn (format nil "(swank:set-package ~A)" (lisp-string (in-package-form text)))
                    (lambda (result)
                      (if (eq (first result) :ok)
                          (destructuring-bind (name prompt) (second result)
                            (setf (conn-package conn) name (conn-prompt conn) prompt)
                            (repl-finish ed repl ""))
                          (repl-finish ed repl (format nil "; Evaluation aborted on ~A~%" (second result)))))))
        (t
         (setf (repl-busy repl) t)
         (swank-rex conn (format nil "(swank:eval-and-grab-output ~A)" (lisp-string (wrap-error-output text)))
                    (lambda (result)
                      (if (eq (first result) :ok)
                          (destructuring-bind (output values) (second result)
                            (repl-finish ed repl
                                         (format nil "~A~:[~;~%~]~A~%" output
                                                 (and (plusp (length output))
                                                      (char/= (char output (1- (length output))) #\Newline))
                                                 values)))
                          (repl-finish ed repl (format nil "; Evaluation aborted on ~A~%" (second result)))))))))))

(defun repl-enter (ed)
  "Enter in insert mode: submit a complete form at the prompt, else a newline."
  (let ((repl (current-repl ed)))
    (if (and repl (repl-buffer-p ed)
             (>= (cursor-offset ed) (repl-input-start repl))
             (or (repl-reply repl)
                 (input-complete-p (repl-input-text repl))))
        (repl-submit ed)
        (insert-newline ed))))

(defun repl-history-step (ed delta)
  (let* ((repl (current-repl ed))
         (h (repl-history repl))
         (pos (max -1 (min (1- (length h)) (+ (repl-hpos repl) delta))))
         (b (repl-buffer repl))
         (start (repl-input-start repl)))
    (setf (repl-hpos repl) pos)
    (buffer-replace b start (buffer-length b) (if (minusp pos) "" (nth pos h)))
    (multiple-value-bind (l c) (offset-pos b (buffer-length b))
      (setf (cursor-line ed) l (cursor-col ed) c))))

;;; Buffers

(defun switch-to-buffer (ed b)
  (let ((old (editor-buffer ed)))
    (unless (eq old b)
      (when (eq (buffer-kind old) :file) (register-buffer ed old))
      (setf (buffer-saved-cursor old) (list (cursor-line ed) (cursor-col ed) (window-top ed))
            (editor-alternate-buffer ed) old
            (editor-buffer ed) b
            (editor-redraw-full ed) t)
      (destructuring-bind (&optional (l 0) (c 0) (top 0)) (buffer-saved-cursor b)
        (setf (window-top ed) top)
        (set-cursor ed l c))
      (run-hooks ed :buf-enter))))

(defun parse-host-port (arg)
  "\"host:port\", \"port\" or \"\" -> (values host port)."
  (let* ((arg (trim-blanks arg))
         (colon (position #\: arg :from-end t)))
    (cond ((string= arg "") (values "127.0.0.1" (or *swank-port* 4005)))
          ((every #'digit-char-p arg) (values "127.0.0.1" (parse-integer arg)))
          (colon (values (subseq arg 0 colon) (parse-integer (subseq arg (1+ colon)))))
          (t (values arg 4005)))))

(defun repl-connect (ed host port)
  (let* ((conn (swank-connect host port))
         (b (or (and (current-repl ed) (repl-buffer (current-repl ed)))
                (let ((nb (make-buffer)))
                  (setf (buffer-kind nb) :repl
                        (buffer-lisp nb) t)
                  nb)))
         (repl (make-instance 'repl :connection conn :buffer b)))
    (when (current-repl ed) (swank-close (repl-connection (current-repl ed))))
    (setf (editor-repl ed) repl
          (buffer-pathname b) nil)
    (switch-to-buffer ed b)
    (repl-append ed repl (format nil "~:[~;~%~]; Connecting to ~A:~D...~%"
                                 (plusp (buffer-length b)) host port))
    (setf (repl-busy repl) t)
    (swank-rex conn "(swank:connection-info)"
               (lambda (result)
                 (if (eq (first result) :ok)
                     (let ((info (second result)))
                       (setf (conn-pid conn) (getf info :pid))
                       (let ((impl (getf info :lisp-implementation))
                             (pkg (getf info :package)))
                         (setf (conn-lisp conn) (format nil "~A ~A" (or (getf impl :type) "Lisp")
                                                        (or (getf impl :version) "")))
                         (when pkg
                           (setf (conn-package conn) (getf pkg :name)
                                 (conn-prompt conn) (getf pkg :prompt))))
                       (enable-listener ed repl conn))
                     (repl-finish ed repl (format nil "; connection-info failed: ~A~%" (second result))))))
    repl))

(defun enable-listener (ed repl conn)
  "Ask the server for the swank-repl contrib; fall back to simple evaluation."
  (flet ((done (mode)
           (setf (conn-mode conn) mode)
           (repl-finish ed repl (format nil "; ~A, pid ~A~:[~;, simple evaluation (no swank-repl)~]~%"
                                        (conn-lisp conn) (conn-pid conn) (eq mode :simple)))))
    (swank-rex conn "(swank:swank-require '(:swank-repl))"
               (lambda (result)
                 (if (eq (first result) :ok)
                     (swank-rex conn "(swank-repl:create-repl nil)"
                                (lambda (result)
                                  (if (eq (first result) :ok)
                                      (destructuring-bind (name prompt &rest ignore) (second result)
                                        (declare (ignore ignore))
                                        (setf (conn-package conn) name (conn-prompt conn) prompt)
                                        (done :listener))
                                      (done :simple))))
                     (done :simple))))))

;;; Evaluating from source buffers

(defun toplevel-form-region (ed)
  "Lines of the top-level form around the cursor."
  (let* ((b (editor-buffer ed))
         (start (toplevel-start b (cursor-line ed)))
         (st (make-lstate)))
    (loop for l from start to (last-line b)
          do (lisp-scan-line st l (line-text b l))
             (when (and (null (lstate-stack st)) (not (lstate-in-string st)))
               (return-from toplevel-form-region (values start l))))
    (values start (last-line b))))

(defun require-connection (ed)
  (let ((repl (current-repl ed)))
    (unless (and repl (not (conn-closed (repl-connection repl))))
      (vi-error "Not connected to a Lisp: use :repl [host:]port"))
    (repl-connection repl)))

(defun eval-string-remote (ed text &key (label "=>"))
  (let ((conn (require-connection ed)))
    (swank-rex conn (format nil "(swank:eval-and-grab-output ~A)" (lisp-string (wrap-error-output text)))
               (lambda (result)
                 (if (eq (first result) :ok)
                     (destructuring-bind (output values) (second result)
                       (let ((lines (append (and (plusp (length output)) (shell-output-lines output))
                                            (list (format nil "~A ~A" label (substitute #\Space #\Newline values))))))
                         (show-lines ed lines)))
                     (set-error-message ed (format nil "Evaluation aborted: ~A" (second result))))))))

(defex "repl" (:range :none) (ed inv)
  (let ((args (trim-blanks (exinv-args inv)))
        (repl (current-repl ed)))
    (if (and repl (string= args "") (not (conn-closed (repl-connection repl))))
        (switch-to-buffer ed (repl-buffer repl))
        (multiple-value-bind (host port) (parse-host-port args)
          (repl-connect ed host port)))
    (setf (editor-mode ed) :normal)))

(defex "disconnect" (:range :none) (ed inv)
  (let ((repl (current-repl ed)))
    (unless repl (vi-error "Not connected"))
    (swank-close (repl-connection repl))
    (repl-output ed repl (format nil "; Disconnected~%"))))

(defex "swank" (:range :none) (ed inv)
  (let* ((args (trim-blanks (exinv-args inv)))
         (port (if (string= args "") 4005 (or (parse-integer args :junk-allowed t) (vi-error "Bad port")))))
    (set-message ed "Swank server listening on port ~D" (start-swank-server port))))

(defex "eval" () (ed inv)
  (multiple-value-bind (l1 l2)
      (if (zerop (exinv-naddr inv)) (toplevel-form-region ed) (values (exinv-line1 inv) (exinv-line2 inv)))
    (eval-string-remote ed (lines-text (editor-buffer ed) l1 l2))))

(defex "load" (:range :none) (ed inv)
  (let* ((conn (require-connection ed))
         (b (editor-buffer ed))
         (name (or (file-arg ed (exinv-args inv))
                   (and (buffer-pathname b) (namestring (buffer-pathname b)))
                   (vi-error "No file name")))
         (path (namestring (merge-pathnames name))))
    (when (and (null (file-arg ed (exinv-args inv))) (buffer-modified-p b))
      (vi-error "No write since last change"))
    (swank-rex conn (format nil "(swank:load-file ~A)" (lisp-string path))
               (lambda (result)
                 (if (eq (first result) :ok)
                     (set-message ed "Loaded ~A" path)
                     (set-error-message ed (format nil "Load aborted: ~A" (second result))))))))

(defex "compile" (:range :none) (ed inv)
  (let* ((conn (require-connection ed))
         (b (editor-buffer ed))
         (path (namestring (merge-pathnames (or (buffer-pathname b) (vi-error "No file name"))))))
    (when (buffer-modified-p b) (vi-error "No write since last change"))
    (swank-rex conn (format nil "(swank:compile-file-for-emacs ~A t)" (lisp-string path))
               (lambda (result)
                 (if (eq (first result) :ok)
                     (let* ((r (second result))
                            (r (if (eq (first r) :compilation-result) (rest r) r))
                            (notes (first r))
                            (ok (second r)))
                       (if notes
                           (show-lines ed (cons (format nil "Compiled ~A: ~:[failed~;ok~], ~D note~:P"
                                                        (file-namestring path) ok (length notes))
                                                (loop for n in notes
                                                      collect (format nil "  ~A: ~A" (getf n :severity)
                                                                      (substitute #\Space #\Newline (getf n :message))))))
                           (set-message ed "Compiled ~A: ~:[failed~;ok~]" (file-namestring path) ok)))
                     (set-error-message ed (format nil "Compile aborted: ~A" (second result))))))))

(defex "describe" (:abbrev "desc" :range :none) (ed inv)
  (describe-remote ed (trim-blanks (exinv-args inv))))

(defun describe-remote (ed name)
  (let ((conn (require-connection ed)))
    (swank-rex conn (format nil "(swank:describe-symbol ~A)" (lisp-string name))
               (lambda (result)
                 (if (eq (first result) :ok)
                     (show-lines ed (shell-output-lines (second result)))
                     (set-error-message ed (format nil "Describe aborted: ~A" (second result))))))))

(defex "interrupt" (:range :none) (ed inv)
  (let ((conn (require-connection ed)))
    (send-packet conn (if (eq (conn-mode conn) :listener)
                          "(:emacs-interrupt :repl-thread)"
                          "(:emacs-interrupt t)"))))

(defun symbol-under-cursor (ed)
  (let* ((s (current-line-text ed))
         (c (min (cursor-col ed) (max 0 (1- (length s))))))
    (flet ((sym-char-p (ch) (and (not (lisp-delimiter-p ch)) (char/= ch #\#))))
      (when (and (plusp (length s)) (sym-char-p (char s c)))
        (let ((start c) (end c))
          (loop while (and (> start 0) (sym-char-p (char s (1- start)))) do (decf start))
          (loop while (and (< end (length s)) (sym-char-p (char s end))) do (incf end))
          (subseq s start end))))))

(defcommand keyword-lookup ("K") (:undo nil) (ed cmd)
  (let ((word (or (symbol-under-cursor ed) (vi-error "No identifier under cursor"))))
    (if (and (current-repl ed) (not (conn-closed (repl-connection (current-repl ed)))))
        (describe-remote ed word)
        (run-shell-command ed (format nil "man ~A" word)))))
