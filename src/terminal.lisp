;;;; terminal.lisp — raw tty, key decoding, output (the only SBCL-specific I/O)
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Porting surface: terminal-raw, terminal-restore, query-terminal-size,
;;;; terminal-read-byte, install-signal-handlers.

(in-package #:lvi)

(defvar *terminal* nil)

(defclass terminal ()
  ((in-fd :initform 0 :reader terminal-in-fd)
   (out :initarg :out :reader terminal-out)
   (saved :initform nil :accessor terminal-saved)
   (rows :initform 24 :accessor terminal-rows)
   (cols :initform 80 :accessor terminal-cols)
   (resized :initform nil :accessor terminal-resized)
   (buf :initform (make-array 4096 :element-type '(unsigned-byte 8)) :reader terminal-buf)
   (pos :initform 0 :accessor terminal-pos)
   (end :initform 0 :accessor terminal-end)
   (grid :initform nil :accessor terminal-grid)))

;;; termios

(defun terminal-raw (term)
  (let ((fd (terminal-in-fd term)))
    (unless (terminal-saved term)
      (setf (terminal-saved term) (sb-posix:tcgetattr fd)))
    (let ((tio (sb-posix:tcgetattr fd)))
      (setf (sb-posix:termios-iflag tio)
            (logandc2 (sb-posix:termios-iflag tio)
                      (logior sb-posix:brkint sb-posix:icrnl sb-posix:inpck
                              sb-posix:istrip sb-posix:ixon))
            (sb-posix:termios-oflag tio)
            (logandc2 (sb-posix:termios-oflag tio) sb-posix:opost)
            (sb-posix:termios-cflag tio)
            (logior (sb-posix:termios-cflag tio) sb-posix:cs8)
            (sb-posix:termios-lflag tio)
            (logandc2 (sb-posix:termios-lflag tio)
                      (logior sb-posix:echo sb-posix:icanon sb-posix:iexten sb-posix:isig)))
      (let ((cc (sb-posix:termios-cc tio)))
        (setf (aref cc sb-posix:vmin) 1
              (aref cc sb-posix:vtime) 0)
        (setf (sb-posix:termios-cc tio) cc))
      (sb-posix:tcsetattr fd sb-posix:tcsaflush tio))))

(defun terminal-restore (term)
  (when (terminal-saved term)
    (sb-posix:tcsetattr (terminal-in-fd term) sb-posix:tcsaflush (terminal-saved term))))

;;; Window size

(sb-alien:define-alien-type nil
  (sb-alien:struct winsize
    (ws-row sb-alien:unsigned-short)
    (ws-col sb-alien:unsigned-short)
    (ws-xpixel sb-alien:unsigned-short)
    (ws-ypixel sb-alien:unsigned-short)))

(defconstant +tiocgwinsz+ #+linux #x5413 #-linux #x40087468)

(defun query-terminal-size (fd)
  "Returns (values rows cols), or NIL if the size can't be read."
  (sb-alien:with-alien ((ws (sb-alien:struct winsize)))
    ;; ioctl is variadic; &OPTIONAL marks where the variadic arguments start.
    ;; Without it, arm64 macOS passes the pointer in a register while ioctl
    ;; reads it from the stack, and the size comes back as garbage.
    (let ((r (sb-alien:alien-funcall
              (sb-alien:extern-alien "ioctl" (function sb-alien:int sb-alien:int
                                                       sb-alien:unsigned-long
                                                       &optional
                                                       (* (sb-alien:struct winsize))))
              fd +tiocgwinsz+ (sb-alien:addr ws))))
      (if (and (zerop r) (plusp (sb-alien:slot ws 'ws-row)) (plusp (sb-alien:slot ws 'ws-col)))
          (values (sb-alien:slot ws 'ws-row) (sb-alien:slot ws 'ws-col))
          nil))))

(defun refresh-terminal-size (term)
  (multiple-value-bind (rows cols) (query-terminal-size 1)
    (let ((rows (or rows (ignore-errors (parse-integer (uiop:getenv "LINES"))) 24))
          (cols (or cols (ignore-errors (parse-integer (uiop:getenv "COLUMNS"))) 80)))
      (setf (terminal-rows term) (max 2 rows)
            (terminal-cols term) (max 10 cols)
            (terminal-grid term) nil))))

;;; Signals

(defun install-signal-handlers ()
  (sb-sys:enable-interrupt sb-unix:sigwinch
                           (lambda (signal info context)
                             (declare (ignore signal info context))
                             (when *terminal* (setf (terminal-resized *terminal*) t)))))

;;; Output

(defun term-write (term string)
  (write-string string (terminal-out term)))

(defun term-flush (term)
  (finish-output (terminal-out term)))

(defun terminal-start (term)
  (terminal-raw term)
  (refresh-terminal-size term)
  ;; Alternate screen, clear.
  (term-write term (format nil "~C[?1049h~C[H~C[2J" #\Esc #\Esc #\Esc))
  (term-flush term))

(defun terminal-stop (term)
  (term-write term (format nil "~C[0m~C[?25h~C[?1049l" #\Esc #\Esc #\Esc))
  (term-flush term)
  (terminal-restore term))

(defun terminal-bell (term)
  (term-write term (string (code-char 7)))
  (term-flush term))

;;; Input

(defun terminal-fill (term timeout)
  "Read available bytes. TIMEOUT in seconds, or NIL to block. Returns true if any arrived."
  (let ((fd (terminal-in-fd term)))
    (and (sb-sys:wait-until-fd-usable fd :input timeout)
         (let ((buf (terminal-buf term)))
           (multiple-value-bind (n errno)
               (sb-sys:with-pinned-objects (buf)
                 (sb-unix:unix-read fd (sb-sys:vector-sap buf) (length buf)))
             (declare (ignore errno))
             (cond ((null n) nil)
                   ((zerop n) (throw 'quit-editor :eof))
                   (t (setf (terminal-pos term) 0 (terminal-end term) n) t)))))))

(defun terminal-read-byte (term timeout)
  (when (or (< (terminal-pos term) (terminal-end term))
            (terminal-fill term timeout))
    (prog1 (aref (terminal-buf term) (terminal-pos term))
      (incf (terminal-pos term)))))

(defun terminal-unread-byte (term)
  (decf (terminal-pos term)))

(defun terminal-input-pending-p (term &optional (timeout 0))
  (or (< (terminal-pos term) (terminal-end term))
      (terminal-fill term timeout)))

(defun terminal-interrupt-p (term)
  "True if ^C has been typed. Reads what is waiting without blocking and keeps
it for the next key read, unless ^C is in it: then it is all thrown away."
  (let ((buf (terminal-buf term))
        (fd (terminal-in-fd term)))
    (when (plusp (terminal-pos term))
      (replace buf buf :start2 (terminal-pos term) :end2 (terminal-end term))
      (decf (terminal-end term) (terminal-pos term))
      (setf (terminal-pos term) 0))
    (loop while (and (< (terminal-end term) (length buf))
                     (sb-sys:wait-until-fd-usable fd :input 0))
          do (let ((n (sb-sys:with-pinned-objects (buf)
                        (sb-unix:unix-read fd (sb-sys:sap+ (sb-sys:vector-sap buf) (terminal-end term))
                                           (- (length buf) (terminal-end term))))))
               (if (and n (plusp n))
                   (incf (terminal-end term) n)
                   (return))))
    (when (find 3 buf :end (terminal-end term))
      (setf (terminal-end term) 0)
      t)))

(defun read-csi (term)
  "Decode the rest of ESC [ ... Returns a key or NIL for an unknown sequence."
  (let ((params (make-string-output-stream)) final)
    (loop
      (let ((b (terminal-read-byte term 0.05)))
        (unless b (return-from read-csi nil))
        (if (<= #x40 b #x7e)
            (progn (setf final (code-char b)) (return))
            (write-char (code-char b) params))))
    (let ((p (get-output-stream-string params)))
      (case final
        (#\A :up) (#\B :down) (#\C :right) (#\D :left)
        (#\H :home) (#\F :end)
        (#\~ (let ((n (parse-integer p :junk-allowed t)))
               (case n
                 ((1 7) :home) ((4 8) :end) (2 :insert) (3 :delete)
                 (5 :page-up) (6 :page-down) (t nil))))
        (t nil)))))

(defun decode-utf8 (term lead)
  (let ((extra (cond ((= (logand lead #xe0) #xc0) 1)
                     ((= (logand lead #xf0) #xe0) 2)
                     ((= (logand lead #xf8) #xf0) 3)
                     (t nil))))
    (if (null extra)
        #\Replacement_Character
        (let ((code (logand lead (ash #xff (- (+ extra 2))))))
          (dotimes (i extra)
            (let ((b (terminal-read-byte term 0.05)))
              (unless (and b (= (logand b #xc0) #x80))
                (when b (terminal-unread-byte term))
                (return-from decode-utf8 #\Replacement_Character))
              (setf code (logior (ash code 6) (logand b #x3f)))))
          (or (ignore-errors (code-char code)) #\Replacement_Character)))))

(defun terminal-read-key (term &key poll)
  "Block for a key. Returns :resize when the window size changed. POLL, if
given, is called with the seconds waited so far every 100 ms; a non-NIL
result is returned in place of a key."
  (loop with start = (get-internal-real-time)
        do
    (when (terminal-resized term)
      (setf (terminal-resized term) nil)
      (return :resize))
    (when poll
      (let ((r (funcall poll (/ (- (get-internal-real-time) start) internal-time-units-per-second))))
        (when r (return r))))
    (let ((b (terminal-read-byte term 0.1)))
      (when b
        (cond
          ((= b 27)
           (let ((b2 (terminal-read-byte term 0.025)))
             (cond ((null b2) (return +esc+))
                   ((= b2 91) (let ((k (read-csi term))) (when k (return k))))
                   ((= b2 79)
                    (let ((b3 (terminal-read-byte term 0.025)))
                      (case (and b3 (code-char b3))
                        (#\A (return :up)) (#\B (return :down))
                        (#\C (return :right)) (#\D (return :left))
                        (#\H (return :home)) (#\F (return :end))
                        (t (return +esc+)))))
                   (t (terminal-unread-byte term) (return +esc+)))))
          ((< b 128) (return (code-char b)))
          (t (return (decode-utf8 term b))))))))
