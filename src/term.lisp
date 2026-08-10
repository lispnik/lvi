;;;; src/term.lisp — raw mode, window size, ANSI output and key decoding.
;;;;
;;;; This is the only file in lvi that knows a terminal exists.  Nothing above
;;;; it in the load order may call into it, which is what keeps the editor
;;;; testable; the one piece here that does have real logic -- the escape
;;;; sequence decoder -- takes its bytes from an injectable source so that it
;;;; can be tested without a tty and without waiting on timeouts.
;;;;
;;;; SBCL only: sb-posix for termios, sb-alien for the TIOCGWINSZ ioctl.

(in-package #:lvi)

;;; --- The controlling terminal ----------------------------------------------

(defvar *tty-fd* nil
  "A file descriptor for /dev/tty, opened lazily and kept for the session.")

(defun tty-fd ()
  "Return a read/write file descriptor for the controlling terminal.

Falls back to standard error, which is the descriptor least likely to have been
redirected, if /dev/tty cannot be opened at all."
  (or *tty-fd*
      (setf *tty-fd*
            (handler-case (sb-posix:open "/dev/tty" sb-posix:o-rdwr)
              (error () 2)))))

(defun have-tty-p ()
  "Return true when there is a real terminal to drive."
  (handler-case (progn (sb-posix:tcgetattr (tty-fd)) t)
    (error () nil)))

;;; --- Window size -----------------------------------------------------------

(sb-alien:define-alien-type nil
  (sb-alien:struct winsize
                   (ws-row sb-alien:unsigned-short)
                   (ws-col sb-alien:unsigned-short)
                   (ws-xpixel sb-alien:unsigned-short)
                   (ws-ypixel sb-alien:unsigned-short)))

;;; The &OPTIONAL is load-bearing, and finding that out cost an afternoon.
;;;
;;; ioctl is variadic in C.  Declared with fixed arity, SBCL passes the third
;;; argument in a register, which is correct on x86-64 and on Linux but wrong
;;; on Apple arm64, where variadic arguments go on the stack.  Measured on
;;; macOS 15 / arm64 / SBCL 2.6.7, inside a pty set to 41x137:
;;;
;;;   fixed arity      -> rc = -1, struct untouched
;;;   &optional        -> rc =  0, rows = 41, cols = 137
;;;
;;; &OPTIONAL marks where the variadic arguments begin, so SBCL uses the
;;; varargs calling convention.  It is a no-op on platforms where the two
;;; conventions agree, so this is right everywhere rather than a Darwin patch.
(sb-alien:define-alien-routine ("ioctl" %ioctl-winsize) sb-alien:int
  (fd sb-alien:int)
  (request sb-alien:unsigned-long)
  &optional
  (ws (sb-alien:* (sb-alien:struct winsize))))

(defconstant +tiocgwinsz+
  #+darwin #x40087468
  #+linux  #x5413
  #-(or darwin linux) #x5413
  "The ioctl request that asks a terminal for its size.  It is a computed _IOR
value that differs per platform and is exported by neither sb-posix nor
sb-unix, so it has to be spelled out.")

(defun winsize-via-ioctl ()
  "Return (values ROWS COLS) from TIOCGWINSZ, or NIL if the ioctl says nothing.

The struct is zeroed first and a zero size is treated as no answer, because a
terminal that has not been sized yet -- a freshly forked pty, most often --
reports 0x0 rather than failing."
  (handler-case
      (sb-alien:with-alien ((ws (sb-alien:struct winsize)))
        (setf (sb-alien:slot ws 'ws-row) 0
              (sb-alien:slot ws 'ws-col) 0)
        (when (zerop (%ioctl-winsize (tty-fd) +tiocgwinsz+ (sb-alien:addr ws)))
          (let ((rows (sb-alien:slot ws 'ws-row))
                (cols (sb-alien:slot ws 'ws-col)))
            (when (and (plusp rows) (plusp cols))
              (values rows cols)))))
    (error () nil)))

(defun winsize-via-stty ()
  "Return (values ROWS COLS) by asking stty, or NIL.

A cold fallback for the case where the ioctl fails outright.  It forks, so it
would be far too slow to sit in the keystroke path -- but by the time the
editor is running, HAVE-TTY-P has already established that there is a terminal,
and a terminal that answers tcgetattr will answer TIOCGWINSZ too."
  (handler-case
      (let* ((output (with-output-to-string (out)
                       (uiop:run-program '("stty" "size")
                                         :input "/dev/tty"
                                         :output out
                                         :ignore-error-status t)))
             (space (position #\Space output)))
        (when space
          (let ((rows (parse-integer output :end space :junk-allowed t))
                (cols (parse-integer output :start (1+ space) :junk-allowed t)))
            (when (and rows cols (plusp rows) (plusp cols))
              (values rows cols)))))
    (error () nil)))

(defun terminal-size ()
  "Return (values ROWS COLS) for the controlling terminal, defaulting to 24x80.

Tries the ioctl, then stty, then gives up and assumes the classic size -- an
editor that guesses wrong about the window is far better than one that will not
start."
  (multiple-value-bind (rows cols) (winsize-via-ioctl)
    (if rows
        (values rows cols)
        (multiple-value-bind (rows cols) (winsize-via-stty)
          (if rows
              (values rows cols)
              (values 24 80))))))

;;; --- Raw mode --------------------------------------------------------------

(defun enter-raw-mode (fd)
  "Put FD into raw mode and return the settings needed to undo it.

Two separate TCGETATTR calls, deliberately: sb-posix has no COPY-TERMIOS, so
mutating the object we intend to restore from would destroy the only record of
how the terminal was set up -- silently, and for the rest of that terminal's
life.  ISIG is cleared along with the rest so that C-c arrives as a keystroke
rather than killing the editor with an unsaved buffer."
  (let ((saved (sb-posix:tcgetattr fd))
        (raw (sb-posix:tcgetattr fd)))
    (setf (sb-posix:termios-lflag raw)
          (logandc2 (sb-posix:termios-lflag raw)
                    (logior sb-posix:icanon sb-posix:echo
                            sb-posix:isig sb-posix:iexten)))
    (setf (sb-posix:termios-iflag raw)
          (logandc2 (sb-posix:termios-iflag raw)
                    ;; IXON off so C-s and C-q are keys; ICRNL off so Return
                    ;; arrives as CR and stays distinguishable from C-j.
                    (logior sb-posix:ixon sb-posix:icrnl)))
    ;; OPOST stays on: every escape sequence written below ends its lines with
    ;; an explicit CR LF anyway, and leaving it on keeps a stray newline from
    ;; some error path from stair-stepping down the screen.
    (let ((cc (sb-posix:termios-cc raw)))
      (setf (aref cc sb-posix:vmin) 1        ; block for at least one byte
            (aref cc sb-posix:vtime) 0))     ; with no inter-byte timer
    (sb-posix:tcsetattr fd sb-posix:tcsaflush raw)
    saved))

(defun restore-mode (fd saved)
  "Restore FD to the terminal settings SAVED."
  (when saved
    (ignore-errors (sb-posix:tcsetattr fd sb-posix:tcsaflush saved))))

(defmacro with-raw-mode ((fd) &body body)
  "Run BODY with FD in raw mode, restoring the previous mode on any exit.

The restore is the single most important line in the editor: leaving a terminal
in raw mode after a crash leaves the user with no echo and no C-c."
  (let ((f (gensym "FD"))
        (saved (gensym "SAVED")))
    `(let* ((,f ,fd)
            (,saved (handler-case (enter-raw-mode ,f) (error () nil))))
       (unwind-protect (progn ,@body)
         (restore-mode ,f ,saved)))))

;;; --- Output ----------------------------------------------------------------

(defvar *term-out* (make-array 4096 :element-type 'character
                                    :adjustable t :fill-pointer 0)
  "Accumulates an entire repaint so the terminal sees one write and the user
sees no flicker.")

(defun term-write (string)
  "Append STRING to the pending output buffer."
  (loop for ch across string do (vector-push-extend ch *term-out*)))

(defun term-flush ()
  "Write everything buffered to the terminal in a single system call."
  (when (plusp (fill-pointer *term-out*))
    (let ((octets (sb-ext:string-to-octets (coerce *term-out* 'string)
                                           :external-format :utf-8)))
      (sb-sys:with-pinned-objects (octets)
        (ignore-errors
         (sb-unix:unix-write (tty-fd) (sb-sys:vector-sap octets) 0
                             (length octets)))))
    (setf (fill-pointer *term-out*) 0)))

(defparameter +escape+ (string (code-char 27)))

(defun csi (format-control &rest arguments)
  "Return a CSI escape sequence: ESC [ followed by FORMAT-CONTROL."
  (concatenate 'string +escape+ "["
               (apply #'format nil format-control arguments)))

(defparameter +enter-alt-screen+ (concatenate 'string +escape+ "[?1049h"))
(defparameter +leave-alt-screen+ (concatenate 'string +escape+ "[?1049l"))
(defparameter +hide-cursor+      (concatenate 'string +escape+ "[?25l"))
(defparameter +show-cursor+      (concatenate 'string +escape+ "[?25h"))
(defparameter +clear-to-eol+     (concatenate 'string +escape+ "[K"))
(defparameter +cursor-home+      (concatenate 'string +escape+ "[H"))
(defparameter +reverse-video+    (concatenate 'string +escape+ "[7m"))
(defparameter +reset-video+      (concatenate 'string +escape+ "[m"))

(defun paint (screen cursor-row cursor-col &key bell)
  "Draw SCREEN -- a vector of strings from RENDER -- and place the cursor.

The whole frame goes out as one write with the cursor hidden, which is what
keeps a repaint from flickering or from showing the cursor skating across the
screen."
  (term-write +hide-cursor+)
  (term-write +cursor-home+)
  (let ((last (1- (length screen))))
    (loop for i below (length screen)
          for row = (aref screen i)
          do (when (= i last) (term-write +reverse-video+))
             (term-write row)
             (when (= i last) (term-write +reset-video+))
             (term-write +clear-to-eol+)
             (unless (= i last)
               (term-write (concatenate 'string (string #\Return)
                                        (string #\Newline))))))
  (term-write (csi "~D;~DH" (1+ cursor-row) (1+ cursor-col)))
  (term-write +show-cursor+)
  (when bell (term-write (string (code-char 7))))
  (term-flush))

;;; --- Reading keys ----------------------------------------------------------
;;;
;;; A "byte source" is a function of one argument, a timeout in milliseconds,
;;; returning either an integer byte, :TIMEOUT, or :EOF.  READ-KEY is written
;;; against that interface and nothing else, so the tests hand it a list of
;;; bytes and exercise every escape sequence with no terminal and no waiting.

(defconstant +escape-timeout-ms+ 50
  "How long to wait for the rest of an escape sequence before concluding that
the user simply pressed ESC.  Long enough for a terminal to deliver the tail of
a sequence it has already sent, short enough not to feel laggy.")

(defun make-fd-byte-source (&optional (fd (tty-fd)))
  "Return a byte source reading from FD.

Retries on EINTR: a signal arriving mid-read is not end of input, and treating
it as such would quietly close the editor on a window resize."
  (let ((buffer (make-array 1 :element-type '(unsigned-byte 8))))
    (lambda (timeout-ms)
      (loop
        (cond
          ((and timeout-ms
                (not (sb-unix:unix-simple-poll fd :input timeout-ms)))
           (return :timeout))
          (t
           (multiple-value-bind (count errno)
               (sb-sys:with-pinned-objects (buffer)
                 (sb-unix:unix-read fd (sb-sys:vector-sap buffer) 1))
             (cond ((and count (plusp count)) (return (aref buffer 0)))
                   ((eql errno sb-unix:eintr))   ; interrupted -- read again
                   (t (return :eof))))))))))

(defun decode-utf8 (source first-byte)
  "Return the character whose UTF-8 encoding starts with FIRST-BYTE.

Malformed input yields the replacement character rather than an error: a stray
byte from a mis-set locale should not take down the editor."
  (flet ((continuation ()
           (let ((byte (funcall source +escape-timeout-ms+)))
             (if (integerp byte) (logand byte #x3f) nil))))
    (let ((length (cond ((< first-byte #x80) 0)
                        ((= (logand first-byte #xe0) #xc0) 1)
                        ((= (logand first-byte #xf0) #xe0) 2)
                        ((= (logand first-byte #xf8) #xf0) 3)
                        (t nil))))
      (cond
        ((null length) #\Replacement_Character)
        ((zerop length) (code-char first-byte))
        (t (let ((code (logand first-byte (ecase length (1 #x1f) (2 #x0f) (3 #x07)))))
             (dotimes (i length)
               (let ((bits (continuation)))
                 (unless bits (return-from decode-utf8 #\Replacement_Character))
                 (setf code (logior (ash code 6) bits))))
             (or (code-char code) #\Replacement_Character)))))))

(defun read-csi (source)
  "Read the remainder of a CSI sequence, ESC [ having been consumed already.

Returns a key keyword for the sequences lvi understands and :UNKNOWN for the
rest.  Consuming the whole sequence either way is the point: a mouse report or
a bracketed-paste marker that is not swallowed here gets typed into the user's
file one character at a time."
  (let ((parameters (make-array 8 :element-type 'character
                                  :adjustable t :fill-pointer 0)))
    (loop
      (let ((byte (funcall source +escape-timeout-ms+)))
        (cond
          ((not (integerp byte)) (return :unknown))
          ;; Parameter and intermediate bytes accumulate; the first byte in the
          ;; final range 0x40-0x7e ends the sequence.
          ((<= #x20 byte #x3f)
           (vector-push-extend (code-char byte) parameters))
          ((<= #x40 byte #x7e)
           (let ((parameters (coerce parameters 'string)))
             (return
               (cond ((and (string= parameters "") (= byte (char-code #\A))) :up)
                     ((and (string= parameters "") (= byte (char-code #\B))) :down)
                     ((and (string= parameters "") (= byte (char-code #\C))) :right)
                     ((and (string= parameters "") (= byte (char-code #\D))) :left)
                     ((and (string= parameters "") (= byte (char-code #\H))) :home)
                     ((and (string= parameters "") (= byte (char-code #\F))) :end)
                     ((and (string= parameters "1") (= byte (char-code #\~))) :home)
                     ((and (string= parameters "3") (= byte (char-code #\~))) :delete)
                     ((and (string= parameters "4") (= byte (char-code #\~))) :end)
                     (t :unknown)))))
          (t (return :unknown)))))))

(defun read-key (source)
  "Read and decode one key from SOURCE.

Returns a character, or one of :ESCAPE :RETURN :BACKSPACE :UP :DOWN :LEFT
:RIGHT :DELETE :HOME :END :UNKNOWN :EOF."
  (let ((byte (funcall source nil)))
    (cond
      ((eq byte :eof) :eof)
      ((eq byte :timeout) :unknown)
      ((= byte 27)
       ;; ESC alone or the start of a sequence: the only way to tell is to see
       ;; whether anything follows within the timeout.
       (let ((next (funcall source +escape-timeout-ms+)))
         (cond
           ((not (integerp next)) :escape)
           ((= next (char-code #\[)) (read-csi source))
           ;; SS3, used by some terminals for the arrow keys in application
           ;; cursor mode.
           ((= next (char-code #\O))
            (let ((final (funcall source +escape-timeout-ms+)))
              (if (integerp final)
                  (case (code-char final)
                    (#\A :up) (#\B :down) (#\C :right) (#\D :left)
                    (t :unknown))
                  :escape)))
           (t :unknown))))
      ((or (= byte 13) (= byte 10)) :return)
      ((or (= byte 127) (= byte 8)) :backspace)
      (t (decode-utf8 source byte)))))
