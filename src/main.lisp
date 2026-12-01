;;;; main.lisp — startup, the main loop, the executable entry point
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun load-init-files (ed init)
  (handler-case
      (progn
        (cond ((equal init "NONE"))
              ((stringp init) (source-file ed init))
              ((uiop:getenvp "EXINIT")
               (dolist (line (split-bar-all (uiop:getenv "EXINIT")))
                 (execute-ex-line ed line :record nil)))
              (t (let ((exrc (merge-pathnames ".exrc" (user-homedir-pathname))))
                   (when (probe-file exrc) (source-file ed exrc)))))
        (unless (equal init "NONE")
          (let ((lisp-init (lisp-init-path)))
            ;; A saved image (image.lisp) already holds what init.lisp defines.
            (restore-saved-editor-state ed)
            (cond ((saved-init-current-p)
                   (setf *init-stamp* (file-stamp lisp-init)))
                  ((probe-file lisp-init)
                   (let ((*package* (find-package '#:lvi-user))
                         (*editor* ed))
                     (setf *init-stamp* (file-stamp lisp-init))
                     (load lisp-init)))))))
    (error (e) (set-error-message ed (format nil "Error in startup files: ~A" e)))))

(defun split-bar-all (s)
  (loop with rest = s while rest
        collect (multiple-value-bind (a r) (split-bar rest) (setf rest r) a)))

(defun make-terminal-editor (term)
  (let ((ed (make-instance 'editor)))
    (setf (editor-read-key-fn ed)
          (lambda (ed)
            (let ((idle-done nil) (followed 0))
              (loop
                (let ((k (terminal-read-key
                          term :poll (lambda (elapsed)
                                       (cond ((remote-pending-p) :remote)
                                             ;; A followed file is looked at here, so that a
                                             ;; quiet one does not keep the editor from idling.
                                             ((and (any-following-p ed)
                                                   (>= (- elapsed followed) +follow-seconds+)
                                                   (progn (setf followed elapsed)
                                                          (follow-poll ed)))
                                              :follow)
                                             ((and (not idle-done) (>= elapsed +swap-idle-seconds+))
                                              (setf idle-done t)
                                              :idle))))))
                  (case k
                    (:resize (setf followed 0) (refresh-terminal-size term) (redisplay ed))
                    (:remote (setf followed 0) (run-remote-calls ed) (redisplay ed))
                    (:follow (setf followed 0) (redisplay ed))
                    (:idle (setf followed 0) (swap-idle ed) (run-hooks ed :cursor-hold) (redisplay ed))
                    (t
                     ;; Pasted text and a mouse report come with something to keep.
                     (cond ((consp k)
                            (if (eq (first k) :paste)
                                (setf (editor-pasted ed) (rest k))
                                (setf (editor-mouse-event ed) (rest k)))
                            (return (first k)))
                           (t (return k)))))))))
          (editor-key-pending-fn ed)
          (lambda (ed &key (timeout 0))
            (declare (ignore ed))
            (terminal-input-pending-p term timeout))
          (editor-before-block-fn ed) #'redisplay
          (editor-interrupt-fn ed)
          (lambda (ed) (declare (ignore ed)) (terminal-interrupt-p term))
          (editor-busy-fn ed) #'show-busy
          (editor-bell-fn ed) (lambda () (terminal-bell term))
          (editor-clipboard-fn ed)
          (lambda (text)
            (term-write term (format nil "~C]52;c;~A~C" #\Esc
                                     (base64-encode (encode-string text))
                                     (code-char 7)))
            (term-flush term))
          (editor-shell-fn ed)
          (lambda (command &optional input)
            (terminal-stop term)
            (unwind-protect
                 (progn
                   (term-write term (string #\Newline))
                   (term-flush term)
                   (handler-case
                       (uiop:run-program (list (option :shell) "-c" command)
                                         :input (if input (make-string-input-stream input) :interactive)
                                         :output :interactive :error-output :interactive
                                         :ignore-error-status t)
                     (error (e) (term-write term (format nil "~A~%" e))))
                   (term-write term (format nil "~%Press ENTER to continue"))
                   (term-flush term)
                   (terminal-raw term)
                   (terminal-read-key term))
              (terminal-start term)
              (setf (editor-redraw-full ed) t)))
          (editor-ex-mode-fn ed)
          (let ((in nil))
            (lambda (ed)
              ;; Ex mode has the terminal as the shell has it: lines are typed and
              ;; edited by the terminal's own rules and what is printed scrolls.
              (terminal-stop term)
              (unless in
                (setf in (sb-sys:make-fd-stream 0 :input t :buffering :line :external-format :utf-8)))
              (unwind-protect
                   ;; The keys are the terminal's to read here, and there is no screen to
                   ;; say "working" on: ^C arrives as a signal instead.
                   (let ((interrupt (editor-interrupt-fn ed))
                         (busy (editor-busy-fn ed)))
                     (setf (editor-interrupt-fn ed) nil
                           (editor-busy-fn ed) nil)
                     (unwind-protect
                   (ex-mode-loop
                    ed
                    (lambda (prompt)
                      (term-write term prompt)
                      (term-flush term)
                      (handler-case (read-line in nil nil)
                        ;; ^C gives a new prompt.
                        (sb-sys:interactive-interrupt ()
                          (term-write term (string #\Newline))
                          "")
                        (stream-error () nil)))
                    (lambda (line error)
                      (declare (ignore error))
                      (term-write term line)
                      (term-write term (string #\Newline))
                      (term-flush term)))
                       (setf (editor-interrupt-fn ed) interrupt
                             (editor-busy-fn ed) busy)))
                (terminal-start term)
                (setf (editor-redraw-full ed) t))))
          (editor-suspend-fn ed)
          (lambda ()
            (terminal-stop term)
            (sb-posix:kill (sb-posix:getpid) sb-posix:sigstop)
            (terminal-start term)
            (setf (editor-redraw-full ed) t)))
    ed))

(defun main-loop (ed &key ex)
  "Run the editor until it is left. With EX it starts in ex mode."
  (catch 'quit-editor
    (when ex (enter-ex-mode ed))
    (loop (editor-step ed))))

(defun run-ex-script (st)
  "lvi -e with commands on standard input: do them with no terminal at all.
Never returns: the exit status is 1 if a command failed."
  (let* ((in (sb-sys:make-fd-stream 0 :input t :buffering :full :external-format :utf-8))
         (out (sb-sys:make-fd-stream 1 :output t :buffering :full :external-format :utf-8))
         (err (sb-sys:make-fd-stream 2 :output t :buffering :line :external-format :utf-8))
         (ed (make-instance 'editor :read-key-fn (lambda (ed) (declare (ignore ed)) +esc+)))
         (*editor* ed)
         (ok t))
    (setf (symbol-value '*editor*) ed
          *editor-thread* sb-thread:*current-thread*)
    (redirect-lisp-output)
    (flet ((write-out (line error)
             (write-line line (if error err out))))
      (run-startup ed st)
      (when (editor-message-error ed) (setf ok nil))
      (ex-mode-output ed #'write-out)
      (catch 'quit-editor
        (unless (ex-mode-loop ed (lambda (prompt) (declare (ignore prompt)) (read-line in nil nil))
                              #'write-out)
          (setf ok nil)))
      (ex-mode-output ed #'write-out))
    (finish-output out)
    (finish-output err)
    (uiop:quit (if ok 0 1))))

(defun install-fatal-signal-handlers ()
  "On SIGHUP or SIGTERM, preserve the buffer in its swap file and exit."
  (dolist (sig (list sb-unix:sighup sb-unix:sigterm))
    (sb-sys:enable-interrupt sig
                             (lambda (signal info context)
                               (declare (ignore signal info context))
                               (ignore-errors (when *editor* (write-swap *editor*)))
                               (ignore-errors (when *terminal* (terminal-stop *terminal*)))
                               (sb-ext:exit :code 1 :abort t)))))

(defun redirect-lisp-output ()
  "Send the global Lisp output streams to a log file so that output from other
threads (Swank workers, compiler notes) never lands on the terminal."
  (let* ((dir (ensure-swap-directory))
         (path (concatenate 'string (string-right-trim "/" (namestring (merge-pathnames "../" (uiop:parse-native-namestring dir))))
                            "/lvi.log"))
         (log (ignore-errors (open (uiop:parse-native-namestring path) :direction :output :if-exists :append
                                   :if-does-not-exist :create :external-format :utf-8)))
         (sink (or log (make-broadcast-stream))))
    (setf (symbol-value '*standard-output*) sink
          (symbol-value '*error-output*) sink
          (symbol-value '*trace-output*) sink)
    (setf *standard-output* sink *error-output* sink *trace-output* sink)))

(defun read-standard-input ()
  "Everything on standard input, as octets."
  (let ((in (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8) :buffering :full))
        (chunk (make-array 65536 :element-type '(unsigned-byte 8)))
        (pieces '()))
    (loop for n = (read-sequence chunk in)
          while (plusp n)
          do (push (subseq chunk 0 n) pieces))
    (apply #'concatenate '(simple-array (unsigned-byte 8) (*)) (nreverse pieces))))

(defun keys-from-terminal ()
  "Make standard input the terminal this process is run from, once the text
has been read from it. False if there is no terminal."
  (handler-case
      (let ((tty (sb-posix:open "/dev/tty" sb-posix:o-rdwr)))
        (sb-posix:dup2 tty 0)
        (sb-posix:close tty)
        t)
    (error () nil)))

(defun show-standard-input (ed octets)
  "Make the text read from standard input the first buffer. It has no file
name and counts as changed."
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (raw converted) (decode-text octets)
      (multiple-value-bind (text ending missing)
          (file-text-to-buffer-text raw (binary-text-p raw converted))
        (set-buffer-string b text)
        (setf (buffer-binary b) (binary-text-p raw converted)
              (buffer-line-ending b) ending
              (buffer-missing-eol b) missing)
        (unless (zerop (length raw)) (setf (buffer-saved-text b) +empty-rope+))
        (set-cursor ed 0 0)
        (setf (editor-redraw-full ed) t)
        (set-message ed "Standard input: ~D line~:P, ~D character~:P"
                     (if (zerop (length raw)) 0 (line-count b)) (length raw))))))

(defun open-file-windows (ed files dir)
  "Load FILES and show each in a window of its own, the first one current.
Those there is no room for are loaded but not shown."
  (dolist (file files) (edit-file ed file))
  ;; A new window goes above or to the left of the one split, so work backwards.
  (let ((shown 1))
    (handler-case
        (dolist (file (rest (reverse files)))
          (split-window ed dir)
          (edit-file ed file)
          (incf shown))
      (vi-error ()
        (edit-file ed (first files))
        (set-error-message ed (format nil "Room for only ~D of the ~D files: :ls lists them all"
                                      shown (length files)))))))

(defun open-startup-files (ed st)
  "Load what the command line named."
  (let ((files (startup-files st)))
    (setf (editor-files ed) files)
    (when files
      (handler-case
          (progn
            (if (and (startup-windows st) (rest files))
                (open-file-windows ed files (startup-windows st))
                (edit-file ed (first files)))
            (when (startup-hex st) (switch-buffer-mode ed t))
            (when (startup-recover st) (recover-buffer ed)))
        (vi-error (e) (set-error-message ed (vi-error-message e)))))
    (unless files (choose-swap-path ed))))

(defun run-startup-command (ed command)
  (handler-case (with-interruption (ed) (execute-ex-line ed command :record nil))
    (vi-error (e) (set-error-message ed (or (vi-error-message e) "")))))

(defun run-startup (ed st &optional input)
  "Do what the command line asked for, in editor ED. INPUT is the text read
from standard input, if that was asked for."
  (load-init-files ed (startup-init st))
  (when (startup-readonly st) (setf (option :readonly) t))
  (when (startup-noswap st) (setf (option :swapfile) nil))
  (when (startup-theme st) (run-startup-command ed (format nil "colorscheme ~A" (startup-theme st))))
  (open-startup-files ed st)
  (when input (show-standard-input ed input))
  (when (startup-tutor st) (run-startup-command ed "tutor"))
  (when (startup-swank st)
    (handler-case (set-message ed "Swank server listening on port ~D"
                               (start-swank-server (startup-swank st)))
      (error (e) (set-error-message ed (format nil "Swank: ~A" e)))))
  (when (startup-tag st)
    (handler-case (find-tag ed (startup-tag st))
      (vi-error (e) (set-error-message ed (vi-error-message e)))))
  (when (startup-errors st)
    (handler-case (load-error-file ed (startup-errors st))
      (vi-error (e) (set-error-message ed (vi-error-message e)))))
  (when (startup-follow st)
    (if (startup-files st)
        (progn (run-startup-command ed "follow") (run-startup-command ed "$"))
        (set-error-message ed "--follow needs a file")))
  (dolist (c (startup-commands st)) (run-startup-command ed c)))

(defun list-themes-and-exit (st)
  "lvi --themes: print the themes, with those the startup files define, and exit."
  (let* ((ed (make-instance 'editor :read-key-fn (lambda (ed) (declare (ignore ed)) +esc+)))
         (*editor* ed))
    ;; The startup files are read for the themes they define and the one they choose.
    (let ((*standard-output* (make-broadcast-stream)))
      (ignore-errors (load-init-files ed (startup-init st))))
    (dolist (theme *themes*)
      (format t "~:[ ~;*~] ~A~20T~A~%" (string= (theme-name theme) *theme*)
              (theme-name theme) (doc-summary (theme-doc theme))))
    (finish-output)
    (uiop:quit 0)))

(defun main (&optional (args (uiop:command-line-arguments)))
  (let* ((st (handler-case (parse-arguments args)
               (arg-error (e)
                 (format *error-output* "lvi: ~A~%Try lvi --help~%" e)
                 (uiop:quit 2))))
         (input nil))
    (when (startup-list-themes st) (list-themes-and-exit st))
    (when (and (startup-recover st) (null (startup-files st)))
      (format t "~{~A~%~}" (list-swap-files))
      (uiop:quit 0))
    (when (startup-stdin st)
      (setf input (read-standard-input))
      (unless (keys-from-terminal)
        (format *error-output* "lvi: no terminal to read keys from~%")
        (uiop:quit 1)))
    (setf (option :shell) (or (uiop:getenv "SHELL") "/bin/sh"))
    (when (and (startup-ex st) (/= 1 (sb-unix:unix-isatty 0)))
      (run-ex-script st))
    (unless (= 1 (sb-unix:unix-isatty 0))
      (format *error-output* "lvi: standard input is not a terminal (lvi - reads the text from it, lvi -e commands)~%")
      (uiop:quit 1))
    (setf (option :shell) (or (uiop:getenv "SHELL") "/bin/sh"))
    (let* ((out (sb-sys:make-fd-stream 1 :output t :buffering :full :external-format :utf-8))
           (term (make-instance 'terminal :out out))
           (*terminal* term)
           (ed (make-terminal-editor term))
           (*editor* ed))
      (setf (symbol-value '*editor*) ed
            *editor-thread* sb-thread:*current-thread*)
      (install-signal-handlers)
      (install-fatal-signal-handlers)
      (redirect-lisp-output)
      (terminal-start term)
      (unwind-protect
           (progn
             (set-screen-size ed (terminal-rows term) (terminal-cols term))
             ;; For the colours this terminal has: a saved image keeps its theme.
             (apply-theme)
             (run-startup ed st input)
             ;; With no startup files there is no history either: --clean leaves no trace.
             (unless (equal (startup-init st) "NONE") (ignore-errors (load-history ed)))
             (run-hooks ed :editor-start)
             (main-loop ed :ex (startup-ex st)))
        (ignore-errors (save-history ed))
        (terminal-stop term)))))

(defun toplevel ()
  "Entry point of the executable."
  (handler-case (main)
    (sb-sys:interactive-interrupt () (uiop:quit 130)))
  (uiop:quit 0))
