;;;; main.lisp — startup, the main loop, the executable entry point
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun usage ()
  (format t "usage: lvi [options] [file ...]
  +N         start at line N
  +          start at the last line
  +/pattern  start at the first match of pattern
  -c cmd     run ex command cmd after loading the first file
  -R         readonly
  -b         open the first file in the hex view
  -u file    use file instead of ~~/.exrc (NONE for none)
  -r         list swap files; with a file, recover it
  --swank [PORT]  start a Swank server (default port 4005)
  --version  print version and exit
"))

(defun lvi-version ()
  (or (ignore-errors (asdf:component-version (asdf:find-system "lvi" nil))) "0.1.0"))

(defun parse-arguments (args)
  "Returns a plist (:files :commands :readonly :init)."
  (let ((files '()) (commands '()) (readonly nil) (init :default) (recover nil) (swank nil) (hex nil))
    (loop while args do
      (let ((a (pop args)))
        (cond ((string= a "--version") (format t "lvi ~A~%" (lvi-version)) (uiop:quit 0))
              ((or (string= a "-h") (string= a "--help")) (usage) (uiop:quit 0))
              ((string= a "-R") (setf readonly t))
              ((string= a "-b") (setf hex t))
              ((string= a "-r") (setf recover t))
              ((string= a "--swank")
               (setf swank (if (and args (every #'digit-char-p (first args)))
                               (parse-integer (pop args))
                               4005)))
              ((string= a "-c") (push (or (pop args) "") commands))
              ((string= a "-u") (setf init (or (pop args) "NONE")))
              ((string= a "--") (setf files (append (reverse args) files) args nil))
              ((string= a "+") (push "$" commands))
              ((and (plusp (length a)) (char= (char a 0) #\+)) (push (subseq a 1) commands))
              (t (push a files)))))
    (list :files (nreverse files) :commands (nreverse commands) :readonly readonly :init init
          :recover recover :swank swank :hex hex)))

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
                    (t (return k)))))))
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
          (editor-suspend-fn ed)
          (lambda ()
            (terminal-stop term)
            (sb-posix:kill (sb-posix:getpid) sb-posix:sigstop)
            (terminal-start term)
            (setf (editor-redraw-full ed) t)))
    ed))

(defun main-loop (ed)
  (catch 'quit-editor
    (loop (editor-step ed))))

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

(defun main (&optional (args (uiop:command-line-arguments)))
  (let ((options (parse-arguments args)))
    (when (and (getf options :recover) (null (getf options :files)))
      (format t "~{~A~%~}" (list-swap-files))
      (uiop:quit 0))
    (unless (= 1 (sb-unix:unix-isatty 0))
      (format *error-output* "lvi: standard input is not a terminal~%")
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
             (load-init-files ed (getf options :init))
             (when (getf options :readonly) (setf (option :readonly) t))
             (let ((files (getf options :files)))
               (setf (editor-files ed) files)
               (when files
                 (handler-case (progn (edit-file ed (first files))
                                      (when (getf options :hex) (switch-buffer-mode ed t))
                                      (when (getf options :recover) (recover-buffer ed)))
                   (vi-error (e) (set-error-message ed (vi-error-message e))))))
             (unless (getf options :files) (choose-swap-path ed))
             (when (getf options :swank)
               (handler-case (set-message ed "Swank server listening on port ~D"
                                          (start-swank-server (getf options :swank)))
                 (error (e) (set-error-message ed (format nil "Swank: ~A" e)))))
             (dolist (c (getf options :commands))
               (handler-case (with-interruption (ed) (execute-ex-line ed (if (and (plusp (length c)) (char= (char c 0) #\/))
                                                      c c)
                                              :record nil))
                 (vi-error (e) (set-error-message ed (or (vi-error-message e) "")))))
             (run-hooks ed :editor-start)
             (main-loop ed))
        (terminal-stop term)))))

(defun toplevel ()
  "Entry point of the executable."
  (handler-case (main)
    (sb-sys:interactive-interrupt () (uiop:quit 130)))
  (uiop:quit 0))
