;;;; t/args-tests.lisp — the command line
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :args :in :lvi)
(in-suite :args)

(defun parse-args (&rest words) (lvi::parse-arguments words))

(test files-and-commands-keep-their-order
  (let ((st (parse-args "a" "+3" "-c" "set nu" "b" "+" "+/foo")))
    (is (equal '("a" "b") (lvi::startup-files st)))
    (is (equal '("3" "set nu" "$" "/foo") (lvi::startup-commands st)))))

(test flags-and-values
  (let ((st (parse-args "-R" "-b" "-n" "-o" "-t" "main" "-q" "errs" "-u" "rc" "--theme" "dark" "--follow" "log")))
    (is-true (lvi::startup-readonly st))
    (is-true (lvi::startup-hex st))
    (is-true (lvi::startup-noswap st))
    (is (eq :stacked (lvi::startup-windows st)))
    (is (equal "main" (lvi::startup-tag st)))
    (is (equal "errs" (lvi::startup-errors st)))
    (is (equal "rc" (lvi::startup-init st)))
    (is (equal "dark" (lvi::startup-theme st)))
    (is-true (lvi::startup-follow st))
    (is (equal '("log") (lvi::startup-files st))))
  (is (eq :side (lvi::startup-windows (parse-args "-O" "a" "b"))))
  (is (equal "NONE" (lvi::startup-init (parse-args "--clean"))))
  (is (equal "light" (lvi::startup-theme (parse-args "--theme=light")))))

(test themes-can-be-listed
  (is-true (lvi::startup-list-themes (parse-args "--themes")))
  (is (null (lvi::startup-list-themes (parse-args "--theme" "dark")))))

(test swank-takes-a-port-only-if-it-is-one
  (is (= 4005 (lvi::startup-swank (parse-args "--swank"))))
  (is (= 5000 (lvi::startup-swank (parse-args "--swank" "5000"))))
  (is (= 5001 (lvi::startup-swank (parse-args "--swank=5001"))))
  (let ((st (parse-args "--swank" "file.lisp")))
    (is (= 4005 (lvi::startup-swank st)))
    (is (equal '("file.lisp") (lvi::startup-files st)))))

(test double-dash-ends-the-options
  (let ((st (parse-args "a" "--" "-R" "+x" "--")))
    (is (equal '("a" "-R" "+x" "--") (lvi::startup-files st)))
    (is (null (lvi::startup-readonly st)))))

(test standard-input
  (is-true (lvi::startup-stdin (parse-args "-")))
  (signals lvi::arg-error (parse-args "-" "file"))
  (signals lvi::arg-error (parse-args "-" "--follow")))

(test what-is-not-an-option-is-refused
  (signals lvi::arg-error (parse-args "-Z"))
  (signals lvi::arg-error (parse-args "--frob"))
  (signals lvi::arg-error (parse-args "-c"))
  (signals lvi::arg-error (parse-args "--theme"))
  (is (search "-Z" (handler-case (parse-args "-Z") (lvi::arg-error (e) (princ-to-string e))))))

(test every-option-is-in-the-usage-and-described
  (let ((text (with-output-to-string (*standard-output*) (lvi::usage))))
    (dolist (arg lvi::*args*)
      (is (plusp (length (lvi::doc-summary (lvi::arg-doc arg)))))
      (is (search (lvi::arg-label arg) text))
      (is (search (lvi::doc-summary (lvi::arg-doc arg)) text)))
    (dolist (line (lvi::split-lines text))
      (is (<= (length line) 79) "too long: ~A" line))))

(test an-option-without-documentation-is-refused
  (flet ((refused (form)
           (handler-case (progn (macroexpand-1 form) nil)
             (error (e) (search "has no documentation" (princ-to-string e))))))
    (is-true (refused '(lvi:defarg "--frob" () (st) (print st))))
    (is-true (refused '(lvi:defarg "--frob" () (st) "" (print st))))
    (is (not (refused '(lvi:defarg "--frob" () (st) "Frob at startup." (print st)))))))

;;; Doing what was asked

(defmacro with-startup-files ((dir) &body body)
  `(let ((,dir (format nil "/tmp/lvi-args-~D-~D/" (sb-posix:getpid) (random 1000000))))
     (ensure-directories-exist ,dir)
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree (pathname ,dir) :validate t :if-does-not-exist :ignore))))

(defun spit (path text)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out))
  path)

(defun started (&rest words)
  "An editor after the startup the command line WORDS describe, reading no startup file."
  (let* ((ed (make-test-editor "|"))
         (lvi:*editor* ed))
    (lvi::run-startup ed (lvi::parse-arguments (cons "--clean" words)))
    ed))

(test a-window-for-each-file
  (with-startup-files (dir)
    (let* ((names (loop for n in '("a" "b" "c")
                        collect (spit (format nil "~A~A.txt" dir n) (format nil "~A~%" n))))
           (ed (apply #'started "-o" names)))
      (is (= 3 (length (lvi::editor-windows ed))))
      (is (string= "a" (lvi:buffer-string (lvi:editor-buffer ed))))
      ;; From the top: a, b, c.
      (run-keys nil "<C-w>j" :ed ed)
      (is (string= "b" (lvi:buffer-string (lvi:editor-buffer ed))))
      (run-keys nil "<C-w>j" :ed ed)
      (is (string= "c" (lvi:buffer-string (lvi:editor-buffer ed))))
      (let ((side (apply #'started "-O" names)))
        (is (= 3 (length (lvi::editor-windows side))))
        (run-keys nil "<C-w>l" :ed side)
        (is (string= "b" (lvi:buffer-string (lvi:editor-buffer side)))))
      ;; Without -o, one window.
      (is (<= (length (lvi::editor-windows (apply #'started names))) 1)))))

(test error-file-and-cfile
  (with-startup-files (dir)
    (let* ((src (spit (format nil "~Asrc.c" dir) (format nil "one~%two~%three~%")))
           (errs (spit (format nil "~Aerrs" dir)
                       (format nil "~A:3:2: error: bad~%noise~%~A:1: warning~%" src src)))
           (ed (started "-q" errs)))
      (is (= 2 (length (lvi::editor-matches ed))))
      (is (= 2 (lvi::cursor-line ed)))
      (is (= 1 (lvi::cursor-col ed)))
      (run-keys nil ":cnext<CR>" :ed ed)
      (is (= 0 (lvi::cursor-line ed)))
      (let ((ed (started)))
        (run-keys nil (format nil ":cfile ~A<CR>" errs) :ed ed)
        (is (= 2 (lvi::cursor-line ed)))
        (run-keys nil (format nil ":cfile ~Anone<CR>" dir) :ed ed)
        (is (search "cannot be read" (lvi::editor-message ed)))))))

(test no-swap-theme-and-follow
  (with-startup-files (dir)
    (let* ((log (spit (format nil "~Alog" dir) (format nil "one~%two~%three~%")))
           (ed (started "-n" "--theme" "dark" "--follow" log)))
      (is (null (lvi::option :swapfile)))
      (is (string-equal "dark" lvi::*theme*))
      (is-true (lvi::following-p (lvi:editor-buffer ed)))
      (is (= 2 (lvi::cursor-line ed)))
      (let ((lvi:*editor* ed)) (lvi::execute-ex-line ed "colorscheme default" :record nil))))
  (reset-options))

(test text-from-standard-input
  (let ((ed (make-test-editor "|")))
    (lvi::show-standard-input ed (lvi::encode-string (format nil "one~%two~%")))
    (is (string= (format nil "one~%two") (lvi:buffer-string (lvi:editor-buffer ed))))
    (is-true (lvi::buffer-modified-p (lvi:editor-buffer ed)))
    (is (null (lvi::buffer-pathname (lvi:editor-buffer ed))))
    (is (search "2 lines" (lvi::editor-message ed))))
  (let ((ed (make-test-editor "|")))
    (lvi::show-standard-input ed (lvi::encode-string ""))
    (is (not (lvi::buffer-modified-p (lvi:editor-buffer ed))))))
