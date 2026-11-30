;;;; t/extra-tests.lisp — block visual, U, abbreviations, = and gq, macros with
;;;; special keys, swap files, the Swank server and client
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :extra :in :lvi)
(in-suite :extra)

;;; Blockwise visual

(test block-delete-yank-put
  (check (nl "|abcd" "efgh" "ijkl") "<C-v>jld" (nl "|cd" "gh" "ijkl"))
  (check (nl "|abcd" "efgh") "l<C-v>jlyP" (nl "a|bcbcd" "efgfgh"))
  (check (nl "|abcd" "efgh") "<C-v>jlyGo<Esc>p" (nl "abcd" "efgh" "|ab" "ef"))
  (check (nl "|a	b" "cdefghijk") "l<C-v>jd" (nl "a|b" "ck")))

(test block-insert-append-change
  (check (nl "|abcd" "efgh" "ijkl") "l<C-v>jjIXX<Esc>" (nl "a|XXbcd" "eXXfgh" "iXXjkl"))
  (check (nl "|abcd" "ef" "ijkl") "ll<C-v>jj$AZ<Esc>" (nl "abcd|Z" "efZ" "ijklZ"))
  (check (nl "|abcd" "ef" "ijkl") "ll<C-v>jjlAZ<Esc>" (nl "abcd|Z" "ef  Z" "ijklZ"))
  (check (nl "|abcd" "efgh") "<C-v>jlcQ<Esc>" (nl "|Qcd" "Qgh")))

(test block-replace-and-case
  (check (nl "|abcd" "efgh") "<C-v>jlrx" (nl "|xxcd" "xxgh"))
  (check (nl "|abcd" "efgh") "<C-v>jl~" (nl "|ABcd" "EFgh"))
  (check (nl "|abcd" "efgh") "l<C-v>jlD" (nl "|a" "e")))

(test block-register-is-blockwise
  (let ((ed (run-keys (nl "|abcd" "efgh") "<C-v>jly")))
    (is (lvi::reg-block (lvi:register-get ed #\")))
    (is (string= (nl "ab" "ef") (lvi::reg-text (lvi:register-get ed #\"))))))

(test block-selection-highlight
  (let ((ed (make-test-editor (nl "|abcd" "efgh") :rows 4 :cols 20)))
    (setf (lvi::visual-start ed) (cons 0 1) (lvi::visual-mode ed) :block)
    (lvi:set-cursor ed 1 2)
    (let ((g (lvi::render ed)))
      (is (equal '(0 1 1 0) (loop for c below 4 collect (aref (lvi::grid-attrs g) c))))
      (is (equal '(0 1 1 0) (loop for c from 20 below 24 collect (aref (lvi::grid-attrs g) c)))))))

;;; U

(test line-undo
  (check "ab|c" "xxU" "|abc")
  (check "ab|c" "xxUU" "|a")
  (check "ab|c" "xxUu" "|a")
  (check (nl "|ab" "cd") "xjxkU" (nl "b" "|cd")))

;;; Abbreviations

(test abbreviations
  (check "|" ":ab teh the<CR>iteh cat<Esc>" "the ca|t")
  (check "|" ":ab teh the<CR>itehx <Esc>" "tehx| ")
  (check "|" ":ab teh the<CR>:una teh<CR>iteh <Esc>" "teh| "))

;;; = and gq

(test lisp-indentation
  (check (nl "|(defun foo (x)" "(let ((y 1)" "(z 2))" "(+ x" "y z)))") ":set lisp<CR>=G"
         (nl "|(defun foo (x)" "  (let ((y 1)" (format nil "~C(z 2))" #\Tab) "    (+ x" "       y z)))"))
  (check (nl "|(foo :a 1" ":b 2)") ":set lisp<CR>=j" (nl "|(foo :a 1" "     :b 2)"))
  (check (nl "|(list \"a (\"" "b)") ":set lisp<CR>=j" (nl "|(list \"a (\"" "      b)")))

(test lisp-indentation-with-expandtab
  (is (string= (nl "(when x" "  |(foo))")
               (keys (nl "|(when x" "(foo))") ":set lisp et<CR>==j=="))))

(test bracket-indentation
  (check (nl "|int f() {" "x;" "if (a) {" "y;" "}" "}") "=G"
         (nl "|int f() {" (format nil "~Cx;" #\Tab) (format nil "~Cif (a) {" #\Tab)
             (format nil "~C~Cy;" #\Tab #\Tab) (format nil "~C}" #\Tab) "}")))

(test equalprg
  (check (nl "|b" "a") ":set ep=sort<CR>=j" (nl "|a" "b")))

(test format-text
  (check (nl "|aaa bbb ccc ddd eee" "fff ggg") ":set tw=10<CR>gqj" (nl "aaa bbb" "ccc ddd" "eee fff" "|ggg"))
  (check (nl "|;; aaa bbb ccc ddd" ";; eee fff") ":set tw=12<CR>gqip" (nl ";; aaa bbb" ";; ccc ddd" "|;; eee fff"))
  (check (nl "|a b" "" "c d") ":set tw=3<CR>gqG" (nl "a b" "" "|c d"))
  (check (nl "|one two three") ":set tw=8<CR>Vgq" (nl "one two" "|three")))

;;; Macros with special keys

(test macro-records-arrow-keys
  (check (nl "|ab" "cd" "ef") "qqA!<Esc><Down>q@q" (nl "ab!" "cd!" "e|f"))
  (let ((ed (run-keys "|x" "qai<Left>y<Esc>q")))
    (is (search "<Left>" (lvi::keys-string (map 'list #'lvi::decode-key (lvi::reg-text (lvi:register-get ed #\a))))))))

;;; Swap files

(defmacro with-swap-dir ((dir) &body body)
  `(with-temp-dir (,dir)
     (let ((lvi::*swap-directory* (namestring (merge-pathnames "swap/" ,dir))))
       ,@body)))

(test swap-write-recover-cycle
  (with-swap-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (with-open-file (o path :direction :output) (write-line "original" o))
      ;; Session 1 changes the file and "crashes" after writing its swap file.
      (let ((ed (make-test-editor "")))
        (lvi::edit-file ed path)
        (run-keys nil "Achanged<Esc>" :ed ed)
        (is (lvi::write-swap ed))
        (is (string-suffix-p ".swp" (lvi::editor-swap-path ed)))
        (let ((info (lvi::read-swap (lvi::editor-swap-path ed))))
          (is (string= "originalchanged" (getf info :text)))
          (is (= (sb-posix:getpid) (getf info :pid)))))
      ;; Session 2 sees the swap file, uses .swo, and recovers.
      (let ((ed (make-test-editor "")))
        (lvi::edit-file ed path)
        (is (string-suffix-p ".swo" (lvi::editor-swap-path ed)))
        (is (search "swap file" (lvi::editor-message ed)))
        (run-keys nil ":recover<CR>" :ed ed)
        (is (string= "originalchanged" (lvi:buffer-string (lvi:editor-buffer ed))))
        (is (lvi::buffer-modified-p (lvi:editor-buffer ed)))
        ;; Writing removes the swap file.
        (run-keys nil ":w<CR>" :ed ed)
        (lvi::swap-after-command ed)
        (is (null (directory (merge-pathnames "swap/*.*" dir))))))))

(test swap-after-many-changes
  (with-swap-dir (dir)
    (let ((path (namestring (merge-pathnames "g.txt" dir))))
      (let ((ed (make-test-editor "")))
        (lvi::edit-file ed path)
        (dotimes (i (1+ lvi::+swap-changes+))
          (run-keys nil "ix<Esc>" :ed ed)
          (lvi::swap-after-command ed))
        (is (probe-file (uiop:parse-native-namestring (lvi::editor-swap-path ed))))))))

(defun string-suffix-p (suffix s)
  (and (>= (length s) (length suffix)) (string= suffix s :start2 (- (length s) (length suffix)))))

;;; Swank server and client

(defun pump (ed predicate &optional (timeout 10))
  (loop with deadline = (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
        do (lvi::run-remote-calls ed)
           (when (funcall predicate) (return t))
           (when (> (get-internal-real-time) deadline) (return nil))
           (sleep 0.02)))

(defun repl-type (ed text)
  (let* ((repl (lvi::current-repl ed))
         (b (lvi::repl-buffer repl)))
    (lvi:buffer-replace b (lvi:buffer-length b) (lvi:buffer-length b) text)
    (lvi::repl-submit ed)
    (pump ed (lambda () (and (not (lvi::repl-busy repl)) (null (lvi::repl-debug repl)))))))

(defun repl-text (ed) (lvi:buffer-string (lvi::repl-buffer (lvi::current-repl ed))))

(defvar *test-swank-port* nil)

(defun ensure-test-swank ()
  (or *test-swank-port*
      (setf *test-swank-port*
            (let ((lvi::*swank-port* nil)) (lvi::start-swank-server 0)))))

(test swank-repl-round-trip
  (let* ((port (ensure-test-swank))
         (ed (make-test-editor "|source text"))
         (lvi:*editor* ed))
    (setf (symbol-value 'lvi:*editor*) ed
          lvi::*editor-thread* sb-thread:*current-thread*)
    (unwind-protect
         (progn
           (lvi::repl-connect ed "127.0.0.1" port)
           (is-true (pump ed (lambda () (not (lvi::repl-busy (lvi::current-repl ed))))))
           (is (lvi::repl-buffer-p ed))
           (is (search "CL-USER> " (repl-text ed)))
           ;; Evaluation with output and multiple values.
           (repl-type ed "(progn (princ \"hi\") (values 1 2))")
           (is (search (format nil "hi~%1~%2~%CL-USER> ") (repl-text ed)))
           ;; Incomplete input is not complete.
           (is (not (lvi::input-complete-p "(foo")))
           (is (lvi::input-complete-p "(foo \")\")"))
           ;; Package changes update the prompt.
           (repl-type ed "(in-package :swank)")
           (is (string= "SWANK" (lvi::conn-package (lvi::repl-connection (lvi::current-repl ed)))))
           (repl-type ed "(in-package :cl-user)")
           ;; The debugger: an error shows restarts; "abort" leaves it.
           (let ((repl (lvi::current-repl ed)))
             (let ((b (lvi::repl-buffer repl)))
               (lvi:buffer-replace b (lvi:buffer-length b) (lvi:buffer-length b) "(error \"boom\")"))
             (lvi::repl-submit ed)
             (is-true (pump ed (lambda () (lvi::repl-debug repl))))
             (is (search "boom" (repl-text ed)))
             (is (search "[1] CL-USER> " (repl-text ed)))
             (repl-type ed "abort")
             (is (search "Evaluation aborted" (repl-text ed))))
           ;; Code evaluated remotely can call back into the editor.
           (repl-type ed "(lvi:in-editor (lvi:set-message lvi:*editor* \"from swank\") 42)")
           (is (string= "from swank" (lvi::editor-message ed)))
           (is (search (format nil "42~%") (repl-text ed)))
           ;; Back to the source buffer and :eval from it.
           (run-keys nil "<C-^>" :ed ed)
           (is (not (lvi::repl-buffer-p ed)))
           (lvi:buffer-replace (lvi:editor-buffer ed) 0 (lvi:buffer-length (lvi:editor-buffer ed)) "(+ 40 2)")
           (run-keys nil ":eval<CR>" :ed ed)
           (is-true (pump ed (lambda () (equal "=> 42" (lvi::editor-message ed))))))
      (setf lvi::*editor-thread* nil)
      (when (lvi::current-repl ed)
        (lvi::swank-close (lvi::repl-connection (lvi::current-repl ed)))))))

(test repl-enter-in-insert-mode
  (let* ((port (ensure-test-swank))
         (ed (make-test-editor "|"))
         (lvi:*editor* ed))
    (setf (symbol-value 'lvi:*editor*) ed lvi::*editor-thread* sb-thread:*current-thread*)
    (unwind-protect
         (progn
           (lvi::repl-connect ed "127.0.0.1" port)
           (pump ed (lambda () (not (lvi::repl-busy (lvi::current-repl ed)))))
           ;; Enter on an unbalanced form inserts a newline; on a balanced one submits.
           (run-keys nil "GA(list 1<CR>2)<CR><Esc>" :ed ed)
           (is-true (pump ed (lambda () (search (format nil "(1 2)~%CL-USER> ") (repl-text ed)))))
           (is (search (format nil "(list 1~%2)") (repl-text ed))))
      (setf lvi::*editor-thread* nil)
      (lvi::swank-close (lvi::repl-connection (lvi::current-repl ed))))))

(test parse-swank-messages
  (multiple-value-bind (obj) (lvi::parse-sexp "(:return (:ok (\"out\" \"3\")) 7)")
    (is (equal '(:return (:ok ("out" "3")) 7) obj)))
  (let ((obj (lvi::parse-sexp "(:debug 1 1 (\"boom\" \"SIMPLE-ERROR\" nil) ((\"ABORT\" \"x\")) ((0 \"(F)\")) (swank-io-package::foo))")))
    (is (eq :debug (first obj)))
    (is (equal "boom" (first (fourth obj)))))
  (is (equal "a\"b" (lvi::parse-sexp "\"a\\\"b\""))))

(test repl-read-line-goes-through-the-editor
  (let* ((port (ensure-test-swank))
         (ed (make-test-editor "|"))
         (lvi:*editor* ed))
    (setf (symbol-value 'lvi:*editor*) ed lvi::*editor-thread* sb-thread:*current-thread*)
    (unwind-protect
         (let ((repl nil))
           (lvi::repl-connect ed "127.0.0.1" port)
           (setf repl (lvi::current-repl ed))
           (pump ed (lambda () (not (lvi::repl-busy repl))))
           (is (eq :listener (lvi::conn-mode (lvi::repl-connection repl))))
           (let ((b (lvi::repl-buffer repl)))
             (lvi:buffer-replace b (lvi:buffer-length b) (lvi:buffer-length b) "(string-upcase (read-line))"))
           (lvi::repl-submit ed)
           (is-true (pump ed (lambda () (lvi::repl-reply repl))))
           (repl-type ed "hello there")
           (is (search "\"HELLO THERE\"" (repl-text ed))))
      (setf lvi::*editor-thread* nil)
      (lvi::swank-close (lvi::repl-connection (lvi::current-repl ed))))))

;;; Hooks and :execute

(test execute-splices-lisp
  (check (nl "|a" "b" "c" "d") ":execute \"normal \" (+ 1 2) \"j\"<CR>" (nl "a" "b" "c" "|d"))
  (check "|foo" ":exe \"s/foo/\" (string-upcase \"bar\") \"/\"<CR>" "|BAR")
  (check (nl "|a" "b") ":exe \"2d\" \"|\" \"1d\"<CR>" "|")
  (let ((ed (run-keys "|x" ":exe (car 5)<CR>")))
    (is (search "LIST" (or (message ed) "")))))

(test autocmd-runs-ex-commands
  (unwind-protect
       (with-temp-dir (dir)
         (let ((path (namestring (merge-pathnames "h.txt" dir))))
           (with-open-file (o path :direction :output) (write-line "x   " o))
           ;; Strip trailing blanks before writing *.txt files.
           (let ((ed (run-keys "|" (format nil ":au BufWritePre *.txt %s/\\s\\+$//e<CR>:e ~A<CR>:w<CR>" path))))
             (declare (ignore ed))
             (is (string= (format nil "x~%") (uiop:read-file-string path))))
           ;; Patterns that don't match do nothing.
           (let ((ed (run-keys "|" (format nil ":au! BufWritePre<CR>:au BufWritePre *.c %s/x/y/<CR>:e ~A<CR>:w<CR>" path))))
             (declare (ignore ed))
             (is (string= (format nil "x~%") (uiop:read-file-string path))))))
    (run-keys "|" ":au!<CR>")))

(test defhook-insert-events
  (unwind-protect
       (progn
         (lvi:defhook count-inserts :insert-leave (ed)
           "Say which line insert mode was left on."
           (lvi:set-message ed "left insert on line ~D" (1+ (lvi:cursor-line ed))))
         (let ((ed (run-keys (nl "a" "|b") "ix<Esc>")))
           (is (string= "left insert on line 2" (message ed)))))
    (lvi:remove-hook 'count-inserts)))

(test failing-hook-reports-error
  (unwind-protect
       (progn
         (lvi:defhook broken :insert-enter (ed)
           "A hook that fails, to see that the editor carries on."
           (error "oops"))
         (let ((ed (run-keys "|a" "ix<Esc>")))
           (is (string= "|xa" (result ed)))))
    (lvi:remove-hook 'broken)))

(test autocmd-listing
  (unwind-protect
       (let ((ed (run-keys "|" ":au InsertLeave * echo<CR>:au<CR>")))
         (is (some (lambda (l) (search "InsertLeave" l))
                   (cons (or (message ed) "") (lvi::editor-long-message ed)))))
    (run-keys "|" ":au!<CR>")))
