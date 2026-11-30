;;;; t/quickfix-tests.lisp — :grep and :make
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :quickfix :in :lvi)
(in-suite :quickfix)

(defmacro with-grep-files ((dir a b) &body body)
  `(with-temp-dir (,dir)
     (let ((,a (namestring (merge-pathnames "a.txt" ,dir)))
           (,b (namestring (merge-pathnames "b.txt" ,dir))))
       (declare (ignorable ,a ,b))
       (write-octets ,a (octets (format nil "alpha~%a needle here~%gamma~%")))
       (write-octets ,b (octets (format nil "one~%two~%  the needle~%four~%another needle~%")))
       ,@body)))

(defun current-file (ed)
  (file-namestring (lvi::buffer-pathname (lvi:editor-buffer ed))))

(test grep-fills-the-match-list
  (with-grep-files (dir a b)
    (let ((ed (make-test-editor "|")))
      (run-keys nil (format nil ":e ~A<CR>:4<CR>:grep needle ~A ~A<CR>" b a b) :ed ed)
      (is (= 3 (length (lvi::editor-matches ed))))
      (is (string= "a.txt" (current-file ed)))
      (is (= 1 (lvi::cursor-line ed)))
      (is (search "1 of 3" (message ed)))
      (run-keys nil ":cn<CR>" :ed ed)
      (is (string= "b.txt" (current-file ed)))
      (is (= 2 (lvi::cursor-line ed)))
      (run-keys nil ":cnext<CR>" :ed ed)
      (is (= 4 (lvi::cursor-line ed)))
      (run-keys nil ":cn<CR>" :ed ed)
      (is (string= "No more matches" (message ed)))
      (run-keys nil ":cp<CR>" :ed ed)
      (is (= 2 (lvi::cursor-line ed)))
      (run-keys nil ":cfirst<CR>" :ed ed)
      (is (string= "a.txt" (current-file ed)))
      (run-keys nil ":clast<CR>" :ed ed)
      (is (and (string= "b.txt" (current-file ed)) (= 4 (lvi::cursor-line ed))))
      (run-keys nil ":cc 2<CR>" :ed ed)
      (is (= 2 (lvi::cursor-line ed)))
      ;; ^T goes back to where :grep was typed.
      (run-keys nil ":cfirst<CR><C-t>" :ed ed)
      (is (and (string= "b.txt" (current-file ed)) (= 3 (lvi::cursor-line ed)))))))

(test grep-list-window
  (with-grep-files (dir a b)
    (let ((ed (make-test-editor "|scratch")))
      (run-keys nil (format nil ":grep! needle ~A ~A<CR>" a b) :ed ed)
      (is (eq :list (lvi::buffer-kind (lvi:editor-buffer ed))))
      (let ((lines (lvi::split-lines (lvi:buffer-string (lvi:editor-buffer ed)))))
        (is (= 4 (length lines)))
        (is (search "3 matches" (first lines)))
        (is (search "a.txt:2  a needle here" (second lines)))
        (is (search "b.txt:5  another needle" (fourth lines))))
      (run-keys nil "jj<CR>" :ed ed)
      (is (string= "b.txt" (current-file ed)))
      (is (= 4 (lvi::cursor-line ed)))
      (run-keys nil ":clist<CR>" :ed ed)
      (is (eq :list (lvi::buffer-kind (lvi:editor-buffer ed)))))))

(test grep-the-current-file
  (with-grep-files (dir a b)
    (let ((ed (make-test-editor "|")))
      (run-keys nil (format nil ":e ~A<CR>:grep needle %<CR>" b) :ed ed)
      (is (= 2 (length (lvi::editor-matches ed))))
      (is (= 2 (lvi::cursor-line ed)))
      ;; A % inside the pattern is the pattern's own.
      (is (string= "a%b c" (lvi::expand-file-words ed "a%b c")))
      (is (string= (format nil "x ~A" b) (lvi::expand-file-words ed "x %"))))))

(test grep-without-a-match
  (with-grep-files (dir a b)
    (let ((ed (make-test-editor "|scratch")))
      (run-keys nil (format nil ":grep nothing-like-this ~A ~A<CR>" a b) :ed ed)
      (is (string= "No match: nothing-like-this" (subseq (message ed) 0 27)))
      (is (lvi::editor-message-error ed))
      (run-keys nil ":grep<CR>" :ed ed)
      (is (search "Usage: grep" (message ed)))
      (run-keys nil (format nil ":grep needle ~Amissing.txt<CR>" (namestring dir)) :ed ed)
      (is (search "missing.txt" (message ed)) "grep's own complaint is shown")
      (run-keys nil ":cn<CR>" :ed ed)
      (is (search "No matches" (message ed))))))

(test grep-with-columns
  (with-grep-files (dir a b)
    (let ((ed (make-test-editor "|")))
      ;; A program that reports file:line:column:text, as ripgrep --vimgrep does.
      (setf (lvi::option :grepprg) (format nil "printf '%s:2:3:needle here\\n' ~A #" a))
      (run-keys nil ":grep x<CR>" :ed ed)
      (is (= 1 (lvi::cursor-line ed)))
      (is (= 2 (lvi::cursor-col ed)))
      (is (search "the only one" (message ed))))))

(test make-collects-errors
  (with-grep-files (dir a b)
    (let ((ed (make-test-editor "|scratch")))
      (setf (lvi::option :makeprg)
            (format nil "printf 'cc -c thing\\n~A:3:1: error: no gamma\\nnote: not a place\\n~A:1: warning: one\\n'; exit 2 #"
                    a b))
      (run-keys nil ":make<CR>" :ed ed)
      (is (= 2 (length (lvi::editor-matches ed))))
      (is (string= "a.txt" (current-file ed)))
      (is (= 2 (lvi::cursor-line ed)))
      (is (search "error: no gamma" (message ed)))
      (run-keys nil ":cn<CR>" :ed ed)
      (is (string= "b.txt" (current-file ed)))
      (is (search "exit 2, 2 places" (lvi::editor-match-title ed))))))

(test make-with-nothing-to-jump-to
  (let ((ed (make-test-editor "|scratch")))
    (setf (lvi::option :makeprg) "true")
    (run-keys nil ":make<CR>" :ed ed)
    (is (string= "true: done" (message ed)))
    (setf (lvi::option :makeprg) "echo built; echo fine; exit 3 #")
    (run-keys nil ":make all<CR>" :ed ed)
    (is (equal '("built" "fine") (subseq (lvi::editor-long-message ed) 0 2)))
    (is (search "exit 3" (third (lvi::editor-long-message ed))))))

(test control-c-stops-make
  (let ((lvi::*poll-seconds* 0)
        (ed (make-test-editor "|scratch"))
        (start (get-internal-real-time)))
    (setf (lvi::option :makeprg) "sleep 30")
    (run-keys nil ":make<CR>" :ed ed :setup (interrupt-after 3))
    (is (string= "Interrupted" (message ed)))
    (is (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10))))
