;;;; t/interrupt-tests.lisp — stopping a long command with ^C
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :interrupt :in :lvi)
(in-suite :interrupt)

(defun interrupt-after (n)
  "A setup function: the editor sees ^C the Nth time it asks."
  (lambda (ed)
    (let ((asked 0))
      (setf (lvi::editor-interrupt-fn ed)
            (lambda (e) (declare (ignore e)) (>= (incf asked) n))))))

(defmacro with-eager-polling (&body body)
  `(let ((lvi::*poll-seconds* 0)) ,@body))

(test interrupt-stops-global
  (with-eager-polling
    (let* ((text (format nil "|~{~A~^~%~}" (loop repeat 500 collect "x")))
           (ed (run-keys text ":g/x/s//y/<CR>" :setup (interrupt-after 100)))
           (lines (lvi::split-lines (lvi:buffer-string (lvi:editor-buffer ed)))))
      (is (string= "Interrupted" (message ed)))
      (is (lvi::editor-message-error ed))
      (is (find "y" lines :test #'string=) "some lines were changed")
      (is (find "x" lines :test #'string=) "and some were not")
      (is (= 500 (length lines)))
      ;; What was done is one undo step.
      (setf (lvi::editor-interrupt-fn ed) nil)
      (run-keys nil "u" :ed ed)
      (is (every (lambda (l) (string= l "x")) (lvi::split-lines (lvi:buffer-string (lvi:editor-buffer ed))))))))

(test interrupt-not-seen-without-a-terminal
  (with-eager-polling
    (let ((ed (run-keys (format nil "|~{~A~^~%~}" (loop repeat 50 collect "x")) ":g/x/s//y/<CR>")))
      (is (not (find #\x (lvi:buffer-string (lvi:editor-buffer ed))))))))

(test interrupt-stops-a-macro-that-calls-itself
  (with-eager-polling
    (let ((ed (make-test-editor "|")))
      (lvi::register-store ed #\q (format nil "ix~C@q" (code-char 27)) nil)
      (run-keys nil "@q" :ed ed :setup (interrupt-after 20))
      (is (string= "Interrupted" (message ed)))
      (is (plusp (length (lvi:buffer-string (lvi:editor-buffer ed)))))
      (is (eq :normal (lvi::editor-mode ed)))
      (is (null (lvi::editor-sources ed))))))

(test interrupt-stops-a-search-of-a-large-file
  (with-lazy-files (dir :chunk 4096)
    (with-eager-polling
      (let ((path (namestring (merge-pathnames "big.txt" dir))))
        (with-open-file (o path :direction :output)
          (dotimes (i 20000) (format o "line ~D~%" i)))
        (let ((ed (make-test-editor "|")))
          (run-keys nil (format nil ":e ~A<CR>" path) :ed ed)
          (is (= 20000 (lvi::line-count (lvi:editor-buffer ed))))
          (run-keys nil "/nothing like this<CR>" :ed ed :setup (interrupt-after 3))
          (is (string= "Interrupted" (message ed)))
          (is (= 0 (lvi::cursor-line ed)))
          ;; Without ^C the same search runs to its end.
          (setf (lvi::editor-interrupt-fn ed) nil)
          (run-keys nil "/line 19999<CR>" :ed ed)
          (is (= 19999 (lvi::cursor-line ed))))))))

(test interrupt-while-loading-leaves-nothing-behind
  (with-lazy-files (dir :chunk 4096)
    (with-eager-polling
      (let ((path (namestring (merge-pathnames "big.txt" dir))))
        (with-open-file (o path :direction :output)
          (dotimes (i 200000) (format o "line ~D~%" i)))
        (let ((ed (make-test-editor "|keep")))
          (run-keys nil (format nil ":e ~A<CR>" path) :ed ed :setup (interrupt-after 2))
          (is (search "Interrupted" (message ed)))
          (is (string= "keep" (lvi:buffer-string (lvi:editor-buffer ed))) "still in the buffer it was in")
          (is (null (remove-if-not (lambda (n) (search ".base" n)) (swap-files dir)))
              "the unfinished private copy is gone"))))))

(test writing-is-not-interrupted
  (with-lazy-files (dir :chunk 4096)
    (with-eager-polling
      (let ((path (namestring (merge-pathnames "big.txt" dir))))
        (with-open-file (o path :direction :output)
          (dotimes (i 5000) (format o "line ~D~%" i)))
        (let ((ed (make-test-editor "|")))
          (run-keys nil (format nil ":e ~A<CR>" path) :ed ed)
          (run-keys nil "xu~:w<CR>" :ed ed :setup (lambda (ed) (setf (lvi::editor-interrupt-fn ed) (constantly t))))
          (is (search "written" (message ed)))
          (is (= 5000 (with-open-file (in path) (loop while (read-line in nil) count t)))))))))

(test terminal-sees-control-c-in-typed-ahead-input
  (multiple-value-bind (rd wr) (sb-posix:pipe)
    (unwind-protect
         (let ((term (make-instance 'lvi::terminal :out (make-broadcast-stream))))
           (setf (slot-value term 'lvi::in-fd) rd)
           (flet ((send (&rest bytes)
                    (let ((v (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
                      (sb-sys:with-pinned-objects (v)
                        (sb-unix:unix-write wr (sb-sys:vector-sap v) 0 (length v))))))
             (is (not (lvi::terminal-interrupt-p term)) "nothing typed")
             (send 97 98)
             (is (not (lvi::terminal-interrupt-p term)))
             ;; What was typed ahead is still there to be read as keys.
             (is (eql #\a (lvi::terminal-read-key term)))
             (send 99)
             (is (not (lvi::terminal-interrupt-p term)))
             (is (eql #\b (lvi::terminal-read-key term)))
             (is (eql #\c (lvi::terminal-read-key term)))
             (send 120 3 121)
             (is (lvi::terminal-interrupt-p term))
             (is (not (lvi::terminal-input-pending-p term)) "typed-ahead keys go with the ^C")))
      (sb-posix:close rd)
      (sb-posix:close wr))))
