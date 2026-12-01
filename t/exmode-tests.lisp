;;;; t/exmode-tests.lisp — ex mode
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :exmode :in :lvi)
(in-suite :exmode)

(defun ex-session (text &rest lines)
  "Run LINES in ex mode on a buffer of TEXT. Returns (values editor printed all-ok):
PRINTED is what was shown, a list of lines, errors marked with a leading !."
  (let* ((ed (make-test-editor text))
         (lvi:*editor* ed)
         (printed '())
         (ok (catch 'lvi::quit-editor
               (lvi::ex-mode-loop ed
                                  (lambda (prompt) (declare (ignore prompt)) (pop lines))
                                  (lambda (line error)
                                    (push (if error (concatenate 'string "!" line) line) printed))))))
    (values ed (nreverse printed) ok)))

(test commands-run-and-print
  (multiple-value-bind (ed printed ok) (ex-session (lines "|one" "two" "three") "2p" "%s/o/0/g" "1,2p")
    (is-true ok)
    (is (string= (lines "0ne" "tw0" "three") (text-of ed)))
    (is (equal "two" (first printed)))
    (is (equal '("0ne" "tw0") (last printed 2)))
    (is (null (lvi::editor-ex-mode ed)))))

(test enter-and-addresses-show-lines
  (multiple-value-bind (ed printed) (ex-session (lines "|one" "two" "three") "" "$" "1" "/thr/" "" )
    (declare (ignore ed))
    (is (equal '("two" "three" "one" "three" "!At the last line") printed))))

(test errors-are-reported-and-the-session-goes-on
  (multiple-value-bind (ed printed ok) (ex-session "|one" "frobnicate" "s/one/two/")
    (is (null ok))
    (is (string= "two" (text-of ed)))
    (is (char= #\! (char (first printed) 0)))))

(test visual-leaves-ex-mode
  (multiple-value-bind (ed printed) (ex-session (lines "|one" "two") "visual" "2d")
    (declare (ignore printed))
    ;; The line after :visual was never read.
    (is (string= (lines "one" "two") (text-of ed)))))

(test append-insert-and-change-take-lines
  (multiple-value-bind (ed) (ex-session (lines "|one" "two") "1a" "after one" "more" "." "1i" "top" "." "$c" "last" ".")
    (is (string= (lines "top" "one" "after one" "more" "last") (text-of ed))))
  (is (string= (lines "new" "one") (text-of (ex-session "|one" "0a" "new" "."))))
  ;; Into an empty buffer, and a change to nothing deletes.
  (is (string= (lines "a" "b") (text-of (ex-session "|" "a" "a" "b" "."))))
  (is (string= (lines "one" "three") (text-of (ex-session (lines "|one" "two" "three") "2c" "."))))
  ;; One undo for each.
  (multiple-value-bind (ed) (ex-session "|one" "a" "x" "y" "." "u")
    (is (string= "one" (text-of ed))))
  ;; Outside ex mode there is nowhere to read from.
  (let ((ed (run-keys "|one" ":a<CR>")))
    (is (search "ex mode" (lvi::editor-message ed)))
    (is (string= "one" (text-of ed)))))

(test q-enters-ex-mode-through-the-host
  (let* ((ed (make-test-editor "|one"))
         (entered nil))
    (setf (lvi::editor-ex-mode-fn ed) (lambda (e) (declare (ignore e)) (setf entered t)))
    (run-keys nil "Q" :ed ed)
    (is-true entered))
  (let ((ed (run-keys "|one" "Q")))
    (is (search "no ex mode" (lvi::editor-message ed)))))

(test the-option-and-the-address-test
  (is-true (lvi::startup-ex (lvi::parse-arguments '("-e" "file"))))
  (signals lvi::arg-error (lvi::parse-arguments '("-e" "-")))
  (is-true (lvi::address-only-p "5"))
  (is-true (lvi::address-only-p ".+2"))
  (is-true (lvi::address-only-p "/foo bar/"))
  (is-true (lvi::address-only-p "'a"))
  (is (null (lvi::address-only-p "5d")))
  (is (null (lvi::address-only-p "p")))
  (is (null (lvi::address-only-p ""))))
