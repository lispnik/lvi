;;;; t/visual-tests.lisp
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :visual :in :lvi)
(in-suite :visual)

(test visual-char
  (check "|foo bar" "vld" "|o bar")
  (check "|foo bar" "vey$p" "foo barfo|o")
  (check "foo |bar" "vbd" "|ar")
  (check "|foo bar" "veU" "|FOO bar")
  (check "|foo bar" "vecX<Esc>" "|X bar"))

(test visual-line
  (check (nl "|a" "b" "c") "Vjd" "|c")
  (check (nl "|a" "b" "c") "VyGp" (nl "a" "b" "c" "|a"))
  (check (nl "|a" "b" "c") "Vj>" (nl (format nil "~C|a" #\Tab) (format nil "~Cb" #\Tab) "c"))
  (check (nl "|a" "b" "c") "VjJ" (nl "a| b" "c")))

(test visual-text-objects-and-swap
  (check "x(a |b c)y" "vi(d" "x(|)y")
  (check "foo |bar baz" "vawd" "foo |baz")
  (check "|abcd" "vllox" "|d"))

(test visual-ex-range
  (check (nl "|a" "a" "a") "Vj:s/a/b/<CR>" (nl "b" "|b" "a")))

(test visual-put-replaces-selection
  (check "|foo bar" "yiwwviwp" "foo fo|o")
  (check (nl "|one" "two") "yyjVp" (nl "one" "|one")))

(test visual-replace-char
  (check "|abc" "vlrx" "|xxc"))

(test visual-marks
  (let ((ed (run-keys (nl "|a" "b" "c") "Vj<Esc>")))
    (is (= 0 (lvi::offset-line (lvi:editor-buffer ed) (lvi::get-mark (lvi:editor-buffer ed) #\<))))
    (is (= 1 (lvi::offset-line (lvi:editor-buffer ed) (lvi::get-mark (lvi:editor-buffer ed) #\>))))))
