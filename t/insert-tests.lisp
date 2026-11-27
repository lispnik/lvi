;;;; t/insert-tests.lisp — insert and replace modes
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :insert :in :lvi)
(in-suite :insert)

(test insert-entry-points
  (check "a|bc" "iX<Esc>" "a|Xbc")
  (check "a|bc" "aX<Esc>" "ab|Xc")
  (check "  a|bc" "IX<Esc>" "  |Xabc")
  (check "a|bc" "AX<Esc>" "abc|X")
  (check (nl "|a" "b") "oX<Esc>" (nl "a" "|X" "b"))
  (check (nl "a" "|b") "OX<Esc>" (nl "a" "|X" "b"))
  (check "|" "aX<Esc>" "|X"))

(test insert-newline-and-backspace
  (check "ab|c" "i<CR><Esc>" (nl "ab" "|c"))
  (check (nl "ab" "|c") "i<BS><Esc>" "a|bc")
  (check "abc|" "A<BS><BS><Esc>" "|a"))

(test autoindent
  (is (string= (nl "  foo" "  ba|r")
               (keys "  fo|o" "A<CR>bar<Esc>"
                     :setup (lambda (e) (declare (ignore e)) (setf (lvi:option :autoindent) t)))))
  (is (string= (nl "  foo" "  |x")
               (keys "  fo|o" "ox<Esc>"
                     :setup (lambda (e) (declare (ignore e)) (setf (lvi:option :autoindent) t))))))

(test insert-control-keys
  (check "|" "afoo bar<C-w><Esc>" "foo| ")
  (check "|" "afoo bar<C-u><Esc>" "|")
  (check "|" "a<C-v><C-a><Esc>" (format nil "|~C" (code-char 1)))
  (check "|xyz" "yiwA <C-r>\"<Esc>" "xyz xy|z"))

(test insert-ctrl-t-ctrl-d
  (is (string= "   | a"
               (keys "|a" "i<C-t><Esc>"
                     :setup (lambda (e) (declare (ignore e))
                              (setf (lvi:option :shiftwidth) 4 (lvi:option :expandtab) t))))))

(test replace-mode
  (check "|abcd" "Rxy<Esc>" "x|ycd")
  (check "a|b" "Rxyz<Esc>" "axy|z")
  (check "|abcd" "Rxy<BS><Esc>" "|xbcd"))

(test dot-repeats-insert
  (check "|a" "ix<Esc>." "|xxa")
  (check "|ab" "ax<Esc>l." "axb|x"))

(test last-insert-register
  (let ((ed (run-keys "|" "ihello<Esc>")))
    (is (string= "hello" (lvi::reg-text (lvi:register-get ed #\.))))))
