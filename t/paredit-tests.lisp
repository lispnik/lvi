;;;; t/paredit-tests.lisp — slurp, barf, raise, splice, wrap, moving elements
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :paredit :in :lvi)
(in-suite :paredit)

(defmacro lisp-check (text keys expected)
  `(check ,text ,(concatenate 'string ":set lisp<CR>" keys) ,expected))

(test slurp-forward
  (lisp-check "(a |b) c d" ">)" "(a |b c) d")
  (lisp-check "(a |b) c d" "2>)" "(a |b c d)")
  (lisp-check "(a |b) c d" ">)." "(a |b c d)")
  (lisp-check "|(a b) (c d) e" ">)" "|(a b (c d)) e")
  (lisp-check "(x (a |b) 'c)" ">)" "(x (a |b 'c))")
  (lisp-check "(|) foo" ">)" "|(foo)")
  (lisp-check (format nil "(a |b)~%c") ">)" (format nil "(a |b~%c)"))
  (let ((ed (run-keys "(x (a |b))" ":set lisp<CR>>)")))
    (is (string= "Nothing after the list to take in" (message ed)))))

(test barf-forward
  (lisp-check "(a |b c) d" "<)" "(a |b) c d")
  (lisp-check "(|a b c) d" "2<)" "(|a) b c d")
  (lisp-check "(a b |c)" "<)" "(a |b) c")
  (lisp-check "(|a)" "<)" "|() a")
  (let ((ed (run-keys "(|)" ":set lisp<CR><)")))
    (is (string= "The list is empty" (message ed)))))

(test slurp-backward
  (lisp-check "a b (|c d)" "<(" "a (b |c d)")
  (lisp-check "a b (|c d)" "2<(" "(a b |c d)")
  (lisp-check "a 'b |(c d)" "<(" "a |('b c d)")
  (lisp-check "x '(|c d)" "<(" "'(x |c d)"))

(test barf-backward
  (lisp-check "(a b |c) d" ">(" "a (b |c) d")
  (lisp-check "(|a b c) d" ">(" "a |(b c) d")
  (lisp-check "(a|)" ">(" "a |()"))

(test move-element
  (lisp-check "(|a b c)" ">e" "(b |a c)")
  (lisp-check "(|a b c)" "2>e" "(b c |a)")
  (lisp-check "(a b |c)" "<e" "(a |c b)")
  (lisp-check "(a (b |x) c)" ">e" "(a (b |x) c)")
  (lisp-check "(a |(b x) c)" ">e" "(a c |(b x))")
  (lisp-check "(foo ba|r baz)" ">e" "(foo baz ba|r)")
  (let ((ed (run-keys "(a |b)" ":set lisp<CR>>e")))
    (is (string= "This is the last element" (message ed)))))

(test raise-splice-wrap
  (lisp-check "(a (b |c d))" "gr" "(a |c)")
  (lisp-check "(when x (foo |(bar 1) 2))" "gr" "(when x |(bar 1))")
  (lisp-check "(a '(b |c))" "gr" "(a |c)")
  (lisp-check "(a (b |c d) e)" "gs" "(a b |c d e)")
  (lisp-check "(a |(b c) e)" "gs" "(a |b c e)")
  (lisp-check "(a |foo b)" "gw" "(a |(foo) b)")
  (lisp-check "(a |(b c) e)" "gw" "(a |((b c)) e)")
  (lisp-check "(a (b |c d))" "gru" "(a (b |c d))"))

(test brackets-in-strings-are-not-structure
  (lisp-check "(a |b) \"c)\" d" ">)" "(a |b \"c)\") d"))

(test without-lisp-they-are-operator-and-motion
  ;; >) shifts to the next sentence; > still takes other motions and itself.
  (check (format nil "|one. two~%three") ">)" (format nil "	|one. two~%three"))
  (check (format nil "|one~%two~%three") ">j" (format nil "	|one~%	two~%three"))
  (check (format nil "|one~%two") ">>" (format nil "	|one~%two"))
  (check (format nil "|one~%two~%three") ":set lisp<CR>>j" (format nil "	|one~%	two~%three"))
  (check (format nil "|(one)~%two") ":set lisp<CR>>>" (format nil "	|(one)~%two"))
  (check "one |two three" ">e" "	|one two three")
  (let ((ed (run-keys "a |b" "gr")))
    (is (string= "Only with 'lisp' set" (message ed)))))
