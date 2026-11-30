;;;; t/sform-tests.lisp — :sgrep and :sreplace
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :sform :in :lvi)
(in-suite :sform)

(defun matched-texts (pattern text)
  (mapcar (lambda (f) (lvi::sform-text text f)) (lvi::sform-matches pattern text)))

(defun rewrite (pattern template text)
  (let ((ed (make-test-editor (concatenate 'string "|" text))))
    (run-keys nil (format nil ":sreplace ~A => ~A<CR>" pattern template) :ed ed)
    (values (lvi:buffer-string (lvi:editor-buffer ed)) (message ed))))

(test reading-structure
  (let* ((s "(a 'b #'c \"d e)\" ; x)
  #\\( ,@(f) #(1 2)) tail")
         (forms (lvi::parse-sforms s)))
    (is (= 2 (length forms)))
    (is (equal '("a" "'b" "#'c" "\"d e)\"" "#\\(" ",@(f)" "#(1 2)")
               (mapcar (lambda (f) (lvi::sform-text s f)) (lvi::sform-children (first forms)))))
    (is (string= "tail" (lvi::sform-text s (second forms)))))
  (is (= 1 (length (lvi::parse-sforms "#| (a |# (b) ; (c)")))))

(test matching
  (is (equal '("(if a b nil)") (matched-texts "(if ?c ?x nil)" "(foo (if a b nil) (if a b c))")))
  ;; Layout, case and comments do not matter.
  (is (equal 1 (length (matched-texts "(if ?c ?x nil)" "(IF  (p x) ; test
    (progn 1 2)
  NIL)"))))
  ;; The same name twice is the same text.
  (is (equal '("(eq x x)") (matched-texts "(eq ?a ?a)" "(list (eq x y) (eq x x))")))
  (is (equal '("(eq (f 1) (f  1))") (matched-texts "(eq ?a ?a)" "(eq (f 1) (f  1))")))
  ;; Rest variables take none, some or all.
  (is (equal '("(progn)" "(progn a)" "(progn a b)") (matched-texts "(progn ?body...)" "(progn) (progn a) (progn a b)")))
  (is (equal '("(f 1 2 :key k)") (matched-texts "(f ?_... :key ?k)" "(f 1 2 :key k) (f 1 2)")))
  ;; Strings are exact, prefixes are part of the shape.
  (is (equal '("(g \"A\")") (matched-texts "(g \"A\")" "(g \"a\") (g \"A\")")))
  (is (equal '("(h 'x)") (matched-texts "(h '?v)" "(h x) (h 'x) (h #'x)")))
  ;; Nested matches are all found, outermost first.
  (is (equal '("(not (not a))" "(not a)") (matched-texts "(not ?x)" "(not (not a))"))))

(test rewriting
  (is (string= "(when a b)" (rewrite "(if ?c ?x nil)" "(when ?c ?x)" "(if a b nil)")))
  (is (string= "(foo (when a b) (if a b c))"
               (rewrite "(if ?c ?x nil)" "(when ?c ?x)" "(foo (if a b nil) (if a b c))")))
  ;; What a variable matched is put back as written.
  (is (string= "(when (p   x) \"s  s\")" (rewrite "(if ?c ?x nil)" "(when ?c ?x)" "(if (p   x) \"s  s\" nil)")))
  ;; Inner matches are rewritten inside outer ones.
  (is (string= "(when a (when b c))"
               (rewrite "(if ?c ?x nil)" "(when ?c ?x)" "(if a (if b c nil) nil)")))
  (multiple-value-bind (text msg) (rewrite "(not (not ?x))" "?x" "(list (not (not a)) (not (not (not (not b)))))")
    (is (string= "(list a b)" text))
    (is (string= "3 forms rewritten" msg)))
  ;; A rest variable with nothing leaves no gap.
  (is (string= "(progn) (progn a b)" (rewrite "(let () ?body...)" "(progn ?body...)" "(let ()) (let () a b)")))
  (is (string= "(setf (car x) 1)" (rewrite "(rplaca ?c ?v)" "(setf (car ?c) ?v)" "(rplaca x 1)")))
  (is (string= "(f 'x)" (rewrite "(g (quote ?v))" "(f '?v)" "(g (quote x))"))))

(test rewriting-keeps-layout
  ;; The body moves two columns left with the form that holds it.
  (is (string= (format nil "(defun f ()~%  (when (ready-p)~%    (progn~%      (go))))")
               (rewrite "(if ?c ?x nil)" "(when ?c ?x)"
                        (format nil "(defun f ()~%  (if (ready-p)~%      (progn~%        (go))~%      nil))"))))
  ;; Comments and forms that do not match stay as they are.
  (is (string= (format nil ";; keep (if a b nil)~%(when a b)~%(other   thing)")
               (rewrite "(if ?c ?x nil)" "(when ?c ?x)"
                        (format nil ";; keep (if a b nil)~%(if a b nil)~%(other   thing)")))))

(test rewriting-is-one-undo-step-and-takes-a-range
  (let ((ed (make-test-editor (format nil "|(if a b nil)~%(if c d nil)~%(if e f nil)"))))
    (run-keys nil ":2,3sreplace (if ?c ?x nil) => (when ?c ?x)<CR>" :ed ed)
    (is (string= (format nil "(if a b nil)~%(when c d)~%(when e f)") (lvi:buffer-string (lvi:editor-buffer ed))))
    (is (= 1 (lvi::cursor-line ed)))
    (run-keys nil "u" :ed ed)
    (is (string= (format nil "(if a b nil)~%(if c d nil)~%(if e f nil)") (lvi:buffer-string (lvi:editor-buffer ed))))))

(test errors
  (is (search "No form matches" (nth-value 1 (rewrite "(zz ?a)" "?a" "(if a b nil)"))))
  (is (search "not in the pattern" (nth-value 1 (rewrite "(if ?a ?b nil)" "(when ?q)" "(if a b nil)"))))
  (is (search "Usage" (message (run-keys "|(a)" ":sreplace (a)<CR>"))))
  (is (search "must be one form" (message (run-keys "|(a)" ":sgrep a b<CR>")))))

(test sgrep-fills-the-match-list
  (let ((ed (make-test-editor (format nil "|(defun f (x)~%  (if x 1 nil))~%~%(defun g (y)~%  (list (if y~%            2~%            nil)))"))))
    (run-keys nil ":sgrep (if ?c ?x nil)<CR>" :ed ed)
    (is (= 2 (length (lvi::editor-matches ed))))
    (is (= 1 (lvi::cursor-line ed)))
    (is (= 2 (lvi::cursor-col ed)))
    (run-keys nil ":cnext<CR>" :ed ed)
    (is (= 4 (lvi::cursor-line ed)))
    (is (= 8 (lvi::cursor-col ed)))
    (run-keys nil ":sgrep! (defun ?name ?args ?body...)<CR>" :ed ed)
    (is (eq :list (lvi::buffer-kind (lvi:editor-buffer ed))))
    (is (search "2 forms like" (lvi:buffer-string (lvi:editor-buffer ed))))))
