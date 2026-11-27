;;;; t/regex-tests.lisp — vi pattern translation
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :regex :in :lvi)
(in-suite :regex)

(defun vi-match (pattern string)
  (reset-options)
  (let ((m (cl-ppcre:scan-to-strings (lvi::compile-pattern pattern) string)))
    m))

(test magic-basics
  (is (equal "abc" (vi-match "a.c" "xabcx")))
  (is (equal "aaa" (vi-match "a*" "aaab")))
  (is (equal "b" (vi-match "[b-d]" "ab")))
  (is (null (vi-match "a+" "abc+")) "+ is literal")
  (is (equal "a+" (vi-match "a+" "xa+")))
  (is (equal "aa" (vi-match "a\\+" "aa")))
  (is (equal "(x)" (vi-match "(x)" "f(x)"))))

(test groups-and-alternation
  (is (equal "foobar" (vi-match "\\(foo\\|baz\\)bar" "xfoobar")))
  (is (equal "abab" (vi-match "\\(ab\\)\\1" "abab")))
  (is (equal "aaa" (vi-match "a\\{3}" "aaaa"))))

(test word-boundaries
  (is (equal "is" (vi-match "\\<is\\>" "this is")))
  (is (null (vi-match "\\<is\\>" "this"))))

(test anchors
  (is (equal "ab" (vi-match "^ab" "abab")))
  (is (null (vi-match "^b" "ab")))
  (is (equal "b$x" (vi-match "b$x" "ab$x")) "$ is literal mid-pattern")
  (is (equal "a^" (vi-match "a^" "a^"))))

(test leading-star-literal
  (is (equal "*" (vi-match "*" "a*b"))))

(test nomagic
  (reset-options)
  (setf (lvi:option :magic) nil)
  (is (equal "a.c" (cl-ppcre:scan-to-strings (lvi::compile-pattern "a.c") "abc a.c")))
  (is (equal "abc" (cl-ppcre:scan-to-strings (lvi::compile-pattern "a\\.c") "abc")))
  (reset-options))

(test case-flags
  (is (equal "FOO" (vi-match "\\cfoo" "FOO")))
  (reset-options)
  (setf (lvi:option :ignorecase) t (lvi:option :smartcase) t)
  (is (equal "FOO" (cl-ppcre:scan-to-strings (lvi::compile-pattern "foo") "FOO")))
  (is (null (cl-ppcre:scan-to-strings (lvi::compile-pattern "Foo") "FOO")))
  (reset-options))

(test posix-class
  (is (equal "123" (vi-match "[[:digit:]]*" "123a"))))
