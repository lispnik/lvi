;;;; t/ex-tests.lisp — ex addresses and commands
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :ex :in :lvi)
(in-suite :ex)

(defun lines (&rest l) (format nil "~{~A~^~%~}" l))

(test goto-and-addresses
  (check (lines "|a" "b" "c") ":3<CR>" (lines "a" "b" "|c"))
  (check (lines "|a" "b" "c") ":$<CR>" (lines "a" "b" "|c"))
  (check (lines "a" "b" "|c") ":.-1<CR>" (lines "a" "|b" "c"))
  (check (lines "|a" "b" "c") ":/c/<CR>" (lines "a" "b" "|c"))
  (check (lines "a" "b" "|c") ":?a?<CR>" (lines "|a" "b" "c"))
  (check (lines "|a" "b" "c") "jma:1<CR>:'a<CR>" (lines "a" "|b" "c")))

(test delete-yank-put
  (check (lines "|a" "b" "c" "d") ":2,3d<CR>" (lines "a" "|d"))
  (check (lines "|a" "b" "c" "d") ":%d<CR>" "|")
  (check (lines "|a" "b" "c" "d") ":2d 2<CR>" (lines "a" "|d"))
  (check (lines "|a" "b") ":1y<CR>:$pu<CR>" (lines "a" "b" "|a"))
  (check (lines "|a" "b") ":2y x<CR>:0put x<CR>" (lines "|b" "a" "b"))
  (check (lines "|a" "b" "c") ":1;+1d<CR>" (lines "|c")))

(test move-and-copy
  (check (lines "|a" "b" "c") ":1m$<CR>" (lines "b" "c" "|a"))
  (check (lines "a" "b" "|c") ":m0<CR>" (lines "|c" "a" "b"))
  (check (lines "|a" "b" "c") ":1,2m3<CR>" (lines "c" "a" "|b"))
  (check (lines "|a" "b") ":1t.<CR>" (lines "a" "|a" "b"))
  (check (lines "|a" "b") ":1,2co$<CR>" (lines "a" "b" "a" "|b")))

(test substitute
  (check "|foo foo" ":s/foo/bar/<CR>" "|bar foo")
  (check "|foo foo" ":s/foo/bar/g<CR>" "|bar bar")
  (check (lines "|a1" "a2" "a3") ":%s/a/b/<CR>" (lines "b1" "b2" "|b3"))
  (check "|john smith" ":s/\\(\\w\\+\\) \\(\\w\\+\\)/\\2, \\u\\1/<CR>" "|smith, John")
  (check "|abc" ":s/b/[&]/<CR>" "|a[b]c")
  (check "|abc" ":s/b/\\U&x\\E!/<CR>" "|aBX!c")
  (check "|a,b" ":s/,/\\r/<CR>" (lines "a" "|b"))
  (check "|a/b" ":s#/#-#<CR>" "|a-b")
  (check "|aaa" ":s/a/b/g<CR>u" "|aaa"))

(test substitute-repeat-and-tilde
  (check (lines "|ab" "ab") ":s/a/x/<CR>j:&<CR>" (lines "xb" "|xb"))
  (check (lines "|ab" "ab") ":s/a/x/<CR>j&" (lines "xb" "|xb"))
  (check "|a b" ":s/a/xy/<CR>:s/b/~~/<CR>" "|xy xyxy"))

(test substitute-not-found
  (let ((ed (run-keys "|abc" ":s/z/y/<CR>")))
    (is (search "Pattern not found" (message ed))))
  (check "|abc" ":s/z/y/e<CR>" "|abc"))

(test substitute-confirm
  (check "|a a a" ":s/a/b/gc<CR>yny" "|b a b"))

(test global
  (check (lines "|a1" "b" "a2" "c") ":g/a/d<CR>" (lines "b" "|c"))
  (check (lines "|a1" "b" "a2" "c") ":v/a/d<CR>" (lines "a1" "|a2"))
  (check (lines "|a1" "b" "a2") ":g!/a/d<CR>" (lines "a1" "|a2"))
  (check (lines "|1" "2" "3") ":g/^/m0<CR>" (lines "|3" "2" "1"))
  (check (lines "|x" "y") ":g/./s/$/!/<CR>" (lines "x!" "|y!"))
  (check (lines "|ab" "cd") ":g/./normal Ax<CR>" (lines "abx" "cd|x")))

(test global-undo-is-one-step
  (check (lines "|a1" "b" "a2" "c") ":g/a/d<CR>u" (lines "|a1" "b" "a2" "c")))

(test normal-command
  (check (lines "|a" "b") ":%normal I- <CR>" (lines "- a" "-| b"))
  (check "|abc" ":normal x<CR>" "|bc")
  (check "|abc" ":normal ifoo<CR>" "fo|oabc"))

(test join-and-shift
  (check (lines "|a" "b" "c") ":1,3j<CR>" "a b| c")
  (check (lines "|a" "b") ":j<CR>" "a| b")
  (check (lines "|a" "b") ":>|><CR>" (lines (format nil "~C~C|a" #\Tab #\Tab) "b"))
  (check (lines "|a" "b") ":%><CR>" (lines (format nil "~C|a" #\Tab) (format nil "~Cb" #\Tab))))

(test bar-separates-commands
  (check (lines "|a" "b" "c") ":1d|$d<CR>" "|b"))

(test set-options
  (let ((ed (run-keys "|x" ":set ts=4 sw=2 ai nows<CR>")))
    (declare (ignore ed))
    (is (= 4 (lvi:option :tabstop)))
    (is (= 2 (lvi:option :shiftwidth)))
    (is (eq t (lvi:option :autoindent)))
    (is (null (lvi:option :wrapscan))))
  (run-keys "|x" ":set invai<CR>:set ai!<CR>")
  (is (null (lvi:option :autoindent)))
  (let ((ed (run-keys "|x" ":set bogus<CR>")))
    (is (search "Unknown option" (message ed)))))

(test mappings
  (check "|abc" ":map Q dd<CR>Q" "|")
  (check "|abc" ":map! jj <lt>Esc><CR>ixjjx" "|abc")
  (check "|abc" ":noremap x l<CR>x" "a|bc"))

(test undo-redo-commands
  (check "|abc" "x:undo<CR>" "|abc")
  (check "|abc" "x:u<CR>:redo<CR>" "|bc"))

(test print-and-equals
  (let ((ed (run-keys (lines "|a" "b" "c") ":=<CR>")))
    (is (string= "3" (message ed))))
  (let ((ed (run-keys (lines "|a" "b" "c") ":%p<CR>")))
    (is (equal '("a" "b" "c") (lvi::editor-long-message ed)))))

(test unknown-command
  (let ((ed (run-keys "|x" ":frobnicate<CR>")))
    (is (search "Not an editor command" (message ed)))))

(test filter-and-read-shell
  (check (lines "|c" "b" "a") ":%!sort<CR>" (lines "|a" "b" "c"))
  (check (lines "|c" "b" "a") "!Gsort<CR>" (lines "|a" "b" "c"))
  (check "|x" ":r !echo hi<CR>" (lines "x" "|hi")))

(test write-and-edit-files
  (let* ((dir (uiop:ensure-directory-pathname
               (format nil "/tmp/lvi-test-~D" (random 1000000 (make-random-state t)))))
         (path (namestring (merge-pathnames "a.txt" dir))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (let ((ed (run-keys "|hello" (format nil ":w ~A<CR>" path))))
             (is (string= (format nil "hello~%") (uiop:read-file-string path)))
             (is (not (lvi::buffer-modified-p (lvi:editor-buffer ed))))
             (run-keys nil "Aa<Esc>:w<CR>" :ed ed)
             (is (string= (format nil "helloa~%") (uiop:read-file-string path))))
           (is (string= "|helloa" (keys "|x" (format nil ":e ~A<CR>" path))))
           (let ((ed (run-keys "|x" (format nil "x:e ~A<CR>" path))))
             (is (search "No write since last change" (message ed)))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(test quit-guards-modified-buffer
  (let ((ed (run-keys "|x" "x:q<CR>")))
    (is (search "No write since last change" (message ed)))))

(test set-with-escaped-spaces
  (run-keys "|x" ":set stl=%l\\ of\\ %L ts=4<CR>")
  (is (string= "%l of %L" (lvi:option :statusline)))
  (is (= 4 (lvi:option :tabstop))))
