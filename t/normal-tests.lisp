;;;; t/normal-tests.lisp — normal-mode motions, operators, registers, undo, repeat
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :normal :in :lvi)
(in-suite :normal)

(defun nl (&rest lines) (format nil "~{~A~^~%~}" lines))

(test word-motions
  (check "|foo bar baz" "w" "foo |bar baz")
  (check "|foo bar baz" "2w" "foo bar |baz")
  (check "|foo.bar baz" "w" "foo|.bar baz")
  (check "|foo.bar baz" "W" "foo.bar |baz")
  (check "foo bar |baz" "b" "foo |bar baz")
  (check "|foo bar" "e" "fo|o bar")
  (check "fo|o bar" "e" "foo ba|r")
  (check "foo b|ar" "ge" "fo|o bar")
  (check (nl "|foo" "" "bar") "w" (nl "foo" "|" "bar"))
  (check (nl "foo" "|" "bar") "w" (nl "foo" "" "|bar"))
  (check (nl "foo" "  |bar") "b" (nl "|foo" "  bar")))

(test word-motion-at-buffer-end
  (check "foo |bar" "w" "foo ba|r"))

(test line-motions
  (check "  foo b|ar" "0" "|  foo bar")
  (check "  foo b|ar" "^" "  |foo bar")
  (check "  |foo bar" "$" "  foo ba|r")
  (check "|abcdef" "4|" "abc|def")
  (check (nl "|one" "  two") "+" (nl "one" "  |two"))
  (check (nl "one" "  |two") "-" (nl "|one" "  two")))

(test vertical-motions-keep-column
  (check (nl "abc|def" "x" "abcdefg") "jj" (nl "abcdef" "x" "abc|defg"))
  (check (nl "ab|c" "abcdef") "$j" (nl "abc" "abcde|f")))

(test goto-lines
  (check (nl "|a" "b" "c") "G" (nl "a" "b" "|c"))
  (check (nl "a" "b" "|c") "gg" (nl "|a" "b" "c"))
  (check (nl "|a" "b" "c") "2G" (nl "a" "|b" "c")))

(test find-char
  (check "|a,b,c" "f," "a|,b,c")
  (check "|a,b,c" "2f," "a,b|,c")
  (check "|a,b,c" "f,;" "a,b|,c")
  (check "|a,b,c" "t," "|a,b,c")
  (check "|a,b,c" "lt,;" "a,|b,c")
  (check "a,b,|c" "F," "a,b|,c")
  (check "a,b,|c" "F,," "a,b|,c"))

(test match-pair
  (check "|(a (b) c)" "%" "(a (b) c|)")
  (check "(a (b) c|)" "%" "|(a (b) c)")
  (check (nl "|{" "  x" "}") "%" (nl "{" "  x" "|}")))

(test paragraph-motions
  (check (nl "|a" "b" "" "c") "}" (nl "a" "b" "|" "c"))
  (check (nl "a" "" "c" "|d") "{" (nl "a" "|" "c" "d")))

(test delete-operators
  (check "foo |bar baz" "dw" "foo |baz")
  (check "foo |bar" "dw" "foo| ")
  (check "foo |bar baz" "d2w" "foo| ")
  (check "foo |bar baz" "2dw" "foo| ")
  (check "|foo bar" "de" "| bar")
  (check "foo b|ar" "d$" "foo |b")
  (check "foo b|ar" "D" "foo |b")
  (check "foo b|ar" "d0" "|ar")
  (check "a(b|cd)e" "di(" "a(|)e")
  (check "a(b|cd)e" "da(" "a|e")
  (check "x \"hi |there\" y" "di\"" "x \"|\" y")
  (check "foo |bar baz" "daw" "foo |baz")
  (check "foo |bar baz" "diw" "foo | baz"))

(test dw-does-not-join-lines
  (check (nl "foo |bar" "baz") "dw" (nl "foo| " "baz")))

(test linewise-deletes
  (check (nl "one" "|two" "three") "dd" (nl "one" "|three"))
  (check (nl "one" "two" "|three") "dd" (nl "one" "|two"))
  (check (nl "|one" "two" "three") "2dd" "|three")
  (check (nl "|one" "two" "three") "dj" "|three")
  (check (nl "one" "two" "|three") "dk" "|one")
  (check (nl "|one") "dd" "|")
  (check (nl "|one" "two" "three") "dG" "|"))

(test exclusive-motion-becomes-linewise
  ;; d} from the start of a paragraph deletes whole lines
  (check (nl "|a" "b" "" "c") "d}" (nl "|" "c")))

(test change-operators
  (check "foo |bar baz" "cwxx<Esc>" "foo x|x baz")
  (check "foo |bar baz" "cexx<Esc>" "foo x|x baz")
  (check "foo b|ar" "C!<Esc>" "foo b|!")
  (check (nl "one" "  |two" "three") "ccnew<Esc>" (nl "one" "ne|w" "three"))
  (check "|abc" "sX<Esc>" "|Xbc")
  (check "|abc" "2sX<Esc>" "|Xc")
  (check "a(b|cd)e" "ci(X<Esc>" "a(|X)e"))

(test cw-on-blank-and-last-char
  (check "fo|o bar" "cwX<Esc>" "fo|X bar"))

(test yank-and-put
  (check "|foo bar" "ywP" "foo| foo bar")
  (check "|foo bar" "yiw$p" "foo barfo|o")
  (check (nl "|one" "two") "yyjp" (nl "one" "two" "|one"))
  (check (nl "|one" "two") "yyP" (nl "|one" "one" "two"))
  (check (nl "|one" "two") "ddp" (nl "two" "|one"))
  (check "|ab" "xp" "b|a")
  (check "|abc" "3p" "|abc")
  (check "|ab" "yl3p" "aaa|ab"))

(test named-registers
  (check (nl "|one" "two") "\"ayyj\"ap" (nl "one" "two" "|one"))
  (check (nl "|one" "two") "\"_ddp" "|two"))

(test x-and-X
  (check "a|bc" "x" "a|c")
  (check "ab|c" "x" "a|b")
  (check "a|bc" "X" "|bc")
  (check "|abc" "5x" "|"))

(test replace-and-tilde
  (check "|abc" "rx" "|xbc")
  (check "|abc" "3rx" "xx|x")
  (check "|abc" "~" "A|bc")
  (check "|abc" "3~" "AB|C")
  (check "|abcd" "g~iw" "|ABCD")
  (check "|abcd" "gUU" "|ABCD")
  (check "|ABcd" "guiw" "|abcd"))

(test join-lines
  (check (nl "|foo" "  bar") "J" "foo| bar")
  (check (nl "|a" "b" "c") "3J" "a b| c")
  (check (nl "|foo" ")") "J" "foo|)")
  (check (nl "|foo" "  bar") "gJ" "foo|  bar"))

(test shift-operators
  (check (nl "|a" "b") ">>" (nl (format nil "~C|a" #\Tab) "b"))
  (check (nl "|a" "b") ">j" (nl (format nil "~C|a" #\Tab) (format nil "~Cb" #\Tab)))
  (check (format nil "~C|a" #\Tab) "<<" "|a"))

(test shiftwidth-with-expandtab
  (is (string= "    |a"
               (keys "|a" ">>" :setup (lambda (e) (declare (ignore e))
                                        (setf (lvi:option :expandtab) t (lvi:option :shiftwidth) 4))))))

(test undo-redo
  (check "|abc" "xxu" "|bc")
  (check "|abc" "xxuu" "|abc")
  (check "|abc" "xxuu<C-r>" "|bc")
  (check "foo |bar" "cwxyz<Esc>u" "foo |bar"))

(test dot-repeat
  (check "|a b c d" "dw." "|c d")
  (check "|a b c d" "dw2." "|d")
  (check "|foo foo" "cwbar<Esc>w." "bar ba|r")
  (check (nl "|a" "b" "c") "Ax<Esc>j.j." (nl "ax" "bx" "c|x"))
  (check "|abc" "x.." "|"))

(test counts-on-insert
  (check "|" "3ia<Esc>" "aa|a")
  (check "|x" "2oy<Esc>" (nl "x" "y" "|y")))

(test marks-motions
  (check (nl "|one" "two" "three") "majjd'a" "|")
  (check (nl "o|ne" "two") "majd`a" "o|wo")
  (check (nl "|a" "b" "c") "G''" (nl "|a" "b" "c")))

(test search-motions
  (check "|foo bar foo" "/foo<CR>" "foo bar |foo")
  (check "|foo bar foo" "/foo<CR>n" "|foo bar foo")
  (check "foo bar |foo" "?bar<CR>" "foo |bar foo")
  (check "|foo bar foo" "*" "foo bar |foo")
  (check "|foo bar baz" "d/baz<CR>" "|baz")
  (check (nl "|one" "two" "three") "/thr<CR>" (nl "one" "two" "|three")))

(test search-wraps-and-reports
  (let ((ed (run-keys "foo |bar foo" "/foo<CR>/foo<CR>")))
    (is (string= "|foo bar foo" (result ed)))
    (is (search "BOTTOM" (message ed)))))

(test search-not-found-is-an-error
  (let ((ed (run-keys "|abc" "/zzz<CR>")))
    (is (search "Pattern not found" (message ed)))
    (is (lvi::editor-message-error ed))))

(test search-offset
  (check "|xx foobar" "/foo/e<CR>" "xx fo|obar"))

(test macros
  (check (nl "|a" "b" "c") "qqA!<Esc>jq2@q" (nl "a!" "b!" "c|!"))
  (check (nl "|1" "2" "3") "qaA.<Esc>jq@a@@" (nl "1." "2." "3|."))
  ;; A recursive macro stops at the first failing motion.
  (check (nl "|a" "b" "c") "qqqqqI-<Esc>j@qq@q" (nl "-a" "-b" "|-c")))

(test increment
  (check "x |9 y" "<C-a>" "x 1|0 y")
  (check "|x 5" "3<C-x>" "x |2")
  (check "|-1" "<C-a>" "|0"))

(test failed-motion-aborts-operator
  (check "|abc" "dfz" "|abc"))

(test operator-with-text-objects
  (check (nl "a" "" "|b" "c" "" "d") "dap" (nl "a" "" "|d"))
  (check (nl "a" "" "|b" "c" "" "d") "dip" (nl "a" "" "|" "d"))
  (check "f(a, (b|), c)" "d2i(" "f(|)")
  (check (nl "(" "  |x" ")") "di(" (nl "(" "|)")))

(test escape-cancels-operator
  (check "|abc" "d<Esc>x" "|bc"))
