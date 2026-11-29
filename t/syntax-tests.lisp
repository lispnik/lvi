;;;; t/syntax-tests.lisp — highlighting, bracket matching, tags and xref lists
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :syntax :in :lvi)
(in-suite :syntax)

(defun lex (line &optional (state 0))
  "Attributes of LINE as a list, and the state after it."
  (reset-options)
  (let ((attrs (make-array (length line) :element-type 'fixnum :initial-element 0)))
    (let ((end (lvi::lisp-lex-line line state attrs)))
      (values (coerce attrs 'list) end))))

(defun attr-at (line text &optional (state 0))
  "Attribute of the first character of TEXT within LINE."
  (nth (search text line) (lex line state)))

(defun lisp-editor (text &rest args)
  (let ((ed (apply #'make-test-editor text args)))
    (setf (lvi:option :lisp) t)
    ed))

(test lexer-tokens
  (let ((line "(defun foo (x &key y) \"doc\" (list :a #\\( x)) ; note"))
    (is (= lvi::+attr-form+ (attr-at line "defun")))
    (is (= lvi::+attr-definition+ (attr-at line "foo")))
    (is (= 0 (attr-at line "x &key")))
    (is (= lvi::+attr-keyword+ (attr-at line "&key")))
    (is (= lvi::+attr-string+ (attr-at line "\"doc\"")))
    (is (= lvi::+attr-string+ (attr-at line "doc")))
    (is (= 0 (attr-at line "list")))
    (is (= lvi::+attr-keyword+ (attr-at line ":a")))
    (is (= lvi::+attr-string+ (attr-at line "#\\(")))
    (is (= lvi::+attr-comment+ (attr-at line "; note")))
    (is (= lvi::+attr-comment+ (attr-at line "note")))
    (is (= 0 (nth-value 1 (lex line)))))
  ;; A semicolon or quote inside a string or character literal changes nothing.
  (is (= lvi::+attr-string+ (attr-at "(f \"a ; b\")" "; b")))
  (is (= 0 (nth-value 1 (lex "(f #\\\" x)"))))
  (is (= 0 (attr-at "(f #\\; x)" " x")))
  (is (= lvi::+attr-keyword+ (attr-at "(make-symbol #:foo)" "#:foo")))
  ;; Operators with a package prefix, and with-/do- forms.
  (is (= lvi::+attr-form+ (attr-at "(cl:when x)" "cl:when")))
  (is (= lvi::+attr-form+ (attr-at "(with-open-file (s p))" "with-open-file")))
  (is (= 0 (attr-at "(frob x)" "frob"))))

(test lexer-state-across-lines
  (is (= -1 (nth-value 1 (lex "(print \"open"))))
  (multiple-value-bind (attrs end) (lex "still\" :k)" -1)
    (is (= 0 end))
    (is (= lvi::+attr-string+ (first attrs)))
    (is (= lvi::+attr-keyword+ (nth 7 attrs))))
  ;; An escaped quote does not close the string.
  (is (= -1 (nth-value 1 (lex "a \\\" b" -1))))
  ;; Block comments nest.
  (is (= 2 (nth-value 1 (lex "x #| a #| b"))))
  (is (= 1 (nth-value 1 (lex "c |# d" 2))))
  (multiple-value-bind (attrs end) (lex "e |# (f)" 1)
    (is (= 0 end))
    (is (= lvi::+attr-comment+ (first attrs)))
    (is (= 0 (nth 5 attrs)))))

(test state-cache-follows-edits
  (let* ((ed (lisp-editor (nl "|(a)" "(b \"x\")" "(c)" "(d)")))
         (b (lvi:editor-buffer ed)))
    (is (lvi::syntax-active-p b))
    (is (= 0 (lvi::syntax-state-at b 3)))
    ;; Opening a string on line 0 flips every later quote.
    (lvi:buffer-replace b 0 0 "\"")
    (is (= -1 (lvi::syntax-state-at b 1)))
    (is (= -1 (lvi::syntax-state-at b 2)) "the quote that opened \"x\" now closes, and the next opens")
    (is (= lvi::+attr-string+ (aref (lvi::syntax-line-attrs b 1 (lvi:line-text b 1)) 0)))
    (is (= 0 (aref (lvi::syntax-line-attrs b 1 (lvi:line-text b 1)) 4)))
    ;; Taking it out again restores the old states.
    (lvi:buffer-replace b 0 1 "")
    (is (= 0 (lvi::syntax-state-at b 1)))
    (is (= 0 (lvi::syntax-state-at b 3)))
    ;; An edit on line 3 keeps the states of the lines before it.
    (lvi:buffer-replace b (lvi:line-start b 3) (lvi:line-start b 3) "#|")
    (is (= lvi::+attr-comment+ (aref (lvi::syntax-line-attrs b 3 (lvi:line-text b 3)) 3)))
    (is (= 4 (fill-pointer (lvi::syncache-states (lvi::buffer-syntax-cache b)))))
    ;; Deleting lines shortens the cache.
    (lvi:buffer-replace b 0 (lvi:line-start b 2) "")
    (is (= 0 (lvi::syntax-state-at b 1)))
    (is (= 2 (lvi:line-count b)))))

(test rope-mismatch
  (let* ((text (with-output-to-string (out)
                 (dotimes (i 2000) (format out "line ~D of the test text~%" i))))
         (r (lvi:string-to-rope text)))
    (is (null (lvi::rope-mismatch r r)))
    (is (null (lvi::rope-mismatch r (lvi:string-to-rope text))))
    (is (= 30000 (lvi::rope-mismatch r (lvi:rope-insert r 30000 "X"))))
    (is (= 0 (lvi::rope-mismatch r (lvi:rope-delete r 0 1))))
    (is (= 41234 (lvi::rope-mismatch (lvi:rope-insert r 41234 "~") r)))
    (is (= (length text) (lvi::rope-mismatch r (lvi:rope-insert r (length text) "tail"))))))

(defun grid-attr (ed row col)
  (let ((g (lvi::render ed)))
    (aref (lvi::grid-attrs g) (+ (* row (lvi::grid-cols g)) col))))

(test highlighting-reaches-the-screen
  (let ((ed (lisp-editor (nl "|(defun f () ; c" "  \"s\")") :rows 6 :cols 30)))
    (is (= lvi::+attr-form+ (grid-attr ed 0 1)))
    (is (= lvi::+attr-definition+ (grid-attr ed 0 7)))
    (is (= lvi::+attr-comment+ (grid-attr ed 0 12)))
    (is (= lvi::+attr-string+ (grid-attr ed 1 3)))
    ;; Off with nosyntax, and for files that are not Lisp.
    (setf (lvi:option :syntax) nil)
    (is (= 0 (grid-attr ed 0 1)))
    (setf (lvi:option :syntax) t (lvi:option :lisp) nil)
    (is (= 0 (grid-attr ed 0 1))))
  ;; Search matches and the selection win over syntax.
  (let ((ed (lisp-editor "|(defun f ())" :rows 6 :cols 30)))
    (run-keys nil ":set hls<CR>/defun<CR>" :ed ed)
    (setf (lvi:option :lisp) t)
    (is (= 2 (grid-attr ed 0 1)))))

(test matching-bracket-is-highlighted
  (let ((ed (make-test-editor "|(a (b) c)" :rows 6 :cols 30)))
    (is (= lvi::+attr-match+ (grid-attr ed 0 8)))
    (is (= 0 (grid-attr ed 0 5)))
    (lvi:set-cursor ed 0 3)
    (is (= lvi::+attr-match+ (grid-attr ed 0 5)))
    (is (= 0 (grid-attr ed 0 8)))
    (setf (lvi:option :showmatch) nil)
    (is (= 0 (grid-attr ed 0 5))))
  ;; In insert mode the bracket just typed counts, and both ends are shown.
  (let ((ed (make-test-editor "|(a b)" :rows 6 :cols 30)))
    (setf (lvi::editor-mode ed) :insert
          (lvi:cursor-col ed) 5)
    (is (= lvi::+attr-match+ (grid-attr ed 0 0)))
    (is (= lvi::+attr-match+ (grid-attr ed 0 4)))))

(test percent-skips-strings-in-lisp
  (flet ((go-percent (text lisp)
           (let ((ed (make-test-editor text)))
             (setf (lvi:option :lisp) lisp)
             (result (run-keys nil "%" :ed ed)))))
    (is (string= "(a \")\" b|)" (go-percent "|(a \")\" b)" t)))
    (is (string= "(a \"|)\" b)" (go-percent "|(a \")\" b)" nil)))
    (is (string= "(a #\\) b|)" (go-percent "|(a #\\) b)" t)))
    (is (string= (nl "|(a ; )" " b)") (go-percent (nl "(a ; )" " b|)") t)))
    ;; A bracket inside a string matches within the string.
    (is (string= "(a \"(x|)\" b)" (go-percent "(a \"|(x)\" b)" t)))))

;;; Tags

(defmacro with-tags-dir ((dir) &body body)
  `(let ((,dir (uiop:ensure-directory-pathname
                (format nil "~Alvi-tags-~D-~D/" (uiop:temporary-directory)
                        (sb-posix:getpid) (random 1000000)))))
     (ensure-directories-exist ,dir)
     (unwind-protect
          (let ((lvi::*swap-directory* (namestring (merge-pathnames "swap/" ,dir))))
            ,@body)
       (uiop:delete-directory-tree ,dir :validate t :if-does-not-exist :ignore))))

(defun write-text (path &rest lines)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (format out "~{~A~%~}" lines))
  (namestring path))

(test tag-jump-in-buffer
  (let ((ed (lisp-editor (nl "(defun alpha () 1)" "" "(defmacro beta (x) x)" "(list (al|pha) (beta 2))"))))
    (run-keys nil "<C-]>" :ed ed)
    (is (= 0 (lvi:cursor-line ed)))
    (is (= 1 (length (lvi::editor-tag-stack ed))))
    (run-keys nil "<C-t>" :ed ed)
    (is (equal '(3 9) (list (lvi:cursor-line ed) (lvi:cursor-col ed))))
    (is (null (lvi::editor-tag-stack ed)))
    (run-keys nil ":tag beta<CR>" :ed ed)
    (is (= 2 (lvi:cursor-line ed)))
    (run-keys nil ":pop<CR>" :ed ed)
    (is (= 3 (lvi:cursor-line ed)))
    ;; Failures say so and leave the stack alone.
    (run-keys nil ":tag nowhere<CR>" :ed ed)
    (is (search "No definition found" (message ed)))
    (run-keys nil "<C-t>" :ed ed)
    (is (search "Tag stack is empty" (message ed)))))

(test tag-jump-finds-setf-and-methods
  (let ((ed (lisp-editor (nl "|(frob thing)" "(defmethod frob ((x integer)) x)"
                             "(defmethod frob ((x string)) x)" "(defun (setf thing) (v) v)"))))
    (run-keys nil "w<C-]>" :ed ed)
    (is (= 1 (lvi:cursor-line ed)))
    (is (search "1 of 2" (message ed)))
    (run-keys nil ":tnext<CR>" :ed ed)
    (is (= 2 (lvi:cursor-line ed)))
    (run-keys nil ":tnext<CR>" :ed ed)
    (is (search "No more matches" (message ed)))
    (run-keys nil ":tprev<CR>" :ed ed)
    (is (= 1 (lvi:cursor-line ed)))
    (run-keys nil ":tag thing<CR>" :ed ed)
    (is (= 3 (lvi:cursor-line ed)))))

(test tags-file-and-other-files
  (with-tags-dir (dir)
    (let* ((main (write-text (merge-pathnames "main.lisp" dir) "(in-package :demo)" "(helper 1)"))
           (other (write-text (merge-pathnames "other.lisp" dir)
                              ";; helpers" "(defun unrelated () nil)" "(defun helper (x) x)"
                              "(defvar *count* 0)")))
      (write-text (merge-pathnames "tags" dir)
                  "!_TAG_FILE_FORMAT	2	/extended format/"
                  "*count*	other.lisp	4;\"	v"
                  "helper	other.lisp	/^(defun helper (x) x)$/;\"	f")
      (let ((ed (lisp-editor "|")))
        (run-keys nil (format nil ":e ~A<CR>" main) :ed ed)
        (is (string= "DEMO" (lvi::buffer-package ed)))
        (run-keys nil "jl<C-]>" :ed ed)
        (is (lvi::buffer-visits-p (lvi:editor-buffer ed) other))
        (is (= 2 (lvi:cursor-line ed)))
        (run-keys nil ":tag *count*<CR>" :ed ed)
        (is (= 3 (lvi:cursor-line ed)))
        ;; Back out through both jumps, across the file boundary.
        (run-keys nil "<C-t>" :ed ed)
        (is (= 2 (lvi:cursor-line ed)))
        (run-keys nil "<C-t>" :ed ed)
        (is (lvi::buffer-visits-p (lvi:editor-buffer ed) main))
        (is (equal '(1 1) (list (lvi:cursor-line ed) (lvi:cursor-col ed))))
        ;; A modified buffer is not abandoned.
        (run-keys nil "$x0l<C-]>" :ed ed)
        (is (search "No write since last change" (message ed)))
        (is (lvi::buffer-visits-p (lvi:editor-buffer ed) main))))))

(test match-list-buffer
  (with-tags-dir (dir)
    (let* ((a (write-text (merge-pathnames "a.lisp" dir) "(defun one () 1)" "(defun two () 2)"))
           (ed (lisp-editor "|")))
      (run-keys nil (format nil ":e ~A<CR>" a) :ed ed)
      (lvi::set-matches ed (list (lvi::make-loc :label "(defun one)" :path a :line 0 :col 0)
                                 (lvi::make-loc :label "(defun two)" :path a :position 18
                                                :snippet "(defun two"))
                        "Callers of demo")
      (run-keys nil "x:tselect<CR>" :ed ed)
      (is (lvi::list-buffer-p ed))
      (let ((lines (uiop:split-string (lvi:buffer-string (lvi:editor-buffer ed)) :separator '(#\Newline))))
        (is (string= "Callers of demo" (first lines)))
        (is (search "a.lisp:1  (defun one)" (second lines)))
        (is (search "a.lisp:2  (defun two)" (third lines))))
      ;; Enter jumps to the entry; the modified file buffer was kept, not reloaded.
      (run-keys nil "jj<CR>" :ed ed)
      (is (not (lvi::list-buffer-p ed)))
      (is (equal '(1 0) (list (lvi:cursor-line ed) (lvi:cursor-col ed))))
      (is (lvi::buffer-modified-p (lvi:editor-buffer ed)))
      ;; ^T returns to the list, ^^ to the file.
      (run-keys nil "<C-t>" :ed ed)
      (is (lvi::list-buffer-p ed))
      (run-keys nil "<C-^>" :ed ed)
      (is (not (lvi::list-buffer-p ed)))
      (run-keys nil ":tselect 1<CR>" :ed ed)
      (is (= 0 (lvi:cursor-line ed))))))

(test swank-locations
  (let ((locs (lvi::swank-locations
               (lvi::parse-sexp "((\"(DEFUN F)\" (:location (:file \"/tmp/f.lisp\") (:position 120) (:snippet \"(defun f\")))
  (\"(DEFUN G)\" (:error \"no source\"))
  (\"(DEFUN H)\" (:location (:buffer-and-file \"h\" \"/tmp/h.lisp\") (:offset 10 5) nil))
  (\"(DEFUN I)\" (:location (:file \"/tmp/i.lisp\") (:line 7 2) nil)))"))))
    (is (= 3 (length locs)))
    (is (equal '("/tmp/f.lisp" 120 "(defun f")
               (list (lvi::loc-path (first locs)) (lvi::loc-position (first locs))
                     (lvi::loc-snippet (first locs)))))
    (is (= 15 (lvi::loc-position (second locs))))
    (is (equal '(6 2) (list (lvi::loc-line (third locs)) (lvi::loc-col (third locs)))))))

(test tags-and-xref-through-swank
  (with-tags-dir (dir)
    (let* ((port (ensure-test-swank))
           (source (write-text (merge-pathnames "caller.lisp" dir)
                               "(in-package :lvi)" "(set-message ed \"x\")"))
           (ed (lisp-editor "|"))
           (lvi:*editor* ed))
      (setf (symbol-value 'lvi:*editor*) ed
            lvi::*editor-thread* sb-thread:*current-thread*)
      (unwind-protect
           (progn
             (run-keys nil (format nil ":e ~A<CR>" source) :ed ed)
             (lvi::repl-connect ed "127.0.0.1" port)
             (is-true (pump ed (lambda () (not (lvi::repl-busy (lvi::current-repl ed))))))
             (run-keys nil "<C-^>" :ed ed)
             (is (lvi::buffer-visits-p (lvi:editor-buffer ed) source))
             ;; ^] asks the Lisp, which knows the source file.
             (run-keys nil "jl<C-]>" :ed ed)
             (is-true (pump ed (lambda () (lvi::editor-tag-stack ed))) "message: ~A" (message ed))
             (is (string= "editor.lisp" (file-namestring (lvi:buffer-pathname (lvi:editor-buffer ed)))))
             (is (search "(defun set-message" (lvi:line-text (lvi:editor-buffer ed) (lvi:cursor-line ed))))
             (run-keys nil "<C-t>" :ed ed)
             (is (lvi::buffer-visits-p (lvi:editor-buffer ed) source))
             (is (equal '(1 1) (list (lvi:cursor-line ed) (lvi:cursor-col ed))))
             ;; :xref fills the list buffer.
             (setf (lvi::editor-matches ed) '())
             (run-keys nil ":xref macroexpands with-change-group<CR>" :ed ed)
             (is-true (pump ed (lambda () (or (lvi::editor-matches ed)
                                              (lvi::editor-message-error ed)))))
             (is (lvi::list-buffer-p ed) "message: ~A" (message ed))
             (is (search "Expansions of with-change-group" (lvi:buffer-string (lvi:editor-buffer ed))))
             (run-keys nil "j<CR>" :ed ed)
             (is (not (lvi::list-buffer-p ed)))
             (is (search "with-change-group"
                         (lvi:buffer-string (lvi:editor-buffer ed))))
             ;; Callers, by the default kind.
             (run-keys nil ":xref set-message<CR>" :ed ed)
             (is-true (pump ed (lambda () (lvi::list-buffer-p ed))) "message: ~A" (message ed))
             (is (search "Callers of set-message" (lvi:buffer-string (lvi:editor-buffer ed))))
             ;; An unknown kind is reported.
             (run-keys nil ":xref bogus thing<CR>" :ed ed)
             (is (search "Unknown xref kind" (message ed))))
        (setf lvi::*editor-thread* nil)
        (when (lvi::current-repl ed)
          (lvi::swank-close (lvi::repl-connection (lvi::current-repl ed))))))))

;;; Structure

(defun lisp-keys (text keys)
  (let ((ed (lisp-editor text)))
    (result (run-keys nil keys :ed ed))))

(defmacro lisp-check (text keys expected)
  `(is (string= ,expected (lisp-keys ,text ,keys))
       "~S on ~S: expected ~S, got ~S" ,keys ,text ,expected (lisp-keys ,text ,keys)))

(test sexp-motions
  ;; ) goes to the next element, then to the closing bracket.
  (lisp-check "(|foo (bar baz) \"a b\" 'q)" ")" "(foo |(bar baz) \"a b\" 'q)")
  (lisp-check "(|foo (bar baz) \"a b\" 'q)" "2)" "(foo (bar baz) |\"a b\" 'q)")
  (lisp-check "(|foo (bar baz) \"a b\" 'q)" "3)" "(foo (bar baz) \"a b\" |'q)")
  (lisp-check "(|foo (bar baz) \"a b\" 'q)" "4)" "(foo (bar baz) \"a b\" 'q|)")
  (lisp-check "(foo (b|ar baz) x)" ")" "(foo (bar |baz) x)")
  (lisp-check "(foo (bar b|az) x)" ")" "(foo (bar baz|) x)")
  ;; ( goes to the start of the element, the previous one, then the open bracket.
  (lisp-check "(foo (bar baz) \"a |b\" 'q)" "(" "(foo (bar baz) |\"a b\" 'q)")
  (lisp-check "(foo (bar baz) |\"a b\" 'q)" "(" "(foo |(bar baz) \"a b\" 'q)")
  (lisp-check "(foo (bar baz) |\"a b\" 'q)" "3(" "|(foo (bar baz) \"a b\" 'q)")
  (lisp-check "(foo (bar b|az) x)" "2(" "(foo (|bar baz) x)")
  (lisp-check "(foo (bar b|az) x)" "3(" "(foo |(bar baz) x)")
  ;; Brackets in strings, character literals and comments are not structure.
  (lisp-check "(|a \")(\" #\\( b)" ")" "(a |\")(\" #\\( b)")
  (lisp-check "(|a \")(\" #\\( b)" "3)" "(a \")(\" #\\( |b)")
  (lisp-check (nl "(|a ; (((" " b)") ")" (nl "(a ; (((" " |b)"))
  (let ((ed (lisp-editor "|")))
    ;; (The harness reads | as the cursor, so this text is set directly.)
    (lvi::set-buffer-string (lvi:editor-buffer ed) (format nil "(a #~C ( ~C# b~% c)" #\| #\|))
    (is (equal '(0 11) (multiple-value-list (lvi::sexp-forward (lvi:editor-buffer ed) 0 1))))
    (is (equal '(1 1) (multiple-value-list (lvi::sexp-forward (lvi:editor-buffer ed) 0 11)))))
  ;; Across lines and at top level.
  (lisp-check (nl "|(defun a ())" "" ";; note" "(defun b ())") ")" (nl "(defun a ())" "" ";; note" "|(defun b ())"))
  (lisp-check (nl "(defun a ())" "" ";; note" "|(defun b ())") "(" (nl "|(defun a ())" "" ";; note" "(defun b ())"))
  (lisp-check (nl "(defun a ()" "  1)" "(defun b ()" "  |2)") "5(" (nl "|(defun a ()" "  1)" "(defun b ()" "  2)"))
  ;; Operators use them.
  (lisp-check "(foo |(bar baz) x)" "d)" "(foo |x)")
  (lisp-check "(foo (bar baz) |x)" "d(" "(foo |x)")
  ;; Without 'lisp' they are sentence motions.
  (check "|One. Two (x y)." ")" "One. |Two (x y)."))

(test top-level-form-motions
  (let ((text (nl "(defun a ()" "  1)" "" "\"(not a form\"" "(defun |b ()" "  2)" "" "(defun c ())")))
    (lisp-check text "}" (nl "(defun a ()" "  1)" "" "\"(not a form\"" "(defun b ()" "  2)" "" "|(defun c ())"))
    (lisp-check text "{" (nl "(defun a ()" "  1)" "" "\"(not a form\"" "|(defun b ()" "  2)" "" "(defun c ())"))
    (lisp-check text "2{" (nl "|(defun a ()" "  1)" "" "\"(not a form\"" "(defun b ()" "  2)" "" "(defun c ())")))
  ;; A paren in column 0 inside a string does not start a form.
  (lisp-check (nl "(defun |a ()" "  \"doc" "(still doc\")" "(defun b ())") "}"
              (nl "(defun a ()" "  \"doc" "(still doc\")" "|(defun b ())")))

(test nesting-motions
  (lisp-check "(a (b (c |d) e) f)" "[(" "(a (b |(c d) e) f)")
  (lisp-check "(a (b (c |d) e) f)" "2[(" "(a |(b (c d) e) f)")
  (lisp-check "(a (b (c |d) e) f)" "])" "(a (b (c d|) e) f)")
  (lisp-check "(a (b (c |d) e) f)" "2])" "(a (b (c d) e|) f)")
  (lisp-check "(a (b |(c d) e) f)" "])" "(a (b (c d|) e) f)")
  (lisp-check "(a \")\" (b |c \"(\") d)" "])" "(a \")\" (b c \"(\"|) d)")
  (lisp-check "(|a (b c) d)" "](" "(a (|b c) d)")
  (lisp-check "(a |(b (c)) d)" "](" "(a (|b (c)) d)")
  (lisp-check "(a |(b (c)) d)" "2](" "(a (b (|c)) d)")
  (lisp-check "(a (b |c) (d))" "](" "(a (b |c) (d))")
  (lisp-check "(a (b (c |d) e) f)" "d])" "(a (b (c |) e) f)"))

(test element-text-objects
  (lisp-check "(foo (b|ar baz) \"a b\")" "die" "(foo (| baz) \"a b\")")
  (lisp-check "(foo (b|ar baz) \"a b\")" "dae" "(foo (|baz) \"a b\")")
  (lisp-check "(foo |(bar baz) \"a b\")" "dae" "(foo |\"a b\")")
  (lisp-check "(foo (bar baz|) \"a b\")" "die" "(foo | \"a b\")")
  (lisp-check "(foo (bar baz) \"a| b\")" "dae" "(foo (bar baz)|)")
  (lisp-check "(foo |'(bar) #'car x)" "die" "(foo | #'car x)")
  (lisp-check "(foo '(bar) #'c|ar x)" "die" "(foo '(bar) | x)")
  (lisp-check "(foo | bar baz)" "d2ae" "(foo|)")
  (lisp-check "(a |b c)" "yiePP" "(a |bbb c)")
  (lisp-check (nl "(defun a ()" "  (li|st 1" "        2))") "die" (nl "(defun a ()" "  (| 1" "        2))")))

(test top-form-text-objects
  (let ((text (nl "(defun a () 1)" "" "(defun b ()" "  (li|st 2))" "" "" "(defun c () 3)")))
    (lisp-check text "daF" (nl "(defun a () 1)" "" "|(defun c () 3)"))
    (lisp-check text "diF" (nl "(defun a () 1)" "" "|" "" "" "(defun c () 3)"))
    (is (string= (nl "(defun b ()" "  (list 2))")
                 (lvi::reg-text (lvi:register-get (run-keys nil "yiF" :ed (lisp-editor text)) nil))))))

(test bracket-objects-skip-literals
  (lisp-check "(foo \")\" b|ar \"(\" baz)" "di(" "(|)")
  (lisp-check "(foo (bar |x #\\) y) baz)" "di(" "(foo (|) baz)")
  (lisp-check (nl "(foo ; )" "  b|ar)") "da(" "|")
  ;; Inside a string the brackets of the string are used.
  (lisp-check "(foo \"(a |b)\" c)" "di(" "(foo \"(|)\" c)")
  ;; Without 'lisp' nothing changes.
  (check "(foo \")\" b|ar \"(\" baz)" "di(" "(foo \")\" b|ar \"(\" baz)"))

(test repl-input-is-highlighted
  (let* ((ed (make-test-editor "|"))
         (b (lvi:editor-buffer ed))
         (repl (make-instance 'lvi::repl :connection nil :buffer b)))
    (setf (lvi::buffer-kind b) :repl
          (lvi::editor-repl ed) repl)
    (lvi:buffer-replace b 0 0 (nl "; \"output (" "CL-USER> (defun f () \"a" "b\" :k)"))
    (setf (lvi::repl-input repl) (lvi::add-tracker b (+ (lvi:line-start b 1) 9) t))
    ;; Output above the prompt and the prompt itself are plain.
    (is (null (lvi::repl-line-attrs ed 0 (lvi:line-text b 0))))
    (let ((attrs (lvi::repl-line-attrs ed 1 (lvi:line-text b 1))))
      (is (= 0 (aref attrs 0)))
      (is (= lvi::+attr-form+ (aref attrs 10)))
      (is (= lvi::+attr-definition+ (aref attrs 16)))
      (is (= lvi::+attr-string+ (aref attrs 21))))
    ;; The string continues on the next input line.
    (let ((attrs (lvi::repl-line-attrs ed 2 (lvi:line-text b 2))))
      (is (= lvi::+attr-string+ (aref attrs 0)))
      (is (= lvi::+attr-keyword+ (aref attrs 3))))
    (setf (lvi:option :syntax) nil)
    (is (null (lvi::repl-line-attrs ed 1 (lvi:line-text b 1))))))
