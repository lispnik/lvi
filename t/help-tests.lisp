;;;; t/help-tests.lisp — :help is complete and its topics resolve
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :help :in :lvi)
(in-suite :help)

(defun help-line-for (topic)
  (let* ((doc (lvi::build-help))
         (n (lvi::help-topic-line doc topic)))
    (and n (aref (lvi::helpdoc-lines doc) n))))

(defun says-something-p (doc)
  (and (stringp doc) (> (length (lvi::doc-summary doc)) 10)))

(test every-ex-command-is-described
  (dolist (c lvi::*ex-commands*)
    (is (says-something-p (lvi::excmd-doc c))
        "ex command ~A has no documentation" (lvi::excmd-name c))))

(test every-key-is-described
  ;; Whatever is bound to a key, in any mode, says what it does.
  (dolist (map (list lvi::*motion-map* lvi::*operator-map* lvi::*command-map*
                     lvi::*textobj-map* lvi::*visual-map* lvi::*insert-map*
                     lvi::*cmdline-map* lvi::*hex-map*))
    (loop for keys being the hash-keys of (lvi::keymap-table map) using (hash-value binding)
          do (is (says-something-p (lvi::binding-doc binding))
                 "~A has no documentation" (lvi::keys-string keys)))))

(test every-hook-is-described
  (unwind-protect
       (progn
         (run-keys "|" ":au InsertLeave * echo<CR>")
         (lvi:add-hook 'described :buf-enter (lambda (ed) (declare (ignore ed)))
                       :doc "A hook that does nothing, to see it listed.")
         (dolist (h lvi::*hooks*)
           (is (says-something-p (lvi::hook-doc h))))
         (is (search "HOOKS IN EFFECT" (help-line-for "hooks")))
         (let ((text (format nil "~{~A~%~}" (coerce (lvi::helpdoc-lines (lvi::build-help)) 'list))))
           (is (search "A hook that does nothing" text))
           (is (search "Run the ex command: echo" text))))
    (lvi:remove-hook 'described)
    (run-keys "|" ":au!<CR>")))

(test a-definition-without-documentation-is-refused
  ;; Each form is expanded, not run: the refusal comes before anything is defined.
  (flet ((refused (form)
           (handler-case (progn (macroexpand-1 form) nil)
             (error (e) (search "has no documentation" (princ-to-string e))))))
    (is-true (refused '(lvi:defcommand frob ("gz") () (ed cmd) (frob ed))))
    (is-true (refused '(lvi:defmotion frob ("gz") () (ed line col count) (values line col))))
    (is-true (refused '(lvi:defoperator frob ("gz") (ed region register) nil)))
    (is-true (refused '(lvi:deftextobject frob ("iz") (ed line col count) nil)))
    (is-true (refused '(lvi:defvisual frob ("gz") () (ed region cmd) nil)))
    (is-true (refused '(lvi::definsert frob ("<C-z>") (ed state) nil)))
    (is-true (refused '(lvi::defcmdline frob ("<C-z>") (ed state) nil)))
    (is-true (refused '(lvi::defhex frob ("gz") (ed count) nil)))
    (is-true (refused '(lvi:defex "frob" (:range :none) (ed inv) nil)))
    (is-true (refused '(lvi:defhook frob :buf-enter (ed) nil)))
    (is-true (refused '(lvi:defface frob 40 "")))
    (is-true (refused '(lvi:deftheme frob () "" (comment :fg red))))
    (is (not (refused '(lvi:deftheme frob () "A theme to frob with." (comment :fg red)))))
    ;; A string that says nothing is not documentation.
    (is-true (refused '(lvi:defcommand frob ("gz") () (ed cmd) "" (frob ed))))
    (is-true (refused '(lvi:defcommand frob ("gz") () (ed cmd) "  " (frob ed))))
    ;; With it, the form is accepted.
    (is (not (refused '(lvi:defcommand frob ("gz") () (ed cmd) "Frob the thing." (frob ed))))))
  (signals error (lvi::register-option 'zzfrob 'boolean nil nil nil))
  (signals error (lvi:add-hook 'zzfrob :buf-enter (lambda (ed) ed)))
  (is (null (lvi::find-option 'zzfrob)))
  (is (null (find 'zzfrob lvi::*hooks* :key #'lvi::hook-name))))

(test every-option-is-described
  (dolist (o lvi::*option-list*)
    (is (plusp (length (lvi::opt-doc o))) "option ~A has no doc" (lvi::opt-name o))))

(test help-lists-everything
  (reset-options)
  (let* ((doc (lvi::build-help))
         (text (format nil "~{~A~%~}" (coerce (lvi::helpdoc-lines doc) 'list))))
    (dolist (c lvi::*ex-commands*)
      (is (search (format nil "  :~A" (lvi::excmd-name c)) text)))
    (dolist (o lvi::*option-list*)
      (is (search (format nil "  ~A " (lvi::opt-name o)) text)))
    (dolist (map (list lvi::*motion-map* lvi::*operator-map* lvi::*command-map*
                       lvi::*textobj-map* lvi::*visual-map*))
      (loop for keys being the hash-keys of (lvi::keymap-table map)
            do (is (search (lvi::keys-string keys) text))))
    (is (search "BufWritePre" text))
    (dolist (arg lvi::*args*)
      (is (search (lvi::doc-summary (lvi::arg-doc arg)) text)))
    (is (search "--swank" text))))

(test help-topics
  (reset-options)
  (flet ((starts (topic prefix)
           (let ((line (help-line-for topic)))
             (is (and line (lvi::string-prefix-p prefix line))
                 ":help ~A found ~S, expected a line starting ~S" topic line prefix))))
    (starts ":s" "  :substitute")
    (starts ":w" "  :write!")
    (starts "substitute" "  :substitute")
    (starts ":tselect" "  :tselect")
    (starts "tabstop" "  tabstop")
    (starts "ts" "  tabstop")
    (starts "'list'" "  list ")
    (starts ":list" "  :list")
    (starts "w" "  w ")
    (starts "G" "  G ")
    (starts "gg" "  gg ")
    (starts "^]" "  ^] ")
    (starts "<C-t>" "  ^T ")
    (starts "v_o" "  o ")
    (starts "iw" "  iw")
    (starts "options" "OPTIONS")
    (starts "ex" "EX COMMANDS")
    (starts "motions" "NORMAL MODE: MOTIONS")
    (starts "events" "AUTOCMD EVENTS")
    (starts "BufEnter" "  BufEnter")
    (starts "clipboard" "  ")
    (is (null (help-line-for "zzz-no-such-thing")))))

(test help-buffer
  (let ((ed (make-test-editor (nl "|keep me" "second"))))
    (run-keys nil "x:help<CR>" :ed ed)
    (is (eq :help (lvi::buffer-kind (lvi:editor-buffer ed))))
    (is (string= "lvi help" (lvi:line-text (lvi:editor-buffer ed) 0)))
    ;; A topic puts the cursor on its line.
    (run-keys nil ":help :xref<CR>" :ed ed)
    (is (lvi::string-prefix-p "  :xref" (lvi:line-text (lvi:editor-buffer ed) (lvi:cursor-line ed))))
    (run-keys nil ":h shiftwidth<CR>" :ed ed)
    (is (lvi::string-prefix-p "  shiftwidth" (lvi:line-text (lvi:editor-buffer ed) (lvi:cursor-line ed))))
    ;; The value shown is the current one.
    (run-keys nil ":set sw=3<CR>:h sw<CR>" :ed ed)
    (is (search " 3 " (lvi:line-text (lvi:editor-buffer ed) (lvi:cursor-line ed))))
    (run-keys nil ":help zzz-no-such-thing<CR>" :ed ed)
    (is (search "No help for" (message ed)))
    ;; ^^ returns to the modified file, untouched.
    (run-keys nil "<C-^>" :ed ed)
    (is (string= (nl "eep me" "second") (lvi:buffer-string (lvi:editor-buffer ed))))
    (is (lvi::buffer-modified-p (lvi:editor-buffer ed)))
    ;; Commands defined later show up.
    (lvi:defex "zzfrob" (:args "thing" :range :none) (ed inv)
      "Frob the thing.
More about frobbing."
      nil)
    (unwind-protect
         (progn
           (is (search "thing  Frob the thing." (help-line-for ":zzfrob")))
           ;; The lines after the first follow it.
           (let* ((doc (lvi::build-help))
                  (n (lvi::help-topic-line doc ":zzfrob")))
             (is (search "More about frobbing." (aref (lvi::helpdoc-lines doc) (1+ n))))))
      (setf lvi::*ex-commands* (remove "zzfrob" lvi::*ex-commands* :key #'lvi::excmd-name :test #'string=)))))

(test describe-key
  (is (search "x   command: Delete the character under the cursor" (message (run-keys "|abc" "g?x"))))
  (is (string= "|abc" (keys "abc" "g?x")))
  (is (search "g-   command: Go to the text made just before this one" (message (run-keys "|abc" "g?g-"))))
  ;; What the definition says of the binding follows what its documentation says.
  (is (search "w   motion: Forward to the start of the next word.  (exclusive)"
              (message (run-keys "|abc" "g?w"))))
  (is (search "takes a character)" (message (run-keys "|abc" "g?f"))))
  ;; An operator is described as soon as it is typed; one that begins a longer key waits.
  (is (search "d   operator: Delete the text" (message (run-keys "|abc" "g?d"))))
  (is (search ">)   command: Slurp" (message (run-keys "|abc" "g?>)"))))
  (is (search ">   operator: Shift lines right" (message (run-keys "|abc" "g?>j"))))
  (is (search "gz is not bound" (message (run-keys "|abc" "g?gz"))))
  (is (search "begins a count" (message (run-keys "|abc" "g?3"))))
  (is (search "names a register" (message (run-keys "|abc" "g?\""))))
  (is (search "Q   mapping: types dd" (message (run-keys "|abc" ":map Q dd<CR>g?Q"))))
  ;; Given as an argument.
  (is (search "^Wj   command: Go to the window below." (message (run-keys "|abc" ":key <lt>C-w>j<CR>"))))
  ;; Normal mode reads i as a command, whatever follows.
  (is (search "i   command: Insert text before the cursor" (message (run-keys "|abc" ":key ie<CR>"))))
  (is (search "x   command" (message (run-keys "|abc" ":key<CR>x"))))
  ;; Escape cancels.
  (is (null (message (run-keys "|abc" "g?<Esc>"))))
  ;; In a hex view the keys are the hex view's.
  (is (search "ge   hex view command: Read the bytes at the cursor as little endian or big endian"
              (message (run-keys "|abc" ":hex<CR>g?ge"))))
  (is (search "u   command: Undo the last change" (message (run-keys "|abc" ":hex<CR>g?u")))))

(test describe-keys-of-other-modes
  (is (search "^N   insert mode: Complete the word before the cursor"
              (message (run-keys "|abc" ":key i_<lt>C-n><CR>"))))
  (is (search "^W   command line: Delete the last word of the line"
              (message (run-keys "|abc" ":key c_<lt>C-w><CR>"))))
  (is (search "o   visual mode: Move the cursor to the other end of the selection"
              (message (run-keys "|abc" ":key v_o<CR>"))))
  (is (search "iw   text object: The word under the cursor"
              (message (run-keys "|abc" ":key o_iw<CR>"))))
  (is (search "<Tab>   hex view command: Move between the hex pane and the text pane"
              (message (run-keys "|abc" ":key hex_<lt>Tab><CR>"))))
  (is (search "is not bound to anything there" (message (run-keys "|abc" ":key i_<lt>C-z><CR>")))))

(test help-shows-the-whole-description
  (flet ((entry (topic)
           (let* ((doc (lvi::build-help))
                  (n (lvi::help-topic-line doc topic)))
             (list (aref (lvi::helpdoc-lines doc) n) (aref (lvi::helpdoc-lines doc) (1+ n))))))
    (destructuring-bind (first second) (entry "g-")
      (is (search "Go to the text made just before this one" first))
      (is (search "A count goes back that many" second)))
    (destructuring-bind (first second) (entry "i_^N")
      (is (search "Complete the word before the cursor" first))
      (is (search "In a Lisp buffer with a connection" second)))
    (is (search "Delete the last word of the line" (first (entry "c_^W"))))
    (is (search "Move between the hex pane and the text pane" (first (entry "hex_<Tab>"))))
    (is (search "Open the history window" (first (entry "cedit-key"))))))

(test help-details-fit-the-window
  ;; What follows an entry's first line is filled to 78 columns, whatever its indentation.
  (is (equal '("one two" "three") (lvi::fill-words "one two three" 8)))
  (is (equal '("a  b" "c") (lvi::fill-words "a  b c" 4)))
  (let ((doc (lvi::build-help)))
    (loop for line across (lvi::helpdoc-lines doc)
          do (when (and (> (length line) 20) (every (lambda (c) (char= c #\Space)) (subseq line 0 20)))
               (is (<= (length line) 78) "~S is too long" line))))
  (let* ((doc (lvi::build-help))
         (n (lvi::help-topic-line doc ":s")))
    (is (search "In the replacement & is what matched" (aref (lvi::helpdoc-lines doc) (1+ n))))))
