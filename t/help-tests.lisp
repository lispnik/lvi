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

(test every-ex-command-is-described
  (dolist (c lvi::*ex-commands*)
    (let ((entry (gethash (lvi::excmd-name c) lvi::*ex-docs*)))
      (is (and entry (plusp (length (cdr entry))))
          "ex command ~A has no description in *ex-docs*" (lvi::excmd-name c))))
  ;; ...and no description is left over for a command that no longer exists.
  (loop for name being the hash-keys of lvi::*ex-docs*
        do (is (find name lvi::*ex-commands* :key #'lvi::excmd-name :test #'string=)
               "*ex-docs* describes ~A, which is not a command" name)))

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
    (lvi:defex "zzfrob" (:range :none) (ed inv) nil)
    (unwind-protect
         (progn (lvi::ex-doc "zzfrob" "thing" "Frob the thing")
                (is (search "Frob the thing" (help-line-for ":zzfrob"))))
      (setf lvi::*ex-commands* (remove "zzfrob" lvi::*ex-commands* :key #'lvi::excmd-name :test #'string=))
      (remhash "zzfrob" lvi::*ex-docs*))))
