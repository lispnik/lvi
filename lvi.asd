;;;; lvi.asd
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(asdf:defsystem "lvi"
  :description "A vi clone written in Common Lisp."
  :author "Matthew Kennedy <burnsidemk@gmail.com>"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("cl-ppcre"
               "swank"
               (:require "sb-posix")
               (:require "sb-bsd-sockets"))
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "interrupt")
               (:file "util")
               (:file "rope")
               (:file "options")
               (:file "keys")
               (:file "buffer")
               (:file "files")
               (:file "filerope")
               (:file "syntax")
               (:file "editor")
               (:file "window")
               (:file "byteview")
               (:file "remote")
               (:file "registers")
               (:file "regex")
               (:file "bindings")
               (:file "search")
               (:file "motions")
               (:file "textobjects")
               (:file "insert")
               (:file "operators")
               (:file "cmdline")
               (:file "visual")
               (:file "block")
               (:file "reformat")
               (:file "sexp")
               (:file "commands")
               (:file "paredit")
               (:file "ex-parse")
               (:file "ex-commands")
               (:file "buffers")
               (:file "history")
               (:file "preview")
               (:file "theme")
               (:module "hex"
                :serial t
                :components ((:file "data")
                             (:file "state")
                             (:file "layout")
                             (:file "render")
                             (:file "search")
                             (:file "keys")
                             (:file "commands")
                             (:file "diff")
                             (:file "struct")
                             (:file "formats")
                             (:file "ops")))
               (:file "hooks")
               (:file "swap")
               (:file "undofile")
               (:file "repl")
               (:file "view")
               (:file "undotree")
               (:file "logview")
               (:file "tags")
               (:file "quickfix")
               (:file "slime")
               (:file "sform")
               (:file "cmdcomplete")
               (:file "args")
               (:file "help")
               (:file "terminal")
               (:file "statusline")
               (:file "display")
               (:file "image")
               (:file "main"))
  :build-operation "program-op"
  :build-pathname "lvi"
  :entry-point "lvi:toplevel"
  :in-order-to ((test-op (test-op "lvi/tests"))))

(asdf:defsystem "lvi/tests"
  :description "fiveam test suite for lvi."
  :author "Matthew Kennedy <burnsidemk@gmail.com>"
  :license "MIT"
  :depends-on ("lvi" "fiveam")
  :pathname "t/"
  :serial t
  :components ((:file "package")
               (:file "harness")
               (:file "rope-tests")
               (:file "buffer-tests")
               (:file "regex-tests")
               (:file "normal-tests")
               (:file "insert-tests")
               (:file "visual-tests")
               (:file "ex-tests")
               (:file "file-tests")
               (:file "display-tests")
               (:file "syntax-tests")
               (:file "help-tests")
               (:file "window-tests")
               (:file "history-tests")
               (:file "extra-tests")
               (:file "large-file-tests")
               (:file "hex-tests")
               (:file "hex2-tests")
               (:file "interrupt-tests")
               (:file "copies-tests")
               (:file "undofile-tests")
               (:file "quickfix-tests")
               (:file "undotree-tests")
               (:file "slime-tests")
               (:file "paredit-tests")
               (:file "sform-tests")
               (:file "preview-tests")
               (:file "logview-tests")
               (:file "image-tests")
               (:file "theme-tests")
               (:file "cmdcomplete-tests")
               (:file "args-tests"))
  :perform (test-op (o c)
             (unless (uiop:symbol-call :lvi-tests :run-all)
               (error "lvi tests failed"))))
