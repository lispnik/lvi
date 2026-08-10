;;;; lvi.asd

(asdf:defsystem #:lvi
  :description "A minimal vi text editor for the terminal."
  :long-description
  "A small, complete vi: normal and insert modes, the hjkl/w/b/0/$/G/gg
motions, x/dd/i/a/o/u editing, and the :w/:q/:q!/:wq/:x ex commands.  The
editor core -- buffer, motions, key state machine and screen renderer -- is
deliberately free of any terminal dependency: FEED-KEY drives the whole editor
as a state machine over plain data, and RENDER is a pure function returning the
screen as a vector of strings.  Only a thin raw-mode/paint shim in term.lisp
talks to a tty, which is what makes the rest of the editor unit-testable."
  :author "Matthew Kennedy <burnsidemk@gmail.com>"
  :maintainer "Matthew Kennedy <burnsidemk@gmail.com>"
  :mailto "burnsidemk@gmail.com"
  :license "MIT"
  :version "0.1.0"
  :homepage "https://github.com/lispnik/lvi"
  :source-control (:git "https://github.com/lispnik/lvi.git")
  :bug-tracker "https://github.com/lispnik/lvi/issues"
  :serial t
  ;; SBCL only: term.lisp uses sb-posix for termios and sb-alien for the
  ;; TIOCGWINSZ ioctl.  Everything else in the system is portable, but there is
  ;; no point pretending the whole is.
  :depends-on (#:alexandria #+sbcl #:sb-posix)
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "buffer")   ; lines, file load/save
                             (:file "editor")   ; editor state, cursor invariants
                             (:file "motion")   ; pure cursor motions
                             (:file "edit")     ; mutations and undo
                             (:file "ex")       ; the : command line
                             (:file "keys")     ; the mode state machine
                             (:file "render")   ; pure screen renderer
                             (:file "term")     ; termios, winsize, ANSI, keys
                             (:file "main"))))  ; the event loop
  :in-order-to ((test-op (test-op #:lvi/test))))

(asdf:defsystem #:lvi/cli
  :description "Standalone lvi editor executable."
  :author "Matthew Kennedy <burnsidemk@gmail.com>"
  :maintainer "Matthew Kennedy <burnsidemk@gmail.com>"
  :mailto "burnsidemk@gmail.com"
  :license "MIT"
  :version "0.1.0"
  :homepage "https://github.com/lispnik/lvi"
  :source-control (:git "https://github.com/lispnik/lvi.git")
  :bug-tracker "https://github.com/lispnik/lvi/issues"
  :depends-on (#:lvi)
  :components ((:module "src"
                :components ((:file "cli"))))
  ;; Build with:  (asdf:make :lvi/cli)
  ;; producing the executable at bin/lvi.
  :build-operation "program-op"
  :build-pathname "bin/lvi"
  :entry-point "lvi/cli:main")

(asdf:defsystem #:lvi/test
  :description "Tests for lvi."
  :author "Matthew Kennedy <burnsidemk@gmail.com>"
  :maintainer "Matthew Kennedy <burnsidemk@gmail.com>"
  :mailto "burnsidemk@gmail.com"
  :license "MIT"
  :version "0.1.0"
  :homepage "https://github.com/lispnik/lvi"
  :source-control (:git "https://github.com/lispnik/lvi.git")
  :bug-tracker "https://github.com/lispnik/lvi/issues"
  :serial t
  :depends-on (#:lvi #:fiveam)
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "helpers")
                             (:file "buffer-tests")
                             (:file "file-tests")
                             (:file "motion-tests")
                             (:file "edit-tests")
                             (:file "insert-tests")
                             (:file "normal-tests")
                             (:file "undo-tests")
                             (:file "ex-tests")
                             (:file "render-tests")
                             (:file "keys-tests"))))
  ;; ASDF ignores whatever a TEST-OP perform method returns, so reporting
  ;; failure by returning NIL would leave `asdf:test-system' -- and therefore
  ;; CI -- green on a suite that failed.  Signal.
  :perform (test-op (o c)
             (declare (ignore o c))
             (unless (uiop:symbol-call :lvi/test '#:run-tests)
               (error "The lvi test suite failed."))))
