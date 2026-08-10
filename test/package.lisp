;;;; test/package.lisp

(defpackage #:lvi/test
  (:use #:cl #:fiveam #:lvi)
  ;; FiveAM's TEST is the test-defining macro here, not anything of ours.
  (:shadowing-import-from #:fiveam #:test)
  (:export #:run-tests
           #:all-tests
           ;; Suites.  BUFFERS, RENDERING and UNDOING are spelled the long way
           ;; because LVI already exports BUFFER, RENDER and UNDO, and a suite
           ;; sharing a symbol with the thing it tests reads like a mistake.
           #:buffers #:files #:motion #:edit #:insert #:normal #:undoing
           #:ex #:rendering #:keys))

(in-package #:lvi/test)

(def-suite all-tests
  :description "Every lvi test.")

(def-suite buffers   :description "The line vector and its invariants." :in all-tests)
(def-suite files     :description "Loading and saving files." :in all-tests)
(def-suite motion    :description "Cursor motions, especially W and B." :in all-tests)
(def-suite edit      :description "Buffer mutations driven from normal mode." :in all-tests)
(def-suite insert    :description "Insert mode." :in all-tests)
(def-suite normal    :description "The normal-mode key state machine." :in all-tests)
(def-suite undoing   :description "Single-level undo and its toggle." :in all-tests)
(def-suite ex        :description "The : command line." :in all-tests)
(def-suite rendering :description "The pure screen renderer." :in all-tests)
(def-suite keys      :description "Decoding bytes into keys." :in all-tests)

(defun run-tests ()
  "Run every lvi test.  Returns true when they all pass."
  (let ((results (run 'all-tests)))
    (explain! results)
    (results-status results)))
