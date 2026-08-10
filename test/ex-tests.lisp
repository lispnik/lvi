;;;; test/ex-tests.lisp

(in-package #:lvi/test)

(in-suite ex)

;;; --- Parsing ---------------------------------------------------------------

(test parse-ex-splits-command-bang-and-argument
  (flet ((parts (line) (multiple-value-list (lvi::parse-ex line))))
    (is (equal '("w" nil "") (parts "w")))
    (is (equal '("q" t "") (parts "q!")))
    (is (equal '("w" nil "notes.txt") (parts "w notes.txt")))
    (is (equal '("w" t "notes.txt") (parts "w! notes.txt")))
    (is (equal '("wq" nil "") (parts "wq")))
    (is (equal '("x" nil "") (parts "  x  ")))
    (is (equal '("" nil "") (parts "")))
    (is (equal '("" nil "") (parts "   ")))))

;;; --- Typing at the prompt --------------------------------------------------

(test typing-at-the-prompt-accumulates-the-command
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "wq")
    (is (eq :ex (editor-mode e)))
    (is (string= "wq" (editor-ex-line e)))))

(test backspace-removes-the-last-character-of-the-command
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "wq" :backspace)
    (is (string= "w" (editor-ex-line e)))
    (is (eq :ex (editor-mode e)))))

(test backspacing-past-the-colon-abandons-the-command
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "w" :backspace :backspace)
    (is (eq :normal (editor-mode e)))))

(test escape-abandons-the-command-without-running-it
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "q" :escape)
    (is (eq :normal (editor-mode e)))
    (is-false (editor-quit e))
    (is (string= "" (editor-ex-line e)))))

(test an-empty-ex-command-does-nothing
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" :return)
    (is (eq :normal (editor-mode e)))
    (is-false (editor-quit e))
    (is-false (editor-message e))))

(test the-ex-line-is-cleared-after-running-a-command
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "nope" :return)
    (is (string= "" (editor-ex-line e)))))

;;; --- :q --------------------------------------------------------------------

(test q-quits-a-clean-buffer
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "q" :return)
    (is-true (editor-quit e))))

(test q-refuses-to-discard-unsaved-changes
  (let ((e (make-ed '("abc"))))
    (feed-keys e "x")
    (feed-keys e ":" "q" :return)
    (is-false (editor-quit e))
    (is (string= "E37: No write since last change (add ! to override)"
                 (editor-message e)))
    (is-true (lvi::editor-bell e))))

(test q-bang-quits-regardless
  (let ((e (make-ed '("abc"))))
    (feed-keys e "x")
    (feed-keys e ":" "q!" :return)
    (is-true (editor-quit e))))

;;; --- :w --------------------------------------------------------------------

(test w-writes-to-the-buffers-own-filename
  (with-temp-file (path (format nil "original~%"))
    (let ((e (make-editor :buffer (load-buffer path))))
      (feed-keys e "x")
      (feed-keys e ":" "w" :return)
      (is (string= (format nil "riginal~%") (file-contents path)))
      (is-false (buffer-modifiedp (editor-buffer e)))
      (is-false (editor-quit e)))))

(test w-writes-to-an-explicit-path
  (with-temp-file (path)
    (let ((e (make-ed '("one" "two"))))
      (feed-keys e ":" (format nil "w ~A" (namestring path)) :return)
      (is (string= (format nil "one~%two~%") (file-contents path)))
      (is (string= (namestring path) (buffer-filename (editor-buffer e)))))))

(test w-reports-the-line-and-octet-counts
  (with-temp-file (path)
    (let ((e (make-ed '("one" "two"))))
      (feed-keys e ":" (format nil "w ~A" (namestring path)) :return)
      (is (search "2L, 8C written" (editor-message e)))
      (is (search (namestring path) (editor-message e))))))

(test w-with-no-filename-anywhere-reports-an-error
  (let ((e (make-ed '("abc"))))
    (feed-keys e "x")
    (feed-keys e ":" "w" :return)
    (is (string= "E32: No file name" (editor-message e)))
    (is-true (buffer-modifiedp (editor-buffer e)))
    (is-false (editor-quit e))))

(test w-creates-a-file-that-did-not-exist
  (with-temp-file (path)
    (let ((e (make-ed '("brand new"))))
      (feed-keys e ":" (format nil "w ~A" (namestring path)) :return)
      (is-true (probe-file path))
      (is (string= (format nil "brand new~%") (file-contents path))))))

(test a-failed-write-does-not-quit
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "wq" :return)
    (is-false (editor-quit e))
    (is (string= "E32: No file name" (editor-message e)))))

;;; --- :wq and :x ------------------------------------------------------------

(test wq-writes-and-quits
  (with-temp-file (path)
    (let ((e (make-ed '("saved"))))
      (feed-keys e ":" (format nil "wq ~A" (namestring path)) :return)
      (is-true (editor-quit e))
      (is (string= (format nil "saved~%") (file-contents path))))))

(test x-writes-and-quits
  (with-temp-file (path)
    (let ((e (make-ed '("saved"))))
      (feed-keys e ":" (format nil "x ~A" (namestring path)) :return)
      (is-true (editor-quit e))
      (is (string= (format nil "saved~%") (file-contents path))))))

(test wq-on-a-named-buffer-needs-no-argument
  (with-temp-file (path (format nil "before~%"))
    (let ((e (make-editor :buffer (load-buffer path))))
      (feed-keys e "x")
      (feed-keys e ":" "wq" :return)
      (is-true (editor-quit e))
      (is (string= (format nil "efore~%") (file-contents path))))))

;;; --- Errors ----------------------------------------------------------------

(test an-unknown-command-reports-e492
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "frobnicate" :return)
    (is (string= "E492: Not an editor command: frobnicate" (editor-message e)))
    (is-false (editor-quit e))
    (is-true (lvi::editor-bell e))))

(test an-unknown-command-with-arguments-reports-the-whole-line
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "s/a/b/" :return)
    (is (string= "E492: Not an editor command: s/a/b/" (editor-message e)))))

(test executing-ex-directly-works-without-the-prompt
  (let ((e (make-ed '("abc"))))
    (execute-ex e "q")
    (is-true (editor-quit e))))

(test writing-to-an-unwritable-path-reports-rather-than-signalling
  (let ((e (make-ed '("abc"))))
    (finishes (feed-keys e ":" "w /nonexistent-directory-xyz/file.txt" :return))
    (is-false (editor-quit e))
    (is-true (editor-message e))))
