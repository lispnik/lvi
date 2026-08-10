;;;; test/insert-tests.lisp

(in-package #:lvi/test)

(in-suite insert)

;;; --- Entering and leaving --------------------------------------------------

(test i-inserts-before-the-cursor
  (let ((e (at (make-ed '("abc")) 0 1)))
    (feed-keys e "i" "XY" :escape)
    (is (equal '("aXYbc") (text-of e)))))

(test a-inserts-after-the-cursor
  (let ((e (at (make-ed '("abc")) 0 1)))
    (feed-keys e "a" "XY" :escape)
    (is (equal '("abXYc") (text-of e)))))

(test a-on-the-last-character-appends-to-the-line
  (let ((e (at (make-ed '("abc")) 0 2)))
    (feed-keys e "a" "!" :escape)
    (is (equal '("abc!") (text-of e)))))

(test a-on-an-empty-line-inserts-at-column-zero
  (let ((e (make-ed '(""))))
    (feed-keys e "a" "hi" :escape)
    (is (equal '("hi") (text-of e)))))

(test escape-steps-the-cursor-back-onto-the-last-typed-character
  (let ((e (make-ed '("abc"))))
    (feed-keys e "i" "XY")
    (is (equal '(0 2) (cursor-of e)))
    (feed-keys e :escape)
    (is (equal '(0 1) (cursor-of e)))
    (is (eq :normal (editor-mode e)))))

(test escape-at-column-zero-does-not-go-negative
  (let ((e (make-ed '("abc"))))
    (feed-keys e "i" :escape)
    (is (equal '(0 0) (cursor-of e)))
    (is (equal '("abc") (text-of e)))))

(test insert-mode-allows-the-column-past-the-end-of-the-line
  "Normal mode sits on a character, insert mode sits between them."
  (let ((e (at (make-ed '("ab")) 0 1)))
    (feed-keys e "a")
    (is (eq :insert (editor-mode e)))
    (is (equal '(0 2) (cursor-of e)))
    (feed-keys e :escape)
    (is (equal '(0 1) (cursor-of e)))))

(test typing-into-an-empty-buffer-works
  (let ((e (make-ed '(""))))
    (feed-keys e "i" "hello" :escape)
    (is (equal '("hello") (text-of e)))
    (is (equal '(0 4) (cursor-of e)))))

;;; --- Return ----------------------------------------------------------------

(test return-splits-a-line-mid-word
  (let ((e (at (make-ed '("abcdef")) 0 3)))
    (feed-keys e "i" :return :escape)
    (is (equal '("abc" "def") (text-of e)))))

(test return-at-column-zero-leaves-a-blank-line-above
  (let ((e (make-ed '("abc"))))
    (feed-keys e "i" :return :escape)
    (is (equal '("" "abc") (text-of e)))
    (is (equal '(1 0) (cursor-of e)))))

(test return-at-the-end-of-a-line-leaves-a-blank-line-below
  (let ((e (at (make-ed '("abc")) 0 2)))
    (feed-keys e "a" :return :escape)
    (is (equal '("abc" "") (text-of e)))
    (is (equal '(1 0) (cursor-of e)))))

(test return-then-typing-continues-on-the-new-line
  (let ((e (make-ed '(""))))
    (feed-keys e "i" "one" :return "two" :escape)
    (is (equal '("one" "two") (text-of e)))
    (is (equal '(1 2) (cursor-of e)))))

(test several-returns-make-several-lines
  (let ((e (make-ed '(""))))
    (feed-keys e "i" "a" :return "b" :return "c" :escape)
    (is (equal '("a" "b" "c") (text-of e)))))

;;; --- Backspace -------------------------------------------------------------

(test backspace-deletes-the-character-before-the-cursor
  (let ((e (make-ed '(""))))
    (feed-keys e "i" "abc" :backspace :escape)
    (is (equal '("ab") (text-of e)))))

(test backspace-at-column-one-deletes-the-first-character
  (let ((e (at (make-ed '("abc")) 0 1)))
    (feed-keys e "i" :backspace :escape)
    (is (equal '("bc") (text-of e)))))

(test backspace-at-column-zero-does-nothing-and-does-not-join-lines
  "vi's default BACKSPACE setting refuses to back over the start of a line."
  (let ((e (at (make-ed '("one" "two")) 1 0)))
    (feed-keys e "i" :backspace :escape)
    (is (equal '("one" "two") (text-of e)))
    (is (equal '(1 0) (cursor-of e)))))

(test backspacing-everything-leaves-an-empty-line
  (let ((e (at (make-ed '("abc")) 0 2)))
    (feed-keys e "a" :backspace :backspace :backspace :escape)
    (is (equal '("") (text-of e)))))

;;; --- Characters ------------------------------------------------------------

(test a-tab-can-be-typed
  (let ((e (make-ed '(""))))
    (feed-keys e "i" #\Tab "x" :escape)
    (is (equal (list (format nil "~Ax" #\Tab)) (text-of e)))))

(test punctuation-and-digits-insert-normally
  (let ((e (make-ed '(""))))
    (feed-keys e "i" "a1!_(-" :escape)
    (is (equal '("a1!_(-") (text-of e)))))

(test a-control-character-is-ignored-in-insert-mode
  (let ((e (make-ed '("ab"))))
    (feed-keys e "i" (code-char 1) :escape)
    (is (equal '("ab") (text-of e)))))

(test arrow-keys-move-the-cursor-in-insert-mode
  (let ((e (at (make-ed '("abcd" "efgh")) 0 2)))
    (feed-keys e "i" :left)
    (is (equal '(0 1) (cursor-of e)))
    (feed-keys e :right :right)
    (is (equal '(0 3) (cursor-of e)))
    (feed-keys e :down)
    (is (equal '(1 3) (cursor-of e)))
    (feed-keys e :up)
    (is (equal '(0 3) (cursor-of e)))
    (is (eq :insert (editor-mode e)))))

(test typing-marks-the-buffer-modified
  (let ((e (make-ed '("ab"))))
    (feed-keys e "i" "x" :escape)
    (is-true (buffer-modifiedp (editor-buffer e)))))

(test entering-insert-mode-without-typing-leaves-the-buffer-unmodified
  (let ((e (make-ed '("ab"))))
    (feed-keys e "i" :escape)
    (is-false (buffer-modifiedp (editor-buffer e)))))
