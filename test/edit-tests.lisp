;;;; test/edit-tests.lisp

(in-package #:lvi/test)

(in-suite edit)

;;; --- X ---------------------------------------------------------------------

(test x-deletes-the-character-under-the-cursor
  (let ((e (at (make-ed '("abcde")) 0 2)))
    (feed-keys e "x")
    (is (equal '("abde") (text-of e)))
    (is (equal '(0 2) (cursor-of e)))))

(test x-at-the-start-of-a-line-deletes-the-first-character
  (let ((e (make-ed '("abc"))))
    (feed-keys e "x")
    (is (equal '("bc") (text-of e)))
    (is (equal '(0 0) (cursor-of e)))))

(test x-on-the-last-character-steps-the-cursor-left
  (let ((e (at (make-ed '("abc")) 0 2)))
    (feed-keys e "x")
    (is (equal '("ab") (text-of e)))
    (is (equal '(0 1) (cursor-of e)))))

(test x-on-a-one-character-line-leaves-an-empty-line
  (let ((e (make-ed '("z"))))
    (feed-keys e "x")
    (is (equal '("") (text-of e)))
    (is (equal '(0 0) (cursor-of e)))
    (is (= 1 (buffer-line-count (editor-buffer e))))))

(test x-on-an-empty-line-does-nothing-and-beeps
  (let ((e (make-ed '(""))))
    (feed-keys e "x")
    (is (equal '("") (text-of e)))
    (is-true (lvi::editor-bell e))
    (is-false (buffer-modifiedp (editor-buffer e)))))

(test repeated-x-empties-a-line
  (let ((e (make-ed '("abc"))))
    (feed-keys e "xxx")
    (is (equal '("") (text-of e)))))

(test x-marks-the-buffer-modified
  (let ((e (make-ed '("abc"))))
    (is-false (buffer-modifiedp (editor-buffer e)))
    (feed-keys e "x")
    (is-true (buffer-modifiedp (editor-buffer e)))))

;;; --- DD --------------------------------------------------------------------

(test dd-deletes-the-current-line
  (let ((e (at (make-ed '("one" "two" "three")) 1 0)))
    (feed-keys e "dd")
    (is (equal '("one" "three") (text-of e)))
    (is (equal '(1 0) (cursor-of e)))))

(test dd-on-the-first-line-leaves-the-cursor-on-the-new-first-line
  (let ((e (make-ed '("one" "two"))))
    (feed-keys e "dd")
    (is (equal '("two") (text-of e)))
    (is (equal '(0 0) (cursor-of e)))))

(test dd-on-the-last-line-moves-the-cursor-up
  (let ((e (at (make-ed '("one" "two" "three")) 2 0)))
    (feed-keys e "dd")
    (is (equal '("one" "two") (text-of e)))
    (is (equal '(1 0) (cursor-of e)))))

(test dd-on-the-only-line-leaves-one-empty-line
  "Never an empty buffer: the line vector always has at least one entry."
  (let ((e (make-ed '("solitary"))))
    (feed-keys e "dd")
    (is (equal '("") (text-of e)))
    (is (= 1 (buffer-line-count (editor-buffer e))))
    (is (equal '(0 0) (cursor-of e)))))

(test dd-onto-a-shorter-line-clamps-the-column
  (let ((e (at (make-ed '("aaa" "long enough line" "bb")) 1 10)))
    (feed-keys e "dd")
    (is (equal '("aaa" "bb") (text-of e)))
    (is (equal '(1 1) (cursor-of e)))))

(test repeated-dd-empties-the-buffer-without-breaking-it
  (let ((e (make-ed '("one" "two" "three"))))
    (feed-keys e "dd" "dd" "dd" "dd")
    (is (equal '("") (text-of e)))
    (is (equal '(0 0) (cursor-of e)))))

(test dd-marks-the-buffer-modified
  (let ((e (make-ed '("one" "two"))))
    (feed-keys e "dd")
    (is-true (buffer-modifiedp (editor-buffer e)))))

;;; --- O ---------------------------------------------------------------------

(test o-opens-a-line-below-and-enters-insert-mode
  (let ((e (make-ed '("one" "two"))))
    (feed-keys e "o")
    (is (equal '("one" "" "two") (text-of e)))
    (is (equal '(1 0) (cursor-of e)))
    (is (eq :insert (editor-mode e)))))

(test o-on-the-last-line-appends-a-line
  (let ((e (at (make-ed '("one" "two")) 1 0)))
    (feed-keys e "o" "new" :escape)
    (is (equal '("one" "two" "new") (text-of e)))
    (is (equal '(2 2) (cursor-of e)))))

(test o-on-an-empty-buffer-makes-a-second-line
  (let ((e (make-ed '(""))))
    (feed-keys e "o" "text" :escape)
    (is (equal '("" "text") (text-of e)))))

(test o-then-typing-inserts-on-the-new-line
  (let ((e (make-ed '("first"))))
    (feed-keys e "o" "second" :escape)
    (is (equal '("first" "second") (text-of e)))
    (is (eq :normal (editor-mode e)))))

;;; --- The mutation primitives in isolation ----------------------------------

(test delete-char-at-reports-whether-it-did-anything
  (let ((b (lvi::buffer-from-lines '("abc" ""))))
    (is-true (delete-char-at b 0 1))
    (is (string= "ac" (buffer-line b 0)))
    (is-false (delete-char-at b 1 0))
    (is-false (delete-char-at b 0 99))
    (is-false (delete-char-at b 0 -1))))

(test insert-char-at-appends-when-the-column-is-past-the-end
  (let ((b (lvi::buffer-from-lines '("ab"))))
    (insert-char-at b 0 2 #\c)
    (is (string= "abc" (buffer-line b 0)))
    (insert-char-at b 0 0 #\z)
    (is (string= "zabc" (buffer-line b 0)))))

(test split-line-at-divides-a-line-in-two
  (let ((b (lvi::buffer-from-lines '("abcdef"))))
    (split-line-at b 0 3)
    (is (= 2 (buffer-line-count b)))
    (is (string= "abc" (buffer-line b 0)))
    (is (string= "def" (buffer-line b 1)))))

(test split-line-at-the-edges-leaves-a-blank-line
  (let ((b (lvi::buffer-from-lines '("abc"))))
    (split-line-at b 0 0)
    (is (equal '("" "abc") (coerce (buffer-lines b) 'list))))
  (let ((b (lvi::buffer-from-lines '("abc"))))
    (split-line-at b 0 3)
    (is (equal '("abc" "") (coerce (buffer-lines b) 'list)))))

(test insert-line-at-shifts-later-lines-down
  (let ((b (lvi::buffer-from-lines '("a" "c"))))
    (lvi::insert-line-at b 1 "b")
    (is (equal '("a" "b" "c") (coerce (buffer-lines b) 'list))))
  (let ((b (lvi::buffer-from-lines '("a" "b"))))
    (lvi::insert-line-at b 2 "c")
    (is (equal '("a" "b" "c") (coerce (buffer-lines b) 'list)))))

(test delete-line-at-returns-the-text-it-removed
  (let ((b (lvi::buffer-from-lines '("keep" "drop" "keep2"))))
    (is (string= "drop" (delete-line-at b 1)))
    (is (equal '("keep" "keep2") (coerce (buffer-lines b) 'list)))))
