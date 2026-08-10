;;;; test/undo-tests.lisp

(in-package #:lvi/test)

(in-suite undoing)

(test u-undoes-x
  (let ((e (at (make-ed '("abcde")) 0 2)))
    (feed-keys e "x")
    (is (equal '("abde") (text-of e)))
    (feed-keys e "u")
    (is (equal '("abcde") (text-of e)))))

(test u-undoes-dd
  (let ((e (at (make-ed '("one" "two" "three")) 1 0)))
    (feed-keys e "dd")
    (is (equal '("one" "three") (text-of e)))
    (feed-keys e "u")
    (is (equal '("one" "two" "three") (text-of e)))))

(test u-undoes-dd-of-the-only-line
  (let ((e (make-ed '("solitary"))))
    (feed-keys e "dd" "u")
    (is (equal '("solitary") (text-of e)))))

(test u-undoes-o
  (let ((e (make-ed '("one" "two"))))
    (feed-keys e "o" "inserted" :escape)
    (is (equal '("one" "inserted" "two") (text-of e)))
    (feed-keys e "u")
    (is (equal '("one" "two") (text-of e)))))

(test u-undoes-an-entire-insert-session-not-one-character
  "Vi snapshots on entering insert mode, so a whole typing run undoes at once."
  (let ((e (make-ed '("start"))))
    (feed-keys e "i" "many characters typed" :escape)
    (is (equal '("many characters typedstart") (text-of e)))
    (feed-keys e "u")
    (is (equal '("start") (text-of e)))))

(test u-undoes-a-multi-line-insert-session-at-once
  (let ((e (make-ed '(""))))
    (feed-keys e "i" "one" :return "two" :return "three" :escape)
    (is (equal '("one" "two" "three") (text-of e)))
    (feed-keys e "u")
    (is (equal '("") (text-of e)))
    (is (= 1 (buffer-line-count (editor-buffer e))))))

(test u-toggles-so-a-second-u-redoes
  (let ((e (make-ed '("abcde"))))
    (feed-keys e "x")
    (is (equal '("bcde") (text-of e)))
    (feed-keys e "u")
    (is (equal '("abcde") (text-of e)))
    (feed-keys e "u")
    (is (equal '("bcde") (text-of e)))
    (feed-keys e "u")
    (is (equal '("abcde") (text-of e)))))

(test u-restores-the-cursor-position
  (let ((e (at (make-ed '("one" "two" "three")) 2 3)))
    (feed-keys e "dd")
    (is (equal '(1 2) (cursor-of e)))
    (feed-keys e "u")
    (is (equal '(2 3) (cursor-of e)))))

(test u-restores-the-modified-flag
  (let ((e (make-ed '("abc"))))
    (is-false (buffer-modifiedp (editor-buffer e)))
    (feed-keys e "x")
    (is-true (buffer-modifiedp (editor-buffer e)))
    (feed-keys e "u")
    (is-false (buffer-modifiedp (editor-buffer e)))
    (feed-keys e "u")
    (is-true (buffer-modifiedp (editor-buffer e)))))

(test u-with-nothing-to-undo-reports-and-changes-nothing
  (let ((e (make-ed '("abc"))))
    (feed-keys e "u")
    (is (equal '("abc") (text-of e)))
    (is (string= "Already at oldest change" (editor-message e)))
    (is-true (lvi::editor-bell e))))

(test undo-only-remembers-the-most-recent-change
  "One level, as in the original vi: the older change is gone for good."
  (let ((e (make-ed '("abcde"))))
    (feed-keys e "x")                   ; "bcde"
    (feed-keys e "x")                   ; "cde"
    (feed-keys e "u")
    (is (equal '("bcde") (text-of e)))
    (feed-keys e "u")
    (is (equal '("cde") (text-of e)))))

(test a-failed-x-does-not-become-an-undoable-change
  "X on an empty line changes nothing, and must not discard the snapshot from
the change before it."
  (let ((e (make-ed '("abc" ""))))
    (feed-keys e "x")                   ; deletes 'a'
    (is (equal '("bc" "") (text-of e)))
    (feed-keys e "j" "x")               ; nothing to delete on the blank line
    (is (equal '("bc" "") (text-of e)))
    (feed-keys e "u")
    (is (equal '("abc" "") (text-of e)))))

(test the-undo-snapshot-does-not-alias-the-live-buffer
  "Later edits must not reach back and change what U will restore."
  (let ((e (make-ed '("one" "two"))))
    (feed-keys e "x")                   ; snapshot holds ("one" "two")
    (feed-keys e "j" "x")               ; a second change to a different line
    (feed-keys e "u")
    (is (equal '("ne" "two") (text-of e)))))
