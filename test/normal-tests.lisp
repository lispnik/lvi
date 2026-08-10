;;;; test/normal-tests.lisp — the key state machine itself.

(in-package #:lvi/test)

(in-suite normal)

;;; --- The G prefix ----------------------------------------------------------

(test g-alone-leaves-a-prefix-pending
  (let ((e (make-ed '("a" "b"))))
    (feed-keys e "g")
    (is (eq :g (editor-pending e)))
    (is (equal '(0 0) (cursor-of e)))))

(test gg-completes-the-prefix-and-clears-it
  (let ((e (at (make-ed '("a" "b" "c")) 2 0)))
    (feed-keys e "gg")
    (is (null (editor-pending e)))
    (is (equal '(0 0) (cursor-of e)))))

(test g-followed-by-another-command-runs-that-command
  "G is a prefix, not an operator, so an unrecognised second key is simply the
next command -- which is what vi does."
  (let ((e (make-ed '("abc"))))
    (feed-keys e "g" "x")
    (is (null (editor-pending e)))
    (is (equal '("bc") (text-of e)))
    (is-true (lvi::editor-bell e))))

(test escape-cancels-a-pending-g
  (let ((e (at (make-ed '("a" "b")) 1 0)))
    (feed-keys e "g" :escape)
    (is (null (editor-pending e)))
    (is (equal '(1 0) (cursor-of e)))))

;;; --- The D operator --------------------------------------------------------

(test d-alone-leaves-an-operator-pending
  (let ((e (make-ed '("a" "b"))))
    (feed-keys e "d")
    (is (eq :d (editor-pending e)))
    (is (equal '("a" "b") (text-of e)))))

(test d-followed-by-a-key-that-is-not-d-aborts-and-discards-it
  "An operator awaiting a motion it did not get abandons the whole command;
unlike the G prefix, the second key is NOT then executed on its own."
  (let ((e (make-ed '("abc" "def"))))
    (feed-keys e "d" "x")
    (is (null (editor-pending e)))
    (is (equal '("abc" "def") (text-of e)))
    (is-true (lvi::editor-bell e))))

(test escape-cancels-a-pending-d
  (let ((e (make-ed '("a" "b"))))
    (feed-keys e "d" :escape)
    (is (null (editor-pending e)))
    (is (equal '("a" "b") (text-of e)))))

(test d-then-d-deletes-even-with-keys-in-between-cancelled
  (let ((e (make-ed '("one" "two"))))
    (feed-keys e "d" :escape "dd")
    (is (equal '("two") (text-of e)))))

;;; --- Unknown keys ----------------------------------------------------------

(test an-unknown-normal-mode-key-beeps-and-changes-nothing
  (let ((e (at (make-ed '("abc")) 0 1)))
    (feed-keys e "Z")
    (is (equal '("abc") (text-of e)))
    (is (equal '(0 1) (cursor-of e)))
    (is-true (lvi::editor-bell e))
    (is-false (buffer-modifiedp (editor-buffer e)))))

(test several-unknown-keys-still-leave-the-buffer-alone
  (let ((e (make-ed '("abc"))))
    (feed-keys e "QWERTY" "%^&*")
    (is (equal '("abc") (text-of e)))
    (is-false (buffer-modifiedp (editor-buffer e)))))

(test the-bell-is-cleared-by-the-next-successful-command
  (let ((e (make-ed '("abc"))))
    (feed-keys e "Z")
    (is-true (lvi::editor-bell e))
    (feed-keys e "l")
    (is-false (lvi::editor-bell e))))

;;; --- Arrow keys ------------------------------------------------------------

(test arrow-keys-behave-as-hjkl-in-normal-mode
  (let ((e (make-ed '("abcd" "efgh"))))
    (feed-keys e :right :right)
    (is (equal '(0 2) (cursor-of e)))
    (feed-keys e :down)
    (is (equal '(1 2) (cursor-of e)))
    (feed-keys e :left)
    (is (equal '(1 1) (cursor-of e)))
    (feed-keys e :up)
    (is (equal '(0 1) (cursor-of e)))))

;;; --- Mode transitions ------------------------------------------------------

(test the-editor-starts-in-normal-mode
  (is (eq :normal (editor-mode (make-ed '("a"))))))

(test normal-to-insert-and-back
  (let ((e (make-ed '("abc"))))
    (feed-keys e "i")
    (is (eq :insert (editor-mode e)))
    (feed-keys e :escape)
    (is (eq :normal (editor-mode e)))))

(test normal-to-ex-and-back-via-escape
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":")
    (is (eq :ex (editor-mode e)))
    (is (string= "" (editor-ex-line e)))
    (feed-keys e :escape)
    (is (eq :normal (editor-mode e)))))

(test a-colon-typed-in-insert-mode-is-just-a-character
  (let ((e (make-ed '(""))))
    (feed-keys e "i" ":" :escape)
    (is (equal '(":") (text-of e)))
    (is (eq :normal (editor-mode e)))))

;;; --- Invariants that hold after every key ----------------------------------

(test the-cursor-is-always-inside-the-buffer
  (let ((e (make-ed '("one" "" "three"))))
    (dolist (key '(#\j #\j #\j #\l #\l #\l #\k #\$ #\G #\0 #\x #\u))
      (feed-key e key)
      (is (< (editor-line e) (buffer-line-count (editor-buffer e))))
      (is (>= (editor-line e) 0))
      (is (>= (editor-col e) 0))
      (is (<= (editor-col e)
              (max 0 (1- (buffer-line-length (editor-buffer e)
                                             (editor-line e)))))))))

(test a-message-is-cleared-by-the-next-key
  (let ((e (make-ed '("abc"))))
    (feed-keys e ":" "nope" :return)
    (is-true (editor-message e))
    (feed-keys e "l")
    (is-false (editor-message e))))

(test feed-keys-accepts-strings-characters-and-keywords-together
  (let ((e (make-ed '("abc"))))
    (feed-keys e "i" #\X "YZ" :escape)
    (is (equal '("XYZabc") (text-of e)))))
