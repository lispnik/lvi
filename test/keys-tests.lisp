;;;; test/keys-tests.lisp — the escape-sequence decoder.
;;;;
;;;; READ-KEY takes a byte source rather than a file descriptor, so every
;;;; sequence below is exercised from a list of bytes: no terminal, no timing,
;;;; and the awkward cases -- a bare ESC, a truncated sequence, a mouse report
;;;; -- are as easy to test as an ordinary letter.

(in-package #:lvi/test)

(in-suite keys)

(defconstant +esc+ 27)

;;; --- Ordinary characters ---------------------------------------------------

(test plain-ascii-decodes-to-characters
  (is (equal '(#\a #\b #\c) (decode-keys "abc")))
  (is (equal '(#\Space) (decode-keys " ")))
  (is (equal '(#\: #\w #\q) (decode-keys ":wq"))))

(test carriage-return-and-newline-both-decode-to-return
  (is (equal '(:return) (decode-keys 13)))
  (is (equal '(:return) (decode-keys 10)))
  (is (equal '(#\a :return #\b) (decode-keys "a" 13 "b"))))

(test delete-and-backspace-bytes-both-decode-to-backspace
  (is (equal '(:backspace) (decode-keys 127)))
  (is (equal '(:backspace) (decode-keys 8))))

(test a-control-byte-decodes-to-its-character
  (is (equal (list (code-char 1)) (decode-keys 1)))
  (is (equal (list (code-char 9)) (decode-keys 9))))

(test an-exhausted-source-reports-eof
  (is (eq :eof (read-key (byte-source)))))

;;; --- ESC -------------------------------------------------------------------

(test esc-with-nothing-after-it-is-the-escape-key
  (is (equal '(:escape) (decode-keys +esc+)))
  (is (equal '(:escape) (decode-keys +esc+ :timeout))))

(test esc-followed-by-a-real-key-after-the-timeout-is-still-escape
  (is (equal '(:escape #\i) (decode-keys +esc+ :timeout "i"))))

;;; --- CSI sequences ---------------------------------------------------------

(test the-arrow-keys-decode-from-csi
  (is (equal '(:up) (decode-keys +esc+ "[A")))
  (is (equal '(:down) (decode-keys +esc+ "[B")))
  (is (equal '(:right) (decode-keys +esc+ "[C")))
  (is (equal '(:left) (decode-keys +esc+ "[D"))))

(test the-arrow-keys-decode-from-ss3
  "Terminals in application cursor mode send ESC O A rather than ESC [ A."
  (is (equal '(:up) (decode-keys +esc+ "OA")))
  (is (equal '(:down) (decode-keys +esc+ "OB")))
  (is (equal '(:right) (decode-keys +esc+ "OC")))
  (is (equal '(:left) (decode-keys +esc+ "OD"))))

(test home-end-and-delete-decode
  (is (equal '(:home) (decode-keys +esc+ "[H")))
  (is (equal '(:end) (decode-keys +esc+ "[F")))
  (is (equal '(:delete) (decode-keys +esc+ "[3~")))
  (is (equal '(:home) (decode-keys +esc+ "[1~")))
  (is (equal '(:end) (decode-keys +esc+ "[4~"))))

(test an-unknown-csi-sequence-is-swallowed-whole
  "The point of consuming a sequence we do not understand is that its bytes
must not end up typed into the user's file."
  (is (equal '(:unknown) (decode-keys +esc+ "[5~")))
  (is (equal '(:unknown #\a) (decode-keys +esc+ "[5~" "a"))))

(test an-sgr-mouse-report-is-swallowed-whole
  (is (equal '(:unknown) (decode-keys +esc+ "[<0;12;34M")))
  (is (equal '(:unknown #\x) (decode-keys +esc+ "[<0;12;34M" "x"))))

(test a-bracketed-paste-marker-is-swallowed-whole
  (is (equal '(:unknown #\h #\i) (decode-keys +esc+ "[200~" "hi"))))

(test a-truncated-csi-sequence-does-not-leak-characters
  (is (equal '(:unknown) (decode-keys +esc+ "[")))
  (is (equal '(:unknown) (decode-keys +esc+ "[1;2"))))

(test esc-followed-by-something-that-is-neither-csi-nor-ss3
  (is (equal '(:unknown) (decode-keys +esc+ "Z"))))

(test a-truncated-ss3-sequence-decodes-as-escape
  (is (equal '(:escape) (decode-keys +esc+ "O"))))

;;; --- UTF-8 -----------------------------------------------------------------

(test a-two-byte-utf8-character-decodes-to-one-character
  (is (equal '(#\é) (decode-keys #xc3 #xa9))))

(test a-three-byte-utf8-character-decodes-to-one-character
  (is (equal '(#\€) (decode-keys #xe2 #x82 #xac))))

(test a-four-byte-utf8-character-decodes-to-one-character
  (is (equal (list (code-char #x1d11e)) (decode-keys #xf0 #x9d #x84 #x9e))))

(test utf8-characters-decode-in-a-run-with-ascii
  (is (equal (list #\a #\é #\b) (decode-keys "a" #xc3 #xa9 "b"))))

(test a-malformed-utf8-sequence-yields-the-replacement-character
  (is (equal (list #\Replacement_Character) (decode-keys #x80)))
  (is (equal (list #\Replacement_Character) (decode-keys #xff)))
  ;; A lead byte whose continuation never arrives.
  (is (equal (list #\Replacement_Character) (decode-keys #xc3))))

;;; --- Decoded keys drive the editor -----------------------------------------

(test decoded-keys-can-be-fed-straight-to-the-editor
  "The decoder's output type and FEED-KEY's input type are the same thing;
this is the seam where the terminal half meets the tested half."
  (let ((e (make-ed '("abc")))
        (keys (decode-keys "ix" +esc+ :timeout "dd")))
    (is (equal (list #\i #\x :escape #\d #\d) keys))
    (apply #'feed-keys e keys)
    (is (equal '("") (text-of e)))))

(test arrow-keys-decoded-from-bytes-move-the-cursor
  (let ((e (make-ed '("abcd" "efgh"))))
    (apply #'feed-keys e (decode-keys +esc+ "[C" +esc+ "[C" +esc+ "[B"))
    (is (equal '(1 2) (cursor-of e)))))

;;; --- The window size -------------------------------------------------------

(test the-winsize-ioctl-agrees-with-stty
  "A regression test for the variadic-ioctl bug.

Declared with fixed arity, the TIOCGWINSZ ioctl fails outright on Apple arm64 --
returning -1 and leaving the struct untouched -- because variadic arguments are
passed on the stack there.  TERMINAL-SIZE would then silently fall back to
forking stty on every keystroke.  Both mechanisms must agree.

Skipped where there is no controlling terminal, which is the normal case under
CI and when the suite is run from a pipe."
  (if (not (lvi::have-tty-p))
      (skip "no controlling terminal")
      (multiple-value-bind (ioctl-rows ioctl-cols) (lvi::winsize-via-ioctl)
        (multiple-value-bind (stty-rows stty-cols) (lvi::winsize-via-stty)
          (is-true ioctl-rows
                   "the TIOCGWINSZ ioctl returned nothing; is it declared variadic?")
          (when (and ioctl-rows stty-rows)
            (is (= ioctl-rows stty-rows))
            (is (= ioctl-cols stty-cols)))
          (multiple-value-bind (rows cols) (terminal-size)
            (is (plusp rows))
            (is (plusp cols)))))))
