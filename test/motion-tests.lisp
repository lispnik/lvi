;;;; test/motion-tests.lisp
;;;;
;;;; Two kinds of test here.  The motion functions are called directly, since
;;;; they are pure and return a raw position; H, J, K and L are exercised
;;;; through FEED-KEYS instead, because for them the interesting behaviour is
;;;; precisely the clamping that FEED-KEY applies afterwards.

(in-package #:lvi/test)

(in-suite motion)

(defun move (function lines line col)
  "Apply FUNCTION to a buffer over LINES at LINE, COL, returning (LINE COL)."
  (multiple-value-bind (new-line new-col)
      (funcall function (lvi::buffer-from-lines lines) line col)
    (list new-line new-col)))

(defun move-vertically (function lines line col goal)
  "Apply a vertical FUNCTION, which also takes the sticky column GOAL."
  (multiple-value-bind (new-line new-col)
      (funcall function (lvi::buffer-from-lines lines) line col goal)
    (list new-line new-col)))

;;; --- Character classes -----------------------------------------------------

(test char-class-splits-words-from-punctuation-and-space
  (is (eq :word (char-class #\a)))
  (is (eq :word (char-class #\Z)))
  (is (eq :word (char-class #\7)))
  (is (eq :word (char-class #\_)))
  (is (eq :space (char-class #\Space)))
  (is (eq :space (char-class #\Tab)))
  (is (eq :punct (char-class #\.)))
  (is (eq :punct (char-class #\()))
  (is (eq :punct (char-class #\-))))

(test class-at-reports-empty-for-a-blank-line
  (let ((b (lvi::buffer-from-lines '("ab" ""))))
    (is (eq :word (lvi::class-at b 0 0)))
    (is (eq :empty (lvi::class-at b 1 0)))
    ;; Past the end of a line there is no character either.
    (is (eq :empty (lvi::class-at b 0 5)))))

;;; --- H, J, K, L through the dispatcher -------------------------------------

(test h-and-l-move-within-the-line
  (let ((e (at (make-ed '("abcde")) 0 2)))
    (is (equal '(0 1) (cursor-of (feed-keys e "h"))))
    (is (equal '(0 2) (cursor-of (feed-keys e "l"))))
    (is (equal '(0 3) (cursor-of (feed-keys e "l"))))))

(test h-at-column-zero-does-not-wrap-to-the-previous-line
  (let ((e (at (make-ed '("abc" "def")) 1 0)))
    (is (equal '(1 0) (cursor-of (feed-keys e "h"))))
    (is (equal '(1 0) (cursor-of (feed-keys e "hhh"))))))

(test l-at-the-end-of-a-line-does-not-wrap
  (let ((e (at (make-ed '("abc" "def")) 0 2)))
    (is (equal '(0 2) (cursor-of (feed-keys e "l"))))
    (is (equal '(0 2) (cursor-of (feed-keys e "lll"))))))

(test l-on-an-empty-line-stays-at-column-zero
  (is (equal '(0 0) (cursor-of (feed-keys (make-ed '("")) "l")))))

(test j-and-k-move-between-lines
  (let ((e (make-ed '("one" "two" "three"))))
    (is (equal '(1 0) (cursor-of (feed-keys e "j"))))
    (is (equal '(2 0) (cursor-of (feed-keys e "j"))))
    (is (equal '(1 0) (cursor-of (feed-keys e "k"))))))

(test j-on-the-last-line-and-k-on-the-first-stay-put
  (let ((e (make-ed '("one" "two"))))
    (is (equal '(0 0) (cursor-of (feed-keys e "k"))))
    (feed-keys e "j")
    (is (equal '(1 0) (cursor-of (feed-keys e "j"))))))

(test j-onto-a-shorter-line-clamps-the-column
  (let ((e (at (make-ed '("longer line" "hi")) 0 8)))
    (is (equal '(1 1) (cursor-of (feed-keys e "j"))))))

(test the-sticky-column-is-restored-on-a-long-enough-line
  "Walking down through a short line and out the other side returns to the
column the cursor started in -- the whole point of tracking a goal separately."
  (let ((e (at (make-ed '("a long first line" "hi" "another long line")) 0 11)))
    (is (equal '(1 1) (cursor-of (feed-keys e "j"))))
    (is (equal '(2 11) (cursor-of (feed-keys e "j"))))))

(test a-horizontal-move-resets-the-sticky-column
  (let ((e (at (make-ed '("a long first line" "hi" "another long line")) 0 11)))
    (feed-keys e "h")                   ; now at column 10, goal 10
    (feed-keys e "j")                   ; clamped to column 1 on "hi"
    (is (equal '(2 10) (cursor-of (feed-keys e "j"))))))

(test dollar-makes-j-track-the-end-of-each-line
  "After $, vi holds the right-hand edge however ragged the lines are."
  (let ((e (make-ed '("first line" "hi" "a much longer line"))))
    (is (equal '(0 9) (cursor-of (feed-keys e "$"))))
    (is (equal '(1 1) (cursor-of (feed-keys e "j"))))
    (is (equal '(2 17) (cursor-of (feed-keys e "j"))))))

(test j-and-k-on-an-empty-line-sit-at-column-zero
  (let ((e (at (make-ed '("abcdef" "" "ghijkl")) 0 4)))
    (is (equal '(1 0) (cursor-of (feed-keys e "j"))))
    (is (equal '(2 4) (cursor-of (feed-keys e "j"))))))

;;; --- 0, $, gg and G --------------------------------------------------------

(test zero-goes-to-the-start-of-the-line
  (is (equal '(0 0) (move #'motion-line-start '("  hello") 0 5)))
  (is (equal '(1 0) (cursor-of (feed-keys (at (make-ed '("ab" "cdef")) 1 3) "0")))))

(test dollar-goes-to-the-last-character
  (is (equal '(0 4) (move #'motion-line-end '("hello") 0 0)))
  (is (equal '(0 0) (move #'motion-line-end '("x") 0 0))))

(test dollar-on-an-empty-line-is-column-zero
  (is (equal '(0 0) (move #'motion-line-end '("") 0 0))))

(test first-non-blank-skips-leading-whitespace
  (let ((b (lvi::buffer-from-lines (list "  foo" "bar" "" "   "))))
    (is (= 2 (lvi::first-non-blank b 0)))
    (is (= 0 (lvi::first-non-blank b 1)))
    (is (= 0 (lvi::first-non-blank b 2)))
    ;; An all-blank line has no non-blank to find; vi leaves you on its last
    ;; column rather than nowhere.
    (is (= 2 (lvi::first-non-blank b 3)))))

(test gg-goes-to-the-first-non-blank-of-the-first-line
  (is (equal '(0 2) (move #'motion-buffer-start '("  first" "second") 1 3)))
  (is (equal '(0 3) (cursor-of (feed-keys (at (make-ed '("   top" "mid" "end")) 2 1) "gg")))))

(test capital-g-goes-to-the-first-non-blank-of-the-last-line
  (is (equal '(1 3) (move #'motion-buffer-end '("first" "   last") 0 0)))
  (is (equal '(2 0) (cursor-of (feed-keys (make-ed '("a" "b" "c")) "G")))))

(test gg-and-g-on-a-one-line-buffer-stay-on-it
  (let ((e (make-ed '("only"))))
    (is (equal '(0 0) (cursor-of (feed-keys e "G"))))
    (is (equal '(0 0) (cursor-of (feed-keys e "gg"))))))

;;; --- W ---------------------------------------------------------------------

(test w-moves-to-the-start-of-the-next-word
  (is (equal '(0 6) (move #'motion-word-forward '("hello world") 0 0)))
  (is (equal '(0 6) (move #'motion-word-forward '("hello world") 0 4))))

(test w-from-the-last-word-of-the-buffer-stays-on-its-last-character
  (is (equal '(0 10) (move #'motion-word-forward '("hello world") 0 6)))
  (is (equal '(0 10) (move #'motion-word-forward '("hello world") 0 10))))

(test w-treats-punctuation-as-its-own-word
  "\"foo.bar\" is three words: foo, the dot, and bar."
  (is (equal '(0 3) (move #'motion-word-forward '("foo.bar") 0 0)))
  (is (equal '(0 4) (move #'motion-word-forward '("foo.bar") 0 3)))
  (is (equal '(0 6) (move #'motion-word-forward '("foo.bar") 0 4))))

(test w-crosses-a-run-of-punctuation-as-one-word
  (is (equal '(0 5) (move #'motion-word-forward '("foo->bar") 0 3)))
  (is (equal '(0 3) (move #'motion-word-forward '("foo->bar") 0 0))))

(test w-skips-runs-of-whitespace
  (is (equal '(0 4) (move #'motion-word-forward '("a   b") 0 0)))
  (is (equal '(0 2) (move #'motion-word-forward (list (format nil "a~Ab" #\Tab)) 0 0))))

(test w-from-inside-leading-whitespace-lands-on-the-first-word
  (is (equal '(0 2) (move #'motion-word-forward '("  foo") 0 0)))
  (is (equal '(0 2) (move #'motion-word-forward '("  foo") 0 1))))

(test w-crosses-a-line-break
  "A word never spans a newline, so W on the last word of a line lands on the
first word of the next -- not past it."
  (is (equal '(1 0) (move #'motion-word-forward '("foo" "bar") 0 0)))
  (is (equal '(1 0) (move #'motion-word-forward '("foo" "bar") 0 2)))
  (is (equal '(1 2) (move #'motion-word-forward '("foo" "  bar") 0 1))))

(test w-stops-on-a-blank-line
  (let ((lines '("foo" "" "bar")))
    (is (equal '(1 0) (move #'motion-word-forward lines 0 0)))
    (is (equal '(2 0) (move #'motion-word-forward lines 1 0)))))

(test w-stops-on-each-of-several-consecutive-blank-lines
  (let ((lines '("a" "" "" "b")))
    (is (equal '(1 0) (move #'motion-word-forward lines 0 0)))
    (is (equal '(2 0) (move #'motion-word-forward lines 1 0)))
    (is (equal '(3 0) (move #'motion-word-forward lines 2 0)))))

(test w-into-trailing-whitespace-stops-at-the-end-of-the-buffer
  "There is no word left to reach, so W runs out of buffer on the last column."
  (is (equal '(0 4) (move #'motion-word-forward '("foo  ") 0 0)))
  (is (equal '(0 4) (move #'motion-word-forward '("foo  ") 0 3))))

(test w-on-an-empty-buffer-stays-put
  (is (equal '(0 0) (move #'motion-word-forward '("") 0 0))))

;;; --- B ---------------------------------------------------------------------

(test b-moves-to-the-start-of-the-previous-word
  (is (equal '(0 6) (move #'motion-word-back '("hello world") 0 8)))
  (is (equal '(0 0) (move #'motion-word-back '("hello world") 0 6))))

(test b-from-inside-a-word-goes-to-its-own-start
  (is (equal '(0 0) (move #'motion-word-back '("hello world") 0 3))))

(test b-at-the-start-of-the-buffer-stays-put
  (is (equal '(0 0) (move #'motion-word-back '("hello") 0 0)))
  (is (equal '(0 0) (move #'motion-word-back '("") 0 0))))

(test b-treats-punctuation-as-its-own-word
  (is (equal '(0 3) (move #'motion-word-back '("foo.bar") 0 4)))
  (is (equal '(0 0) (move #'motion-word-back '("foo.bar") 0 3))))

(test b-crosses-a-line-break-to-the-previous-lines-last-word
  (is (equal '(0 0) (move #'motion-word-back '("foo" "bar") 1 0)))
  (is (equal '(0 4) (move #'motion-word-back '("one two" "bar") 1 0)))
  ;; From inside a word, B goes to that word's own start and does not cross.
  (is (equal '(1 0) (move #'motion-word-back '("one two" "bar") 1 2))))

(test b-from-column-zero-of-a-line-after-a-blank-one-stops-on-the-blank
  (let ((lines '("foo" "" "bar")))
    (is (equal '(1 0) (move #'motion-word-back lines 2 0)))
    (is (equal '(0 0) (move #'motion-word-back lines 1 0)))))

(test b-over-leading-whitespace-reaches-the-start-of-the-buffer
  (is (equal '(0 0) (move #'motion-word-back '("   foo") 0 3))))

(test b-skips-whitespace-between-words
  (is (equal '(0 0) (move #'motion-word-back '("a     b") 0 6))))

(test w-and-b-are-inverse-across-a-simple-sentence
  (let ((lines '("the quick brown fox")))
    (loop for start in '(4 10 16)
          do (is (equal (list 0 start)
                        (move #'motion-word-back lines 0
                              (second (move #'motion-word-forward lines 0 start))))))))

;;; --- The vertical motions in isolation -------------------------------------

(test motion-down-clamps-to-the-last-line
  (is (equal '(1 0) (move-vertically #'motion-down '("a" "b") 1 0 0)))
  (is (equal '(1 0) (move-vertically #'motion-down '("a" "b") 0 0 0))))

(test motion-up-clamps-to-the-first-line
  (is (equal '(0 0) (move-vertically #'motion-up '("a" "b") 0 0 0)))
  (is (equal '(0 0) (move-vertically #'motion-up '("a" "b") 1 0 0))))

(test motion-down-honours-the-goal-column-over-the-current-one
  (is (equal '(1 5) (move-vertically #'motion-down '("short" "much longer") 0 1 5))))
