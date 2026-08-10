;;;; test/buffer-tests.lisp

(in-package #:lvi/test)

(in-suite buffers)

(test empty-buffer-is-one-empty-line
  "The never-empty invariant: a buffer with no text still has a line."
  (let ((b (make-empty-buffer)))
    (is (= 1 (buffer-line-count b)))
    (is (string= "" (buffer-line b 0)))
    (is (string= "" (buffer-text b)))))

(test buffer-from-lines-keeps-every-line
  (let ((b (lvi::buffer-from-lines '("one" "two" "three"))))
    (is (= 3 (buffer-line-count b)))
    (is (string= "one" (buffer-line b 0)))
    (is (string= "two" (buffer-line b 1)))
    (is (string= "three" (buffer-line b 2)))))

(test buffer-from-an-empty-line-list-still-has-a-line
  (let ((b (lvi::buffer-from-lines '())))
    (is (= 1 (buffer-line-count b)))
    (is (string= "" (buffer-line b 0)))))

(test buffer-line-out-of-range-is-empty-not-an-error
  "Motions and the renderer index freely; a missing line reads as empty."
  (let ((b (lvi::buffer-from-lines '("a"))))
    (is (string= "" (buffer-line b 1)))
    (is (string= "" (buffer-line b -1)))
    (is (string= "" (buffer-line b 9999)))
    (is (= 0 (buffer-line-length b 5)))))

(test buffer-starts-unmodified
  (is-false (buffer-modifiedp (lvi::buffer-from-lines '("a"))))
  (is-false (buffer-modifiedp (make-empty-buffer))))

(test setting-a-line-marks-the-buffer-modified
  (let ((b (lvi::buffer-from-lines '("a"))))
    (setf (buffer-line b 0) "b")
    (is (string= "b" (buffer-line b 0)))
    (is-true (buffer-modifiedp b))))

(test buffer-text-joins-with-newlines-and-adds-no-trailing-one
  (let ((b (lvi::buffer-from-lines '("one" "two"))))
    (is (string= (format nil "one~%two") (buffer-text b))))
  (is (string= "solo" (buffer-text (lvi::buffer-from-lines '("solo"))))))

(test buffer-text-preserves-embedded-blank-lines
  (let ((b (lvi::buffer-from-lines '("a" "" "b"))))
    (is (= 3 (buffer-line-count b)))
    (is (string= (format nil "a~%~%b") (buffer-text b)))))

(test buffer-last-line-is-the-final-index
  (is (= 0 (lvi::buffer-last-line (make-empty-buffer))))
  (is (= 2 (lvi::buffer-last-line (lvi::buffer-from-lines '("a" "b" "c"))))))

(test buffer-handles-a-very-long-line
  (let* ((long (make-string 5000 :initial-element #\x))
         (b (lvi::buffer-from-lines (list long))))
    (is (= 5000 (buffer-line-length b 0)))
    (is (string= long (buffer-line b 0)))))

;;; --- Splitting text into lines ---------------------------------------------

(test split-drops-the-final-newline-but-keeps-real-blank-lines
  (is (equal '("a" "b") (lvi::split-text-into-lines (format nil "a~%b~%"))))
  (is (equal '("a" "b") (lvi::split-text-into-lines (format nil "a~%b"))))
  (is (equal '("a" "") (lvi::split-text-into-lines (format nil "a~%~%"))))
  (is (equal '("a" "" "") (lvi::split-text-into-lines (format nil "a~%~%~%")))))

(test split-of-the-empty-string-is-one-empty-line
  (is (equal '("") (lvi::split-text-into-lines "")))
  (is (equal '("") (lvi::split-text-into-lines (format nil "~%")))))

(test split-strips-carriage-returns-of-crlf-pairs
  (is (equal '("a" "b")
             (lvi::split-text-into-lines
              (concatenate 'string "a" (string #\Return) (string #\Newline)
                           "b" (string #\Return) (string #\Newline)))))
  ;; A bare CR in the middle of a line is data, not a line ending.
  (is (equal (list (concatenate 'string "a" (string #\Return) "b"))
             (lvi::split-text-into-lines
              (concatenate 'string "a" (string #\Return) "b")))))

(test utf8-length-counts-octets-not-characters
  (is (= 0 (lvi::utf8-length "")))
  (is (= 5 (lvi::utf8-length "plain")))
  (is (= 2 (lvi::utf8-length "é")))
  (is (= 3 (lvi::utf8-length "€")))
  (is (= 4 (lvi::utf8-length "𝄞"))))
