;;;; test/file-tests.lisp

(in-package #:lvi/test)

(in-suite files)

(test loading-a-file-splits-it-into-lines
  (with-temp-file (path (format nil "one~%two~%three~%"))
    (let ((b (load-buffer path)))
      (is (= 3 (buffer-line-count b)))
      (is (equal '("one" "two" "three") (coerce (buffer-lines b) 'list)))
      (is-false (buffer-modifiedp b))
      (is-false (buffer-new-file-p b))
      (is (string= (namestring path) (buffer-filename b))))))

(test a-file-without-a-trailing-newline-gains-no-phantom-line
  (with-temp-file (path (format nil "one~%two"))
    (let ((b (load-buffer path)))
      (is (= 2 (buffer-line-count b)))
      (is (string= "two" (buffer-line b 1))))))

(test a-crlf-file-loads-without-carriage-returns
  (with-temp-file (path (concatenate 'string
                                     "one" (string #\Return) (string #\Newline)
                                     "two" (string #\Return) (string #\Newline)))
    (let ((b (load-buffer path)))
      (is (= 2 (buffer-line-count b)))
      (is (string= "one" (buffer-line b 0)))
      (is (string= "two" (buffer-line b 1))))))

(test an-empty-file-loads-as-one-empty-line
  (with-temp-file (path "")
    (let ((b (load-buffer path)))
      (is (= 1 (buffer-line-count b)))
      (is (string= "" (buffer-line b 0))))))

(test a-file-of-only-blank-lines-keeps-them
  (with-temp-file (path (format nil "~%~%~%"))
    (is (= 3 (buffer-line-count (load-buffer path))))))

(test a-missing-file-opens-as-a-new-file
  (with-temp-file (path)
    (let ((b (load-buffer path)))
      (is-true (buffer-new-file-p b))
      (is (= 1 (buffer-line-count b)))
      (is (string= "" (buffer-line b 0)))
      (is (string= (namestring path) (buffer-filename b)))
      (is-false (buffer-modifiedp b)))))

(test loading-a-directory-signals-lvi-error
  (signals lvi-error (load-buffer (uiop:temporary-directory))))

(test saving-writes-every-line-with-a-trailing-newline
  (with-temp-file (path)
    (let ((b (lvi::buffer-from-lines '("one" "two"))))
      (save-buffer b path)
      (is (string= (format nil "one~%two~%") (file-contents path))))))

(test saving-reports-line-and-octet-counts
  (with-temp-file (path)
    (let ((b (lvi::buffer-from-lines '("one" "two"))))
      (multiple-value-bind (lines octets) (save-buffer b path)
        (is (= 2 lines))
        ;; "one\n" + "two\n"
        (is (= 8 octets))
        (is (= octets (length (file-contents path))))))))

(test saving-counts-multibyte-characters-as-octets
  (with-temp-file (path)
    (let ((b (lvi::buffer-from-lines '("é€"))))
      (multiple-value-bind (lines octets) (save-buffer b path)
        (is (= 1 lines))
        ;; 2 octets + 3 octets + the newline.
        (is (= 6 octets))))))

(test saving-clears-the-modified-flag-and-adopts-the-name
  (with-temp-file (path)
    (let ((b (lvi::buffer-from-lines '("x"))))
      (setf (buffer-modifiedp b) t
            (buffer-new-file-p b) t)
      (save-buffer b path)
      (is-false (buffer-modifiedp b))
      (is-false (buffer-new-file-p b))
      (is (string= (namestring path) (buffer-filename b))))))

(test saving-with-no-filename-anywhere-signals-lvi-error
  (let ((b (lvi::buffer-from-lines '("x"))))
    (signals lvi-error (save-buffer b))))

(test saving-creates-a-file-that-did-not-exist
  (with-temp-file (path)
    (is-false (probe-file path))
    (save-buffer (lvi::buffer-from-lines '("new")) path)
    (is-true (probe-file path))
    (is (string= (format nil "new~%") (file-contents path)))))

(test a-write-then-read-round-trips-exactly
  (with-temp-file (path)
    (let ((lines '("first" "" "third with spaces" "  indented")))
      (save-buffer (lvi::buffer-from-lines lines) path)
      (is (equal lines (coerce (buffer-lines (load-buffer path)) 'list))))))

(test an-empty-buffer-round-trips-as-a-single-newline
  (with-temp-file (path)
    (save-buffer (make-empty-buffer) path)
    (is (string= (format nil "~%") (file-contents path)))
    (is (= 1 (buffer-line-count (load-buffer path))))))
