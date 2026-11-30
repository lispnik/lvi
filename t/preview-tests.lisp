;;;; t/preview-tests.lisp — the window while :s :g / ? are being typed
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :preview :in :lvi)
(in-suite :preview)

(defun typing (text keys &key (rows 8) (cols 30))
  "What the screen shows once KEYS have been typed and the editor waits for more:
(values rows attribute-rows editor cursor-line), the attributes as lists of numbers."
  (let ((ed (make-test-editor text :rows rows :cols cols))
        (shot nil))
    (setf (lvi::editor-before-block-fn ed)
          (lambda (e)
            (let ((g (lvi::render e)))
              (setf shot (list (loop for r below (lvi::grid-rows g)
                                     collect (string-right-trim " " (lvi::grid-row-string g r)))
                               (loop for r below (lvi::grid-rows g)
                                     collect (loop for c below (lvi::grid-cols g)
                                                   collect (aref (lvi::grid-attrs g) (+ (* r (lvi::grid-cols g)) c))))
                               (lvi::cursor-line e))))))
    (run-keys nil keys :ed ed)
    (values (first shot) (second shot) ed (third shot))))

(defun marked (attrs row attr)
  "The columns of ROW drawn with ATTR."
  (loop for a in (nth row attrs) for c from 0 when (= a attr) collect c))

(test substitute-pattern-is-marked
  (multiple-value-bind (rows attrs) (typing (nl "|foo bar foo" "foo") ":s/fo")
    (is (string= "foo bar foo" (first rows)))
    (is (string= ":s/fo" (car (last rows))))
    (is (equal '(0 1 8 9) (marked attrs 0 2)))
    ;; Only the lines of the range.
    (is (null (marked attrs 1 2)))))

(test substitute-shows-the-replacement
  (multiple-value-bind (rows attrs ed) (typing (nl "|foo bar foo" "foo") ":s/foo/xy")
    (is (string= "xy bar foo" (first rows)))
    (is (equal '(0 1) (marked attrs 0 lvi::+attr-changed+)))
    (is (string= "foo" (second rows)))
    ;; Nothing has changed.
    (is (string= (nl "foo bar foo" "foo") (lvi:buffer-string (lvi:editor-buffer ed)))))
  (multiple-value-bind (rows attrs) (typing (nl "|foo bar foo" "foo") ":%s/foo/xy/g")
    (is (equal '("xy bar xy" "xy") (subseq rows 0 2)))
    (is (equal '(0 1 7 8) (marked attrs 0 lvi::+attr-changed+))))
  ;; & and groups are expanded; deleting shows the line without the match.
  (is (string= "[foo] bar foo" (first (typing "|foo bar foo" ":s/foo/[&]"))))
  (is (string= "bar-foo" (first (typing "|foo bar" ":s/\\(foo\\) \\(bar\\)/\\2-\\1"))))
  (is (string= " bar foo" (first (typing "|foo bar foo" ":s/foo/")))))

(test preview-ends-with-the-command-line
  (let ((ed (run-keys (nl "|foo bar" "foo") ":%s/foo/xy/g<CR>")))
    (is (null (lvi::editor-preview ed)))
    (is (string= (nl "xy bar" "xy") (lvi:buffer-string (lvi:editor-buffer ed)))))
  (multiple-value-bind (rows attrs ed) (typing (nl "|foo bar" "foo") ":%s/foo/xy/g<Esc>")
    (declare (ignore attrs))
    (is (equal '("foo bar" "foo") (subseq rows 0 2)))
    (is (null (lvi::editor-preview ed)))))

(test a-pattern-that-is-not-one-yet-shows-nothing
  (multiple-value-bind (rows attrs) (typing "|foo bar" ":s/\\(fo")
    (is (string= "foo bar" (first rows)))
    (is (null (marked attrs 0 2))))
  (multiple-value-bind (rows attrs) (typing "|foo bar" ":set nu")
    (declare (ignore rows))
    (is (null (marked attrs 0 2)))))

(test global-marks-its-lines
  (multiple-value-bind (rows attrs) (typing (nl "|one" "two" "tone") ":g/on")
    (declare (ignore rows))
    (is (equal '(0 1) (marked attrs 0 2)))
    (is (null (marked attrs 1 2)))
    (is (equal '(1 2) (marked attrs 2 2)))))

(test the-window-goes-to-the-first-line-changed
  (let ((text (apply (function nl) (append (loop for i from 1 to 40 collect (format nil "line ~D" i)) (list "needle here")))))
    (multiple-value-bind (rows attrs ed line) (typing (concatenate 'string "|" text) ":%s/needle/pin")
      (declare (ignore attrs ed))
      (is (find "pin here" rows :test #'string=))
      (is (= 40 line)))
    ;; Entered or abandoned, the cursor is where it was.
    (let ((ed (run-keys (concatenate 'string "|" text) ":%s/needle/pin<Esc>")))
      (is (= 0 (lvi::cursor-line ed)))
      (is (= 0 (lvi::window-top ed))))))

(test incsearch-shows-where-the-search-will-go
  (multiple-value-bind (rows attrs ed line) (typing (nl "|alpha" "beta" "gamma beta") "/bet")
    (declare (ignore rows ed))
    (is (equal '(0 1 2) (marked attrs 1 2)))
    (is (equal '(6 7 8) (marked attrs 2 2)))
    (is (= 1 line)))
  (let ((ed (run-keys (nl "|alpha" "beta" "gamma beta") "/bet<Esc>")))
    (is (= 0 (lvi::cursor-line ed))))
  (let ((ed (run-keys (nl "|alpha" "beta" "gamma beta") "/bet<CR>")))
    (is (= 1 (lvi::cursor-line ed)))))

(test options-turn-the-preview-off
  (is (string= "foo" (first (typing "|foo" ":set noinccommand<CR>:s/foo/xy"))))
  (multiple-value-bind (rows attrs ed line) (typing (nl "|alpha" "beta") ":set noincsearch<CR>/bet")
    (declare (ignore rows attrs ed))
    (is (= 0 line))))

(test a-shorter-preview-line-under-the-cursor
  ;; The cursor is past the end of the line as it is previewed.
  (multiple-value-bind (rows) (typing "long line with words|" ":s/long line with words/x")
    (is (string= "x" (first rows)))))
