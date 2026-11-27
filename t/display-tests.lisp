;;;; t/display-tests.lisp — rendering to the cell grid
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :display :in :lvi)
(in-suite :display)

(defun render-rows (text &key (rows 6) (cols 10) keys setup)
  (let ((ed (if keys
                (run-keys text keys :rows rows :cols cols :setup setup)
                (let ((e (make-test-editor text :rows rows :cols cols)))
                  (when setup (funcall setup e))
                  e))))
    (multiple-value-bind (g r c) (lvi::render ed)
      (values (loop for i below (lvi::grid-rows g)
                    collect (string-right-trim " " (lvi::grid-row-string g i)))
              r c ed))))

(test tildes-past-end
  (let ((rows (render-rows (nl "|ab" "cd"))))
    (is (equal '("ab" "cd" "~" "~" "~") (subseq rows 0 5)))))

(test wrapping-and-at-rows
  (let ((rows (render-rows (nl "|short" "0123456789abcdefghij0123456789" "x") :rows 5)))
    (is (equal "short" (first rows)))
    (is (equal "0123456789" (second rows)))
    (is (equal "abcdefghij" (third rows))))
  ;; A line that does not fit at the bottom shows @ rows.
  (let ((rows (render-rows (nl "|a" "b" "0123456789abcdefghij0123456789") :rows 4)))
    (is (equal '("a" "b" "@") (subseq rows 0 3)))))

(test tabs-and-control-chars
  (multiple-value-bind (rows r c)
      (render-rows (format nil "|~Cx~Cy" #\Tab (code-char 1)) :cols 20)
    (declare (ignore r))
    (is (equal "        x^Ay" (first rows)))
    (is (= 7 c) "normal-mode cursor sits on the last cell of a tab")))

(test wide-characters
  (multiple-value-bind (rows r c)
      (render-rows (format nil "~C|~Cz" (code-char #x4e2d) (code-char #x6587)) :cols 20)
    (declare (ignore r))
    (is (equal (format nil "~C~Cz" (code-char #x4e2d) (code-char #x6587)) (first rows)))
    (is (= 2 c))))

(test line-numbers
  (let ((rows (render-rows (nl "|a" "b") :cols 20
                           :setup (lambda (e) (declare (ignore e)) (setf (lvi:option :number) t)))))
    (is (equal "  1 a" (first rows)))
    (is (equal "  2 b" (second rows)))))

(test status-line-modes-and-ruler
  (let* ((ed (make-test-editor "a|bc" :rows 4 :cols 40))
         (g (lvi::render ed)))
    (is (search "1,2" (lvi::grid-row-string g 3))))
  (let* ((ed (make-test-editor "abc" :rows 4 :cols 40)))
    (setf (lvi::editor-mode ed) :insert)
    (is (search "-- INSERT --" (lvi::grid-row-string (lvi::render ed) 3)))))

(test scrolling-follows-cursor
  (let* ((text (format nil "~{~A~^~%~}" (loop for i from 1 to 50 collect (princ-to-string i))))
         (ed (run-keys text "40G" :rows 6 :cols 10)))
    (lvi::render ed)
    (is (<= (lvi::window-top ed) 39 (+ (lvi::window-top ed) 4)))
    (is (= 39 (lvi::last-visible-line ed)))))

(test visual-selection-highlight
  (let* ((ed (make-test-editor "|abcd" :rows 4 :cols 20)))
    (setf (lvi::visual-start ed) (cons 0 1) (lvi::visual-mode ed) :char)
    (lvi:set-cursor ed 0 2)
    (let ((g (lvi::render ed)))
      (is (equal '(0 1 1 0) (loop for c below 4 collect (aref (lvi::grid-attrs g) c)))))))

(test emit-diff-only-changed
  (let* ((out (make-string-output-stream))
         (term (make-instance 'lvi::terminal :out out))
         (ed (make-test-editor "|abc" :rows 3 :cols 10)))
    (multiple-value-bind (g r c) (lvi::render ed)
      (lvi::emit-diff term nil g r c)
      (get-output-stream-string out)
      (lvi:buffer-replace (lvi:editor-buffer ed) 1 2 "X")
      (multiple-value-bind (g2 r2 c2) (lvi::render ed)
        (lvi::emit-diff term g g2 r2 c2)
        (let ((s (get-output-stream-string out)))
          (is (search (format nil "~C[1;2H" #\Esc) s))
          (is (not (search (format nil "~C[2J" #\Esc) s))))))))
