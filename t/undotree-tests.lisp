;;;; t/undotree-tests.lisp — the undo tree: g- g+ :earlier :later :undolist :undodiff
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :undotree :in :lvi)
(in-suite :undotree)

(defun text-of (ed) (lvi:buffer-string (lvi:editor-buffer ed)))

(test g-minus-reaches-an-abandoned-branch
  ;; one -> one two -> (undo) -> one three: "one two" is off the undo path.
  (let ((ed (run-keys "|one" "A two<Esc>uA three<Esc>")))
    (is (string= "one three" (text-of ed)))
    (run-keys nil "u" :ed ed)
    (is (string= "one" (text-of ed)))
    (run-keys nil "<C-r>" :ed ed)
    (is (string= "one three" (text-of ed)))
    (run-keys nil "g-" :ed ed)
    (is (string= "one two" (text-of ed)))
    (run-keys nil "g-" :ed ed)
    (is (string= "one" (text-of ed)))
    (run-keys nil "g-" :ed ed)
    (is (string= "Already at oldest change" (message ed)))
    (run-keys nil "2g+" :ed ed)
    (is (string= "one three" (text-of ed)))
    (run-keys nil "g+" :ed ed)
    (is (string= "Already at newest change" (message ed)))))

(test u-and-redo-follow-the-branch-gone-to
  (let ((ed (run-keys "|one" "A two<Esc>A 2b<Esc>uuA three<Esc>g-")))
    (is (string= "one two 2b" (text-of ed)))
    (run-keys nil "u" :ed ed)
    (is (string= "one two" (text-of ed)))
    (run-keys nil "u" :ed ed)
    (is (string= "one" (text-of ed)))
    (run-keys nil "<C-r><C-r>" :ed ed)
    (is (string= "one two 2b" (text-of ed)))
    ;; A change here is a third branch; the others stay.
    (run-keys nil "A x<Esc>" :ed ed)
    (is (= 5 (length (lvi::buffer-undo-nodes (lvi:editor-buffer ed)))))
    (run-keys nil "g-" :ed ed)
    (is (string= "one three" (text-of ed)))))

(test earlier-and-later-by-count
  (let ((ed (run-keys "|a" "ab<Esc>ac<Esc>ad<Esc>:earlier 2<CR>")))
    (is (string= "ab" (text-of ed)))
    (run-keys nil ":later<CR>" :ed ed)
    (is (string= "abc" (text-of ed)))
    (run-keys nil ":later 9<CR>" :ed ed)
    (is (string= "abcd" (text-of ed)))
    (run-keys nil ":earlier 99<CR>" :ed ed)
    (is (string= "a" (text-of ed)))
    (run-keys nil ":earlier<CR>" :ed ed)
    (is (string= "Already at oldest change" (message ed)))
    (run-keys nil ":earlier x<CR>" :ed ed)
    (is (search "Usage" (message ed)))))

(defun age-nodes (ed &rest ages)
  "Make the nodes, oldest first, AGES seconds old."
  (let ((now (get-universal-time)))
    (loop for n in (lvi::unodes-by-seq (lvi:editor-buffer ed))
          for age in ages
          do (setf (lvi::unode-time n) (- now age)))))

(test earlier-and-later-by-time
  (let ((ed (run-keys "|a" "ab<Esc>ac<Esc>ad<Esc>")))
    (age-nodes ed 7200 3600 600 5)
    (run-keys nil ":earlier 1m<CR>" :ed ed)
    (is (string= "abc" (text-of ed)))
    (run-keys nil ":later 10m<CR>" :ed ed)
    (is (string= "abcd" (text-of ed)))
    (run-keys nil ":earlier 59m<CR>" :ed ed)
    (is (string= "ab" (text-of ed)))
    (run-keys nil ":earlier 1d<CR>" :ed ed)
    (is (string= "a" (text-of ed)))
    (run-keys nil ":later 2h<CR>" :ed ed)
    (is (string= "abcd" (text-of ed)))))

(test earlier-by-file-writes
  (with-temp-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir)))
          (ed (make-test-editor "|")))
      (write-octets path (octets (format nil "a~%")))
      (run-keys nil (format nil ":e ~A<CR>ab<Esc>:w<CR>ac<Esc>ad<Esc>:w<CR>ae<Esc>" path) :ed ed)
      (run-keys nil ":earlier 1f<CR>" :ed ed)
      (is (string= "abcd" (text-of ed)))
      (is (not (lvi::buffer-modified-p (lvi:editor-buffer ed))))
      (run-keys nil ":earlier 1f<CR>" :ed ed)
      (is (string= "ab" (text-of ed)))
      (run-keys nil ":later 1f<CR>" :ed ed)
      (is (string= "abcd" (text-of ed)))
      (run-keys nil ":earlier 5f<CR>" :ed ed)
      (is (string= "a" (text-of ed))))))

(test undolist-shows-every-text
  (let ((ed (run-keys "|one" "A two<Esc>uA three<Esc>:undolist<CR>")))
    (let ((lines (lvi::editor-long-message ed)))
      (is (= 4 (length lines)))
      (is (char= #\> (char (fourth lines) 0)))
      (is (char= #\Space (char (third lines) 0))))))

(test tree-is-trimmed-to-undolevels
  (let ((ed (run-keys "|a" ":set undolevels=3<CR>ab<Esc>ac<Esc>ad<Esc>ae<Esc>af<Esc>")))
    (is (= 4 (length (lvi::buffer-undo-nodes (lvi:editor-buffer ed)))))
    (run-keys nil ":earlier 99<CR>" :ed ed)
    (is (string= "abc" (text-of ed)))
    (run-keys nil "u" :ed ed)
    (is (string= "Already at oldest change" (message ed)))))

(test hex-view-refuses-the-tree
  (let ((ed (run-keys "|abc" "x:hex<CR>:earlier<CR>")))
    (is (search "Not in the hex view" (message ed)))))

(test unified-diff-of-two-texts
  (is (null (lvi::unified-diff (format nil "a~%b") (format nil "a~%b"))))
  (is (equal '("@@ -1,3 +1,3 @@" " a" "-b" "+B" " c")
             (lvi::unified-diff (format nil "a~%b~%c") (format nil "a~%B~%c"))))
  (is (equal '("@@ -1,2 +1,3 @@" " a" "+new" " b")
             (lvi::unified-diff (format nil "a~%b") (format nil "a~%new~%b"))))
  ;; Changes far apart are separate hunks with three lines around each.
  (let* ((old (format nil "~{~A~^~%~}" (loop for i from 1 to 30 collect i)))
         (new (cl-ppcre:regex-replace "(?m)^28$" (cl-ppcre:regex-replace "(?m)^2$" old "two") "x"))
         (d (lvi::unified-diff old new)))
    (is (equal '("@@ -1,5 +1,5 @@" "@@ -25,6 +25,6 @@")
               (remove-if-not (lambda (l) (char= (char l 0) #\@)) d)))
    (is (= 2 (count "-" d :test (lambda (p l) (string= p l :end2 1)))))))

(test undodiff-opens-a-window
  (with-temp-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir)))
          (ed (make-test-editor "|")))
      (write-octets path (octets (format nil "one~%two~%three~%")))
      (run-keys nil (format nil ":e ~A<CR>:undodiff<CR>" path) :ed ed)
      (is (search "No changes" (message ed)))
      (run-keys nil "jcwTWO<Esc>:undodiff<CR>" :ed ed)
      (is (eq :view (lvi::buffer-kind (lvi:editor-buffer ed))))
      (is (= 2 (lvi::window-count ed)))
      (is (search (format nil "-two~%+TWO") (text-of ed)))
      (is (search "[Changes]" (lvi::buffer-display-name (lvi:editor-buffer ed))))
      ;; Again from the file: the same window is used.
      (run-keys nil ":q<CR>Gcwx<Esc>:undodiff 1<CR>" :ed ed)
      (is (= 2 (lvi::window-count ed)))
      (is (search (format nil "-three~%+x") (text-of ed)))
      (is (not (search "-two" (text-of ed)))))))

(test undo-times-survive-in-the-undo-file
  (with-temp-dir (dir)
    (let ((lvi::*undo-directory* (namestring (merge-pathnames "undo/" dir)))
          (path (namestring (merge-pathnames "f.txt" dir)))
          (ed (make-test-editor "|")))
      (write-octets path (octets (format nil "a~%")))
      (run-keys nil (format nil ":e ~A<CR>ab<Esc>ac<Esc>" path) :ed ed)
      (age-nodes ed 7200 3600 60)
      (run-keys nil ":w<CR>" :ed ed)
      (let ((ed2 (make-test-editor "|")))
        (run-keys nil (format nil ":e ~A<CR>" path) :ed ed2)
        (is (= 3 (length (lvi::buffer-undo-nodes (lvi:editor-buffer ed2)))))
        (run-keys nil ":earlier 30m<CR>" :ed ed2)
        (is (string= "ab" (text-of ed2)))
        (run-keys nil ":earlier 1h<CR>" :ed ed2)
        (is (string= "a" (text-of ed2)))))))
