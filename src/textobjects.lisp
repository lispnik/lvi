;;;; textobjects.lisp — iw aw iW aW i( a( i[ a[ i{ a{ i< a< i" a" i' a' i` a` ip ap
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

;;; Words

(defun word-bounds (s col bigword)
  "Start and end (exclusive) of the run of COL's character class in S."
  (if (zerop (length s))
      (values 0 0)
      (let* ((col (min col (1- (length s))))
             (cls (char-class (char s col) bigword))
             (start col) (end (1+ col)))
        (loop while (and (> start 0) (= (char-class (char s (1- start)) bigword) cls)) do (decf start))
        (loop while (and (< end (length s)) (= (char-class (char s end) bigword) cls)) do (incf end))
        (values start end))))

(defun word-object (ed line col count bigword around)
  (let* ((b (editor-buffer ed))
         (s (line-text b line))
         (ls (line-start b line)))
    (when (zerop (length s)) (motion-failed))
    (multiple-value-bind (start end) (word-bounds s col bigword)
      (let ((on-blank (blankp (char s (min col (1- (length s)))))))
        ;; Additional counts extend over following runs.
        (dotimes (i (1- (or count 1)))
          (when (< end (length s))
            (setf end (nth-value 1 (word-bounds s end bigword)))))
        (when around
          (if on-blank
              ;; Blanks plus the following word.
              (when (< end (length s))
                (setf end (nth-value 1 (word-bounds s end bigword))))
              ;; Word plus trailing blanks, else leading blanks.
              (if (and (< end (length s)) (blankp (char s end)))
                  (setf end (nth-value 1 (word-bounds s end bigword)))
                  (loop while (and (> start 0) (blankp (char s (1- start)))) do (decf start)))))
        (make-char-region b (+ ls start) (+ ls end))))))

(deftextobject inner-word ("iw") (ed line col count)
  "The word under the cursor, or the blanks if the cursor is on blanks."
  (word-object ed line col count nil nil))
(deftextobject a-word ("aw") (ed line col count)
  "The word under the cursor with the blanks after it, or else those before it."
  (word-object ed line col count nil t))
(deftextobject inner-bigword ("iW") (ed line col count)
  "The WORD under the cursor: a run of characters that are not blank."
  (word-object ed line col count t nil))
(deftextobject a-bigword ("aW") (ed line col count)
  "The WORD under the cursor with the blanks after it, or else those before it."
  (word-object ed line col count t t))

;;; Brackets

(defun find-enclosing (b off open close count)
  "Offsets of the COUNTth enclosing OPEN and its matching CLOSE around OFF.
In Lisp code, brackets in strings and comments are not counted."
  (when (find open "([{")
    (multiple-value-bind (o c) (find-enclosing-code b off open close count)
      (when o (return-from find-enclosing (values o c)))))
  (let* ((len (buffer-length b))
         (count (or count 1))
         (on-open (and (< off len) (char= (buffer-char b off) open)))
         (found (if on-open 1 0))
         (o (if on-open off -1))
         (depth 0)
         (i (1- off)))
    ;; Walk back for unmatched OPENs. An OPEN under the cursor is the first;
    ;; a CLOSE under the cursor is skipped so its own OPEN is found.
    (loop while (< found count) do
      (when (< i 0) (motion-failed))
      (let ((ch (buffer-char b i)))
        (cond ((char= ch close) (incf depth))
              ((char= ch open)
               (if (zerop depth)
                   (setf found (1+ found) o i)
                   (decf depth)))))
      (decf i))
    ;; Forward to the matching CLOSE.
    (let ((depth 0))
      (loop for j from o below len
            for ch = (buffer-char b j)
            do (cond ((char= ch open) (incf depth))
                     ((char= ch close)
                      (decf depth)
                      (when (zerop depth) (return-from find-enclosing (values o j))))))
      (motion-failed))))

(defun bracket-object (ed line col count open close around)
  (let* ((b (editor-buffer ed))
         (off (pos-offset b line col)))
    (multiple-value-bind (o c) (find-enclosing b off open close count)
      (if around
          (make-char-region b o (1+ c))
          (let ((ol (offset-line b o)) (cl (offset-line b c)))
            ;; Contents on their own lines become linewise.
            (if (and (> cl (1+ ol))
                     (= (1+ o) (line-end b ol))
                     (only-blanks-before-p b cl (- c (line-start b cl))))
                (make-line-region b (1+ ol) (1- cl))
                (make-char-region b (1+ o) c)))))))

(macrolet ((def-brackets (open close inner-keys around-keys)
             `(progn
                (deftextobject ,(intern (format nil "INNER-~A" (char-name open))) ,inner-keys (ed line col count)
                  ,(format nil "The text between the ~C ~C around the cursor, without them.
A count takes that many pairs out from the cursor. In Lisp code, brackets in
strings and comments are not counted." open close)
                  (bracket-object ed line col count ,open ,close nil))
                (deftextobject ,(intern (format nil "AROUND-~A" (char-name open))) ,around-keys (ed line col count)
                  ,(format nil "The text between the ~C ~C around the cursor, and the pair itself." open close)
                  (bracket-object ed line col count ,open ,close t)))))
  (def-brackets #\( #\) ("i(" "i)" "ib") ("a(" "a)" "ab"))
  (def-brackets #\[ #\] ("i[" "i]") ("a[" "a]"))
  (def-brackets #\{ #\} ("i{" "i}" "iB") ("a{" "a}" "aB"))
  (def-brackets #\< #\> ("i<lt>" "i>") ("a<lt>" "a>")))

;;; Quotes

(defun quote-positions (s q)
  (loop for i from 0 below (length s)
        when (and (char= (char s i) q)
                  (or (zerop i) (char/= (char s (1- i)) #\\)))
          collect i))

(defun quote-object (ed line col q around)
  (let* ((b (editor-buffer ed))
         (s (line-text b line))
         (ls (line-start b line))
         (qs (quote-positions s q))
         (pair (or (loop for (a z) on qs by #'cddr
                         when (and z (<= a col z)) return (cons a z))
                   (loop for (a z) on qs by #'cddr
                         when (and z (> a col)) return (cons a z)))))
    (unless pair (motion-failed))
    (destructuring-bind (a . z) pair
      (if around
          (let ((end (1+ z)) (start a))
            (if (and (< end (length s)) (blankp (char s end)))
                (loop while (and (< end (length s)) (blankp (char s end))) do (incf end))
                (loop while (and (> start 0) (blankp (char s (1- start)))) do (decf start)))
            (make-char-region b (+ ls start) (+ ls end)))
          (make-char-region b (+ ls a 1) (+ ls z))))))

(deftextobject inner-double-quote ("i\"") (ed line col count)
  "The text between the double quotes around the cursor, or of the next pair on the line."
  (quote-object ed line col #\" nil))
(deftextobject a-double-quote ("a\"") (ed line col count)
  "The text in double quotes, with the quotes and the blanks after them."
  (quote-object ed line col #\" t))
(deftextobject inner-single-quote ("i'") (ed line col count)
  "The text between the single quotes around the cursor, or of the next pair on the line."
  (quote-object ed line col #\' nil))
(deftextobject a-single-quote ("a'") (ed line col count)
  "The text in single quotes, with the quotes and the blanks after them."
  (quote-object ed line col #\' t))
(deftextobject inner-backquote ("i`") (ed line col count)
  "The text between the backquotes around the cursor, or of the next pair on the line."
  (quote-object ed line col #\` nil))
(deftextobject a-backquote ("a`") (ed line col count)
  "The text in backquotes, with the backquotes and the blanks after them."
  (quote-object ed line col #\` t))

;;; Paragraphs

(defun paragraph-object (ed line count around)
  (let* ((b (editor-buffer ed))
         (last (last-line b))
         (blank (empty-line-p b line))
         (start line) (end line))
    (loop while (and (> start 0) (eq (empty-line-p b (1- start)) blank)) do (decf start))
    (loop while (and (< end last) (eq (empty-line-p b (1+ end)) blank)) do (incf end))
    (dotimes (i (1- (or count 1)))
      (when (< end last)
        (let ((kind (empty-line-p b (1+ end))))
          (incf end)
          (loop while (and (< end last) (eq (empty-line-p b (1+ end)) kind)) do (incf end)))))
    (when around
      (if (and (< end last) (not (eq (empty-line-p b (1+ end)) blank)))
          (let ((kind (empty-line-p b (1+ end))))
            (incf end)
            (loop while (and (< end last) (eq (empty-line-p b (1+ end)) kind)) do (incf end)))
          (when (and (> start 0) (not blank))
            (loop while (and (> start 0) (empty-line-p b (1- start))) do (decf start)))))
    (make-line-region b start end)))

(deftextobject inner-paragraph ("ip") (ed line col count)
  "The paragraph the cursor is in: the lines up to a blank line, or a run of blank lines."
  (paragraph-object ed line count nil))
(deftextobject a-paragraph ("ap") (ed line col count)
  "The paragraph the cursor is in, with the blank lines after it or else those before it."
  (paragraph-object ed line count t))
