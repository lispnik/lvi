;;;; search.lisp — pattern search over buffer lines
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun editor-scanner (ed pattern)
  (let ((*last-replacement* (editor-last-replacement ed)))
    (compile-pattern pattern)))

(defun first-match-after (scanner string col)
  "Start of the first match in STRING beginning after COL (COL may be -1)."
  (cl-ppcre:do-scans (s e rs re scanner string nil)
    (when (> s col) (return s))))

(defun last-match-before (scanner string col)
  "Start of the last match in STRING beginning before COL."
  (let ((found nil))
    (cl-ppcre:do-scans (s e rs re scanner string)
      (if (< s col) (setf found s) (return)))
    found))

(defun search-once (ed scanner dir line col wrap)
  "Next match from (LINE, COL) in DIR. Returns (values line col) or NIL."
  (let* ((b (editor-buffer ed))
         (n (line-count b)))
    (flet ((found (l c) (return-from search-once (values l c)))
           (fwd (l text) (let ((c (first-match-after scanner text -1))) (and c (cons l c))))
           (bwd (l text) (let ((c (last-match-before scanner text most-positive-fixnum))) (and c (cons l c)))))
      (if (eq dir :forward)
          (progn
            (let ((c (first-match-after scanner (line-text b line) col)))
              (when c (found line c)))
            (let ((hit (map-lines b #'fwd (1+ line) (1- n))))
              (when hit (found (car hit) (cdr hit))))
            (when wrap
              (let ((hit (map-lines b #'fwd 0 line)))
                (when hit
                  (set-message ed "search hit BOTTOM, continuing at TOP")
                  (found (car hit) (cdr hit))))))
          (progn
            (let ((c (last-match-before scanner (line-text b line) col)))
              (when c (found line c)))
            (let ((hit (map-lines-backward b #'bwd (1- line) 0)))
              (when hit (found (car hit) (cdr hit))))
            (when wrap
              (let ((hit (map-lines-backward b #'bwd (1- n) line)))
                (when hit
                  (set-message ed "search hit TOP, continuing at BOTTOM")
                  (found (car hit) (cdr hit)))))))
      nil)))

(defun search-pattern (ed pattern dir line col &key (count 1) (wrap (option :wrapscan)))
  (when (or (null pattern) (string= pattern ""))
    (vi-error "No previous regular expression"))
  (let ((scanner (editor-scanner ed pattern)) (l line) (c col))
    (dotimes (i (or count 1))
      (multiple-value-bind (nl nc) (search-once ed scanner dir l c wrap)
        (unless nl
          (vi-error (if wrap "Pattern not found: ~A"
                        (if (eq dir :forward) "search hit BOTTOM without match for: ~A"
                            "search hit TOP without match for: ~A"))
                    pattern))
        (setf l nl c nc)))
    (values l c)))

(defun set-last-search (ed pattern dir)
  (setf (editor-last-search ed) pattern
        (editor-last-search-dir ed) dir
        (editor-hl-suppressed ed) nil))

(defun split-search-offset (input delim)
  "Split \"pat/e+1\" at the first unescaped DELIM. Returns (values pattern offset)."
  (let ((i 0) (n (length input)))
    (loop while (< i n) do
      (let ((ch (char input i)))
        (cond ((char= ch #\\) (incf i 2))
              ((char= ch delim) (return-from split-search-offset
                                  (values (subseq input 0 i) (subseq input (1+ i)))))
              (t (incf i)))))
    (values input nil)))

(defun unescape-delimiter (pattern delim)
  (with-output-to-string (out)
    (loop with i = 0 while (< i (length pattern))
          do (let ((ch (char pattern i)))
               (if (and (char= ch #\\) (< (1+ i) (length pattern))
                        (char= (char pattern (1+ i)) delim))
                   (progn (write-char delim out) (incf i 2))
                   (progn (write-char ch out) (incf i)))))))

(defun apply-search-offset (ed line col offset)
  "Apply a /pat/OFFSET suffix: e[+-n], s[+-n], b[+-n], or a line offset [+-]n."
  (let ((b (editor-buffer ed)))
    (cond ((or (null offset) (string= offset "")) (values line col :exclusive))
          ((find (char offset 0) "esb")
           (let* ((n (if (> (length offset) 1)
                         (parse-integer offset :start 1 :junk-allowed t) 0))
                  (n (or n 0))
                  (len (length (cl-ppcre:scan-to-strings
                                (editor-scanner ed (editor-last-search ed))
                                (line-text b line) :start col)))
                  (c (if (char= (char offset 0) #\e) (+ col (max 0 (1- len)) n) (+ col n))))
             (values line (max 0 (min c (line-length b line)))
                     (if (char= (char offset 0) #\e) :inclusive :exclusive))))
          (t (let ((n (if (member offset '("+" "-") :test #'string=)
                          (if (string= offset "+") 1 -1)
                          (or (parse-integer offset :junk-allowed t) 0))))
               (values (max 0 (min (last-line b) (+ line n))) 0 :linewise))))))

(defun search-motion (ed line col count dir prompt)
  "The / and ? commands: read a pattern, search, honor an offset."
  (search-input ed (read-cmdline ed prompt) (char prompt 0) dir line col count))

(defun search-input (ed input delim dir line col count)
  "Search for INPUT, a pattern with an optional offset as typed after DELIM."
  (progn
    (multiple-value-bind (pat offset) (split-search-offset input delim)
      (let ((pat (unescape-delimiter pat delim)))
        (when (string= pat "")
          (setf pat (or (editor-last-search ed) (vi-error "No previous regular expression"))))
        (set-last-search ed pat dir)
        (push-history ed delim input)
        (multiple-value-bind (l c) (search-pattern ed pat dir line col :count count)
          (apply-search-offset ed l c offset))))))

(defun word-under-cursor (ed line col)
  "The keyword at or after COL on LINE, or NIL. Second value is its start column."
  (let* ((s (line-text (editor-buffer ed) line))
         (start (position-if #'word-char-p s :start (min col (length s)))))
    (when start
      (let ((start (if (and (< col (length s)) (word-char-p (char s col)))
                       (let ((i col)) (loop while (and (> i 0) (word-char-p (char s (1- i)))) do (decf i)) i)
                       start)))
        (values (subseq s start (or (position-if-not #'word-char-p s :start start) (length s)))
                start)))))

(defun star-search (ed line col count dir)
  (multiple-value-bind (word start) (word-under-cursor ed line col)
    (unless word (vi-error "No string under cursor"))
    (let ((pat (format nil "\\<~A\\>" word)))
      (set-last-search ed pat dir)
      (search-pattern ed pat dir line start :count count))))
