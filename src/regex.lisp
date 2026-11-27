;;;; regex.lisp — vi patterns translated to cl-ppcre
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Supports vi/vim "magic" syntax: . * [] ^ $ ~ \( \) \| \{n,m} \+ \? \=
;;;; \< \> \s \S \d \D \w \W \t \n \c \C and back references \1-\9.
;;;; With nomagic, only ^ and $ are special; \. \* \[ \~ become special.
;;;; Matching is per line, as in vi, so patterns never span lines.

(in-package #:lvi)

(defvar *last-replacement* nil
  "Replacement text of the last substitute, matched by ~ in a pattern.")

(defun quote-ppcre-char (ch)
  (if (find ch "\\^$.|?*+()[]{}")
      (format nil "\\~C" ch)
      (string ch)))

(defun quote-ppcre-string (string)
  (apply #'concatenate 'string (map 'list #'quote-ppcre-char string)))

(defparameter *posix-classes*
  '(("alpha" . "a-zA-Z") ("digit" . "0-9") ("alnum" . "a-zA-Z0-9")
    ("upper" . "A-Z") ("lower" . "a-z") ("space" . "\\s") ("blank" . " \\t")
    ("punct" . "!-/:-@\\[-`{-~") ("xdigit" . "0-9A-Fa-f") ("cntrl" . "\\x00-\\x1f")
    ("print" . " -~") ("graph" . "!-~")))

(defun translate-bracket (pattern i)
  "Translate a bracket expression starting at I (the [). Returns (values string new-i),
or NIL if there is no closing ]."
  (let ((n (length pattern)) (j (1+ i)) (out (make-string-output-stream)))
    (write-char #\[ out)
    (when (and (< j n) (char= (char pattern j) #\^))
      (write-char #\^ out) (incf j))
    (when (and (< j n) (char= (char pattern j) #\]))
      (write-string "\\]" out) (incf j))
    (loop
      (when (>= j n) (return-from translate-bracket nil))
      (let ((ch (char pattern j)))
        (cond ((char= ch #\]) (write-char #\] out) (return))
              ((and (char= ch #\[) (< (1+ j) n) (char= (char pattern (1+ j)) #\:))
               (let* ((close (search ":]" pattern :start2 (+ j 2)))
                      (name (and close (subseq pattern (+ j 2) close)))
                      (cls (and name (cdr (assoc name *posix-classes* :test #'string=)))))
                 (if cls
                     (progn (write-string cls out) (setf j (+ close 1)))
                     (write-string "\\[" out))))
              ((char= ch #\\)
               (let ((next (and (< (1+ j) n) (char pattern (1+ j)))))
                 (case next
                   ((#\] #\\ #\^ #\-) (format out "\\~C" next) (incf j))
                   (#\e (write-string "\\e" out) (incf j))
                   (#\t (write-string "\\t" out) (incf j))
                   (#\n (write-string "\\n" out) (incf j))
                   (t (write-string "\\\\" out)))))
              ((char= ch #\[) (write-string "\\[" out))
              (t (write-char ch out))))
      (incf j))
    (values (get-output-stream-string out) (1+ j))))

(defun vi-regex-to-ppcre (pattern &key (magic (option :magic)))
  "Translate vi PATTERN. Returns (values regex case-flag), case-flag being :ignore
for \\c, :match for \\C, or NIL."
  (let ((out (make-string-output-stream))
        (n (length pattern)) (i 0) (case-flag nil) (atom-start t))
    (flet ((emit (s) (write-string s out) (setf atom-start nil))
           (lit (ch) (write-string (quote-ppcre-char ch) out) (setf atom-start nil)))
      (loop while (< i n) do
        (let ((ch (char pattern i)))
          (cond
            ((char= ch #\\)
             (incf i)
             (if (>= i n)
                 (emit "\\\\")
                 (let ((c (char pattern i)))
                   (incf i)
                   (case c
                     (#\( (write-string "(" out) (setf atom-start t))
                     (#\) (emit ")"))
                     (#\| (write-string "|" out) (setf atom-start t))
                     (#\{ (let* ((close (position #\} pattern :start i))
                                 (body (and close (string-right-trim "\\" (subseq pattern i close)))))
                            (unless close (vi-error "Missing } in pattern"))
                            (setf i (1+ close))
                            (cond ((string= body "") (emit "*"))
                                  ((string= body "-") (emit "*?"))
                                  ((char= (char body 0) #\-) (emit (format nil "{~A}?" (subseq body 1))))
                                  (t (emit (format nil "{~A}" body))))))
                     (#\< (emit "(?<![\\w])(?=[\\w])"))
                     (#\> (emit "(?<=[\\w])(?![\\w])"))
                     (#\+ (emit "+"))
                     ((#\= #\?) (emit "?"))
                     ((#\s #\S #\d #\D #\w #\W) (emit (format nil "\\~C" c)))
                     (#\t (emit "\\t"))
                     (#\n (emit "\\n"))
                     (#\e (emit "\\e"))
                     (#\r (emit "\\r"))
                     (#\c (setf case-flag :ignore))
                     (#\C (setf case-flag :match))
                     (#\. (if magic (lit #\.) (emit ".")))
                     (#\* (if magic (lit #\*) (emit "*")))
                     (#\~ (if magic (lit #\~) (emit (quote-ppcre-string (or *last-replacement* "")))))
                     (#\[ (if magic
                              (lit #\[)
                              (multiple-value-bind (s j) (translate-bracket pattern (1- i))
                                (if s (progn (emit s) (setf i j)) (lit #\[)))))
                     ((#\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) (emit (format nil "\\~C" c)))
                     (t (lit c))))))
            ((and magic (char= ch #\.)) (emit ".") (incf i))
            ((and magic (char= ch #\*))
             (if atom-start (lit #\*) (emit "*"))
             (incf i))
            ((and magic (char= ch #\[))
             (multiple-value-bind (s j) (translate-bracket pattern i)
               (if s (progn (emit s) (setf i j)) (progn (lit #\[) (incf i)))))
            ((and magic (char= ch #\~))
             (emit (quote-ppcre-string (or *last-replacement* "")))
             (incf i))
            ((and (char= ch #\^) atom-start)
             (write-string "^" out) (incf i))
            ((and (char= ch #\$)
                  (or (= i (1- n))
                      (and (< (+ i 2) n)
                           (char= (char pattern (1+ i)) #\\)
                           (find (char pattern (+ i 2)) ")|"))))
             (emit "$") (incf i))
            (t (lit ch) (incf i))))))
    (values (get-output-stream-string out) case-flag)))

(defun pattern-has-upper-p (pattern)
  (loop with i = 0
        while (< i (length pattern))
        do (let ((ch (char pattern i)))
             (cond ((char= ch #\\) (incf i 2))
                   ((upper-case-p ch) (return t))
                   (t (incf i))))))

(defvar *scanner-cache* (make-hash-table :test 'equal))

(defun compile-pattern (pattern)
  "A cl-ppcre scanner for vi PATTERN honoring magic, ignorecase and smartcase."
  (let ((key (list pattern (option :magic) (option :ignorecase) (option :smartcase) *last-replacement*)))
    (or (gethash key *scanner-cache*)
        (multiple-value-bind (regex flag) (vi-regex-to-ppcre pattern)
          (let ((ci (case flag
                      (:ignore t)
                      (:match nil)
                      (t (and (option :ignorecase)
                              (not (and (option :smartcase) (pattern-has-upper-p pattern))))))))
            (when (> (hash-table-count *scanner-cache*) 200) (clrhash *scanner-cache*))
            (setf (gethash key *scanner-cache*)
                  (handler-case (cl-ppcre:create-scanner regex :case-insensitive-mode ci)
                    (cl-ppcre:ppcre-syntax-error (e)
                      (vi-error "Invalid pattern: ~A" e)))))))))

(defun line-matches (scanner string &key first-only)
  "List of (start end reg-starts reg-ends) for matches in STRING."
  (let ((result '()))
    (cl-ppcre:do-scans (s e rs re scanner string)
      (push (list s e rs re) result)
      (when first-only (return)))
    (nreverse result)))
