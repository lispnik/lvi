;;;; util.lisp — character classes, display widths, indentation helpers
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(declaim (inline blankp))
;;; Documentation
;;;
;;; Whatever adds something the user can do says what it does: a key, an ex
;;; command, an option, a hook. The definition forms take a documentation
;;; string where DEFUN takes one and refuse a definition without it, so :help
;;; and g? never have nothing to say. The first line is the summary shown in
;;; lists and on the message line; the lines after it say more.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun require-doc (what doc)
    "DOC if it is a documentation string that says something; else an error that names WHAT."
    (unless (and (stringp doc) (find-if #'alphanumericp doc))
      (error "~A has no documentation: say what it does in a string, where DEFUN takes one" what))
    doc)

  (defun take-docstring (what body)
    "(values docstring forms) for BODY, the body of a definition of WHAT, which must begin with a string."
    (values (require-doc what (first body)) (rest body))))

(defun doc-summary (doc)
  "The first line of documentation string DOC."
  (let ((nl (position #\Newline doc)))
    (string-trim " " (if nl (subseq doc 0 nl) doc))))

(defun doc-details (doc)
  "The lines of DOC after the first, each trimmed, without blank lines at either end."
  (let ((nl (position #\Newline doc)))
    (and nl
         (let ((lines (mapcar (lambda (l) (string-trim " " l))
                              (uiop:split-string (subseq doc (1+ nl)) :separator '(#\Newline)))))
           (loop while (and lines (string= (first lines) "")) do (pop lines))
           (loop while (and lines (string= (car (last lines)) "")) do (setf lines (butlast lines)))
           lines))))

(defun blankp (ch)
  (and ch (or (char= ch #\Space) (char= ch #\Tab))))

(defun word-char-p (ch)
  (and ch (or (alphanumericp ch) (char= ch #\_))))

(defun char-class (ch bigword)
  "0 = blank/newline/eof, 1 = punctuation (or any non-blank for WORDs), 2 = word char."
  (cond ((null ch) 0)
        ((or (blankp ch) (char= ch #\Newline)) 0)
        (bigword 1)
        ((word-char-p ch) 2)
        (t 1)))

(defun leading-blank-count (string)
  (or (position-if-not #'blankp string) (length string)))

(defun leading-whitespace (string)
  (subseq string 0 (leading-blank-count string)))

(defun first-nonblank-col (string)
  "Column of the first non-blank, or the last character on an all-blank line (vi ^)."
  (or (position-if-not #'blankp string) (max 0 (1- (length string)))))

(defun string-blank-p (string)
  (every #'blankp string))

;;; Display widths

(defun char-width (ch vcol)
  "Screen cells CH occupies when it starts at virtual column VCOL."
  (let ((code (char-code ch)))
    (cond ((char= ch #\Tab)
           (if (option :list)
               2
               (let ((ts (option :tabstop))) (- ts (mod vcol ts)))))
          ((or (< code 32) (= code 127)) 2)
          ((<= #x80 code #x9f) 4)
          ((<= #xDC80 code #xDCFF) 4)   ; a raw byte, shown as <xx>
          ((<= #xD800 code #xDFFF) 1)
          ((< code #x300) 1)
          ((/= 0 (sb-unicode:combining-class ch)) 0)
          ((member (sb-unicode:east-asian-width ch) '(:w :f)) 2)
          (t 1))))

(defun vcol-of (string col)
  "Virtual (screen) column where character COL of STRING starts."
  (let ((v 0))
    (dotimes (i (min col (length string)) v)
      (incf v (char-width (char string i) v)))))

(defun string-display-width (string)
  (vcol-of string (length string)))

(defun col-at-vcol (string target)
  "Index of the character whose screen span contains virtual column TARGET."
  (let ((v 0))
    (dotimes (i (length string) (length string))
      (let ((w (char-width (char string i) v)))
        (when (< target (+ v w)) (return i))
        (incf v w)))))

;;; Indentation

(defun indent-width (string)
  "Screen width of STRING's leading whitespace."
  (vcol-of string (leading-blank-count string)))

(defun make-indent (cols)
  "Whitespace producing COLS columns, using tabs unless expandtab is set."
  (let ((cols (max 0 cols)))
    (if (option :expandtab)
        (make-string cols :initial-element #\Space)
        (let ((ts (option :tabstop)))
          (concatenate 'string
                       (make-string (floor cols ts) :initial-element #\Tab)
                       (make-string (mod cols ts) :initial-element #\Space))))))

(defun reindent (string cols)
  "STRING with its leading whitespace replaced by an indent of COLS columns."
  (concatenate 'string (make-indent cols) (subseq string (leading-blank-count string))))

;;; Strings

(defun split-lines (string)
  "Split STRING at newlines. \"a\\nb\" -> (\"a\" \"b\"); \"\" -> (\"\")."
  (loop with start = 0
        for pos = (position #\Newline string :start start)
        collect (subseq string start pos)
        while pos
        do (setf start (1+ pos))))

(defun join-lines (lines &optional (separator (string #\Newline)))
  (with-output-to-string (out)
    (loop for (line . rest) on lines
          do (write-string line out)
             (when rest (write-string separator out)))))

(defun repeat-string (string n)
  (with-output-to-string (out)
    (dotimes (i n) (write-string string out))))

(defun trim-blanks (string)
  (string-trim '(#\Space #\Tab) string))

(defun skip-blanks (string i)
  (or (position-if-not #'blankp string :start (min i (length string))) (length string)))

(defun string-prefix-p (prefix string)
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun base64-encode (octets)
  (let ((table "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (loop for i from 0 below (length octets) by 3
            for n = (- (length octets) i)
            for b0 = (aref octets i)
            for b1 = (if (> n 1) (aref octets (+ i 1)) 0)
            for b2 = (if (> n 2) (aref octets (+ i 2)) 0)
            for v = (logior (ash b0 16) (ash b1 8) b2)
            do (write-char (char table (ldb (byte 6 18) v)) out)
               (write-char (char table (ldb (byte 6 12) v)) out)
               (write-char (if (> n 1) (char table (ldb (byte 6 6) v)) #\=) out)
               (write-char (if (> n 2) (char table (ldb (byte 6 0) v)) #\=) out)))))
