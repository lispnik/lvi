;;;; motions.lisp — cursor motions
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Positions are (line, col). Column LEN of a line stands for its newline (or
;;;; the end of the buffer on the last line), so word motions can treat line
;;;; breaks as whitespace.

(in-package #:lvi)

;;; Character stream over the buffer

(defun char-at (b line col)
  (let ((s (line-text b line)))
    (cond ((< col (length s)) (char s col))
          ((< line (last-line b)) #\Newline)
          (t nil))))

(defun next-pos (b line col)
  (cond ((< col (line-length b line)) (values line (1+ col)))
        ((< line (last-line b)) (values (1+ line) 0))
        (t nil)))

(defun prev-pos (b line col)
  (cond ((> col 0) (values line (1- col)))
        ((> line 0) (values (1- line) (line-length b (1- line))))
        (t nil)))

(defun empty-line-p (b line) (zerop (line-length b line)))

(defun eof-pos (b) (values (last-line b) (line-length b (last-line b))))

;;; Words

(defun forward-word-pos (b line col bigword)
  (let ((l line) (c col))
    (labels ((ch () (char-at b l c))
             (adv () (multiple-value-bind (nl nc) (next-pos b l c)
                       (when nl (setf l nl c nc) t))))
      (when (null (ch)) (return-from forward-word-pos nil))
      (if (empty-line-p b l)
          (unless (adv) (return-from forward-word-pos (values l c)))
          (let ((cls (char-class (ch) bigword)))
            (when (/= cls 0)
              (loop while (= (char-class (ch) bigword) cls)
                    do (unless (adv) (return-from forward-word-pos (values l c)))))))
      (loop
        (let ((x (ch)))
          (cond ((null x) (return (values l c)))
                ((and (= c 0) (empty-line-p b l)) (return (values l c)))
                ((or (blankp x) (char= x #\Newline))
                 (unless (adv) (return (values l c))))
                (t (return (values l c)))))))))

(defun backward-word-pos (b line col bigword)
  (let ((l line) (c col))
    (labels ((ch () (char-at b l c))
             (back () (multiple-value-bind (nl nc) (prev-pos b l c)
                        (when nl (setf l nl c nc) t))))
      (unless (back) (return-from backward-word-pos nil))
      (loop
        (let ((x (ch)))
          (cond ((and (= c 0) (empty-line-p b l)) (return-from backward-word-pos (values l c)))
                ((or (null x) (blankp x) (char= x #\Newline))
                 (unless (back) (return-from backward-word-pos (values l c))))
                (t (return)))))
      (let ((cls (char-class (ch) bigword)))
        (loop
          (multiple-value-bind (pl pc) (prev-pos b l c)
            (if (and pl (= (char-class (char-at b pl pc) bigword) cls))
                (setf l pl c pc)
                (return))))
        (values l c)))))

(defun end-word-pos (b line col bigword)
  (let ((l line) (c col))
    (labels ((ch () (char-at b l c))
             (adv () (multiple-value-bind (nl nc) (next-pos b l c)
                       (when nl (setf l nl c nc) t))))
      (unless (adv) (return-from end-word-pos nil))
      (loop
        (let ((x (ch)))
          (if (or (null x) (blankp x) (char= x #\Newline))
              (unless (adv) (return-from end-word-pos nil))
              (return))))
      (let ((cls (char-class (ch) bigword)))
        (loop
          (multiple-value-bind (nl nc) (next-pos b l c)
            (if (and nl (= (char-class (char-at b nl nc) bigword) cls))
                (setf l nl c nc)
                (return))))
        (values l c)))))

(defun backward-end-word-pos (b line col bigword)
  (let ((l line) (c col))
    (labels ((ch () (char-at b l c))
             (back () (multiple-value-bind (nl nc) (prev-pos b l c)
                        (when nl (setf l nl c nc) t))))
      (let ((cls (char-class (ch) bigword)))
        (if (/= cls 0)
            (loop while (= (char-class (ch) bigword) cls)
                  do (unless (back) (return-from backward-end-word-pos nil)))
            (unless (back) (return-from backward-end-word-pos nil))))
      (loop
        (let ((x (ch)))
          (cond ((and (= c 0) (empty-line-p b l)) (return (values l c)))
                ((or (null x) (blankp x) (char= x #\Newline))
                 (unless (back) (return nil)))
                (t (return (values l c)))))))))

(defun repeat-word-motion (ed line col count fn bigword &key forward)
  (let ((b (editor-buffer ed)) (l line) (c col))
    (dotimes (i (or count 1))
      (multiple-value-bind (nl nc) (funcall fn b l c bigword)
        (unless nl
          (if (and forward (> i 0)) (return) (motion-failed)))
        (setf l nl c nc)))
    (when (and forward (not *operator-pending*))
      ;; Plain w at the last word of the buffer: stop on the last character.
      (multiple-value-bind (el ec) (eof-pos b)
        (when (and (= l el) (= c ec))
          (setf c (max 0 (1- ec)))
          (when (and (= l line) (= c col)) (motion-failed)))))
    (values l c)))

(defmotion forward-word ("w") () (ed line col count)
  "Forward to the start of the next word.
A word is a run of letters, digits and underscores, or a run of other
characters that are not blank. After d it stops at the end of the line; cw
changes to the end of the word."
  (repeat-word-motion ed line col count #'forward-word-pos nil :forward t))

(defmotion forward-bigword ("W") () (ed line col count)
  "Forward to the start of the next WORD: a run of characters that are not blank."
  (repeat-word-motion ed line col count #'forward-word-pos t :forward t))

(defmotion backward-word ("b") () (ed line col count)
  "Back to the start of the word, or of the word before."
  (repeat-word-motion ed line col count #'backward-word-pos nil))

(defmotion backward-bigword ("B") () (ed line col count)
  "Back to the start of the WORD, or of the WORD before."
  (repeat-word-motion ed line col count #'backward-word-pos t))

(defmotion end-word ("e") (:kind :inclusive) (ed line col count)
  "Forward to the last character of the word, or of the next word."
  (repeat-word-motion ed line col count #'end-word-pos nil))

(defmotion end-bigword ("E") (:kind :inclusive) (ed line col count)
  "Forward to the last character of the WORD, or of the next WORD."
  (repeat-word-motion ed line col count #'end-word-pos t))

(defmotion backward-end-word ("ge") (:kind :inclusive) (ed line col count)
  "Back to the last character of the word before."
  (repeat-word-motion ed line col count #'backward-end-word-pos nil))

(defmotion backward-end-bigword ("gE") (:kind :inclusive) (ed line col count)
  "Back to the last character of the WORD before."
  (repeat-word-motion ed line col count #'backward-end-word-pos t))

;;; Characters and lines

(defmotion left ("h" "<C-h>" "<BS>" "<Left>") () (ed line col count)
  "Left one character, no further than the start of the line."
  (when (zerop col) (motion-failed))
  (values line (max 0 (- col (or count 1)))))

(defmotion right ("l" " " "<Right>") () (ed line col count)
  "Right one character, no further than the end of the line."
  (let* ((len (line-length (editor-buffer ed) line))
         (limit (if *operator-pending* len (max 0 (1- len)))))
    (when (>= col limit) (motion-failed))
    (values line (min limit (+ col (or count 1))))))

(defun col-for-want (ed line)
  (col-at-vcol (line-text (editor-buffer ed) line) (want-col ed)))

(defmotion down ("j" "<C-n>" "<C-j>" "<Down>") (:kind :linewise :keep-col t) (ed line col count)
  "Down one line, to the same screen column where the line reaches it."
  (let ((target (+ line (or count 1))) (last (last-line (editor-buffer ed))))
    (when (>= line last) (motion-failed))
    (let ((l (min target last))) (values l (col-for-want ed l)))))

(defmotion up ("k" "<C-p>" "<Up>") (:kind :linewise :keep-col t) (ed line col count)
  "Up one line, to the same screen column where the line reaches it."
  (when (zerop line) (motion-failed))
  (let ((l (max 0 (- line (or count 1))))) (values l (col-for-want ed l))))

(defun line-first-nonblank (ed line)
  (values line (first-nonblank-col (line-text (editor-buffer ed) line))))

(defmotion next-line-start ("+" "<CR>" "<C-m>") (:kind :linewise) (ed line col count)
  "Down to the first character of the next line that is not blank.
In the REPL buffer Enter sends the input; in a list, the history window, the
inspector and a filter window it acts on the line under the cursor."
  (let ((target (+ line (or count 1))))
    (when (> target (last-line (editor-buffer ed))) (motion-failed))
    (line-first-nonblank ed target)))

(defmotion prev-line-start ("-") (:kind :linewise) (ed line col count)
  "Up to the first character of the line above that is not blank."
  (let ((target (- line (or count 1))))
    (when (minusp target) (motion-failed))
    (line-first-nonblank ed target)))

(defmotion line-first-nonblank-count ("_") (:kind :linewise) (ed line col count)
  "To the first character of the line that is not blank; a count goes count-1 lines down.
Linewise, so d_ deletes the line as dd does."
  (let ((target (+ line (1- (or count 1)))))
    (when (> target (last-line (editor-buffer ed))) (motion-failed))
    (line-first-nonblank ed target)))

(defmotion line-start ("0" "<Home>") () (ed line col count)
  "To the first column of the line."
  (values line 0))

(defmotion first-nonblank ("^") () (ed line col count)
  "To the first character of the line that is not blank."
  (line-first-nonblank ed line))

(defmotion line-end ("$" "<End>") (:kind :inclusive :eol t) (ed line col count)
  "To the end of the line; a count goes to the end of the line count-1 below.
Moving up and down afterwards keeps the cursor at the ends of lines."
  (let ((l (+ line (1- (or count 1)))))
    (when (> l (last-line (editor-buffer ed))) (motion-failed))
    (values l (max 0 (1- (line-length (editor-buffer ed) l))))))

(defmotion to-column ("|") () (ed line col count)
  "To screen column count of the line (column 1 without a count)."
  (values line (min (col-at-vcol (line-text (editor-buffer ed) line) (1- (or count 1)))
                    (max 0 (1- (line-length (editor-buffer ed) line))))))

;;; f F t T ; ,

(defun find-in-line (ed line col char count kind &key repeat)
  (let* ((s (line-text (editor-buffer ed) line))
         (n (or count 1))
         (forward (member kind '(:f :t)))
         (till (member kind '(:t :tt)))
         (pos col))
    (dotimes (i n)
      (let ((start (if (and till repeat (= i 0))
                       (if forward (+ pos 2) (- pos 2))
                       (if forward (1+ pos) (1- pos)))))
        (setf pos (if forward
                      (and (< start (length s)) (position char s :start (max 0 start)))
                      (and (>= start 0) (position char s :end (1+ start) :from-end t))))
        (unless pos (motion-failed))))
    (values line (cond ((not till) pos) (forward (1- pos)) (t (1+ pos))))))

(defmotion find-char ("f") (:kind :inclusive :char-arg t) (ed line col count char)
  "To the next occurrence on the line of the character typed next."
  (setf (editor-last-find ed) (cons :f char))
  (find-in-line ed line col char count :f))

(defmotion find-char-backward ("F") (:char-arg t) (ed line col count char)
  "Back to the previous occurrence on the line of the character typed next."
  (setf (editor-last-find ed) (cons :ff char))
  (find-in-line ed line col char count :ff))

(defmotion till-char ("t") (:kind :inclusive :char-arg t) (ed line col count char)
  "To just before the next occurrence on the line of the character typed next."
  (setf (editor-last-find ed) (cons :t char))
  (find-in-line ed line col char count :t))

(defmotion till-char-backward ("T") (:char-arg t) (ed line col count char)
  "Back to just after the previous occurrence on the line of the character typed next."
  (setf (editor-last-find ed) (cons :tt char))
  (find-in-line ed line col char count :tt))

(defun repeat-find (ed line col count reverse)
  (let ((last (editor-last-find ed)))
    (unless last (motion-failed))
    (let ((kind (if reverse
                    (ecase (car last) (:f :ff) (:ff :f) (:t :tt) (:tt :t))
                    (car last))))
      (multiple-value-bind (l c) (find-in-line ed line col (cdr last) count kind :repeat t)
        ;; Third value overrides the motion kind: forward finds are inclusive.
        (values l c (if (member kind '(:f :t)) :inclusive :exclusive))))))

(defmotion repeat-find-forward (";") () (ed line col count)
  "Repeat the last f, F, t or T."
  (repeat-find ed line col count nil))

(defmotion repeat-find-reverse (",") () (ed line col count)
  "Repeat the last f, F, t or T the other way."
  (repeat-find ed line col count t))

;;; Matching brackets

(defparameter +brackets+ "()[]{}")

(defun find-matching-bracket (b line col &key (min-line 0) (max-line (last-line b)) max-length)
  "Position of the bracket matching the one at LINE, COL, searching no further
than MIN-LINE and MAX-LINE and skipping lines longer than MAX-LENGTH. Returns
NIL if there is none. In a Lisp buffer, brackets in strings and comments only
match each other."
  (let* ((s (line-text b line))
         (idx (and (< -1 col (length s)) (position (char s col) +brackets+))))
    (when idx
      (let* ((open-p (evenp idx))
             (open (char +brackets+ (if open-p idx (1- idx))))
             (close (char +brackets+ (if open-p (1+ idx) idx)))
             (literal (syntax-literal-p (lisp-line-attrs b line s) col))
             (depth 0))
        (flet ((scan (l str from to step)
                 (unless (and max-length (> (length str) max-length))
                   (let ((attrs (lisp-line-attrs b l str)))
                     (loop for c = from then (+ c step)
                           until (if (plusp step) (> c to) (< c to))
                           do (let ((x (char str c)))
                                (when (and (or (char= x open) (char= x close))
                                           (eq literal (syntax-literal-p attrs c)))
                                  (if (char= x (if open-p open close))
                                      (incf depth)
                                      (progn (decf depth)
                                             (when (zerop depth)
                                               (return-from find-matching-bracket (values l c))))))))))))
          (if open-p
              (loop for l from line to (min max-line (last-line b))
                    for str = (line-text b l)
                    do (scan l str (if (= l line) col 0) (1- (length str)) 1))
              (loop for l from line downto (max min-line 0)
                    for str = (line-text b l)
                    do (scan l str (if (= l line) col (1- (length str))) 0 -1)))
          nil)))))

(defun matching-bracket (b line col)
  "Position of the bracket matching the first bracket at or after COL on LINE."
  (let* ((s (line-text b line))
         (i (position-if (lambda (ch) (find ch +brackets+)) s :start (min col (length s)))))
    (unless i (motion-failed))
    (multiple-value-bind (l c) (find-matching-bracket b line i)
      (unless l (motion-failed))
      (values l c))))

(defmotion match-pair ("%") (:kind :inclusive :jump t) (ed line col count)
  "To the bracket that matches the one at or after the cursor: ( ) [ ] { }.
In Lisp code brackets in strings, character literals and comments are not
counted. With a count, to the line that far through the file in percent."
  (if count
      (let ((b (editor-buffer ed)))
        (when (> count 100) (motion-failed))
        (line-first-nonblank ed (max 0 (min (last-line b)
                                            (1- (floor (+ (* count (line-count b)) 99) 100))))))
      (matching-bracket (editor-buffer ed) line col)))

;;; Whole-buffer and window motions

(defmotion goto-line ("G") (:kind :linewise :jump t) (ed line col count)
  "To line count; without a count, to the last line."
  (let ((b (editor-buffer ed)))
    (line-first-nonblank ed (if count (max 0 (min (1- count) (last-line b))) (last-line b)))))

(defmotion goto-first-line ("gg") (:kind :linewise :jump t) (ed line col count)
  "To line count; without a count, to the first line."
  (let ((b (editor-buffer ed)))
    (line-first-nonblank ed (if count (max 0 (min (1- count) (last-line b))) 0))))

(defmotion window-top-line ("H") (:kind :linewise :jump t) (ed line col count)
  "To the top line of the window; a count goes to that line from the top."
  (line-first-nonblank ed (min (+ (window-top ed) (1- (or count 1))) (last-visible-line ed))))

(defmotion window-middle-line ("M") (:kind :linewise :jump t) (ed line col count)
  "To the middle line of the window."
  (line-first-nonblank ed (floor (+ (window-top ed) (last-visible-line ed)) 2)))

(defmotion window-bottom-line ("L") (:kind :linewise :jump t) (ed line col count)
  "To the bottom line of the window; a count goes to that line from the bottom."
  (line-first-nonblank ed (max (window-top ed) (- (last-visible-line ed) (1- (or count 1))))))

;;; Paragraphs, sentences, sections

(defmotion paragraph-forward ("}") (:jump t) (ed line col count)
  "Forward to the blank line after the paragraph."
  (let* ((b (editor-buffer ed)) (l line) (last (last-line b)))
    (dotimes (i (or count 1))
      (when (and (= l last) (= i 0) (>= col (max 0 (1- (line-length b l)))) (not *operator-pending*))
        (motion-failed))
      (loop while (and (< l last) (empty-line-p b l)) do (incf l))
      (loop while (and (< l last) (not (empty-line-p b l))) do (incf l)))
    (if (and (= l last) (not (empty-line-p b l)))
        (eof-pos b)
        (values l 0))))

(defmotion paragraph-backward ("{") (:jump t) (ed line col count)
  "Back to the blank line before the paragraph."
  (let* ((b (editor-buffer ed)) (l line))
    (when (and (= l 0) (= col 0)) (motion-failed))
    (dotimes (i (or count 1))
      (loop while (and (> l 0) (empty-line-p b l)) do (decf l))
      (loop while (and (> l 0) (not (empty-line-p b l))) do (decf l)))
    (values l 0)))

(defun sentence-end-at-p (b l c)
  "True if a sentence starts at (L, C): previous non-blank text ends in . ! ? (plus closers)."
  (let ((s (line-text b l)))
    (and (< c (length s))
         (not (blankp (char s c)))
         (or (and (zerop c) (or (zerop l) (empty-line-p b (1- l))))
             (let ((i (1- c)))
               (and (>= i 0) (blankp (char s i))
                    (progn (loop while (and (>= i 0) (blankp (char s i))) do (decf i))
                           (loop while (and (>= i 0) (find (char s i) ")]\"'")) do (decf i))
                           (and (>= i 0) (find (char s i) ".!?")))))
             (and (zerop c) (> l 0)
                  (let* ((p (string-right-trim " 	)]\"'" (line-text b (1- l)))))
                    (and (plusp (length p)) (find (char p (1- (length p))) ".!?"))))))))

(defun next-sentence-start (b l c)
  (loop
    (multiple-value-bind (nl nc) (next-pos b l c)
      (unless nl (return (eof-pos b)))
      (setf l nl c nc)
      (when (or (and (= c 0) (empty-line-p b l)) (sentence-end-at-p b l c))
        (return (values l c))))))

(defun prev-sentence-start (b l c)
  (loop
    (multiple-value-bind (pl pc) (prev-pos b l c)
      (unless pl (return (values 0 0)))
      (setf l pl c pc)
      (when (or (and (= c 0) (empty-line-p b l)) (sentence-end-at-p b l c))
        (return (values l c))))))

(defmotion sentence-forward (")") (:jump t) (ed line col count)
  "Forward to the start of the next sentence."
  (let ((b (editor-buffer ed)) (l line) (c col))
    (dotimes (i (or count 1)) (multiple-value-setq (l c) (next-sentence-start b l c)))
    (values l c)))

(defmotion sentence-backward ("(") (:jump t) (ed line col count)
  "Back to the start of the sentence, or of the one before."
  (let ((b (editor-buffer ed)) (l line) (c col))
    (dotimes (i (or count 1)) (multiple-value-setq (l c) (prev-sentence-start b l c)))
    (values l c)))

(defun section-start-p (b l)
  (let ((s (line-text b l)))
    (and (plusp (length s)) (find (char s 0) "{(" ))))

(defmotion section-forward ("]]") (:jump t) (ed line col count)
  "Forward to the next line that begins with { or (, or to the last line."
  (let* ((b (editor-buffer ed)) (l line))
    (dotimes (i (or count 1))
      (setf l (or (loop for x from (1+ l) to (last-line b) when (section-start-p b x) return x)
                  (last-line b))))
    (values l 0)))

(defmotion section-backward ("[[") (:jump t) (ed line col count)
  "Back to the previous line that begins with { or (, or to the first line."
  (let* ((b (editor-buffer ed)) (l line))
    (dotimes (i (or count 1))
      (setf l (or (loop for x from (1- l) downto 0 when (section-start-p b x) return x) 0)))
    (values l 0)))

;;; Searches

(defmotion search-forward ("/") (:jump t) (ed line col count)
  "Search forward for a pattern typed on the command line.
An empty pattern is the last one searched for. /pat/e puts the cursor on the
end of the match, /pat/+1 on the line below it. With 'incsearch' the matches
show as the pattern is typed."
  (search-motion ed line col count :forward "/"))

(defmotion search-backward ("?") (:jump t) (ed line col count)
  "Search backward for a pattern typed on the command line.
An empty pattern is the last one searched for; ?pat?e and ?pat?-1 place the
cursor as with /."
  (search-motion ed line col count :backward "?"))

(defmotion search-next ("n") (:jump t) (ed line col count)
  "Repeat the last search, in the direction it was made."
  (search-pattern ed (editor-last-search ed) (editor-last-search-dir ed) line col :count count))

(defmotion search-previous ("N") (:jump t) (ed line col count)
  "Repeat the last search, in the opposite direction."
  (search-pattern ed (editor-last-search ed)
                  (if (eq (editor-last-search-dir ed) :forward) :backward :forward)
                  line col :count count))

(defmotion search-word-forward ("*") (:jump t) (ed line col count)
  "Search forward for the word under the cursor, as a whole word."
  (star-search ed line col count :forward))

(defmotion search-word-backward ("#") (:jump t) (ed line col count)
  "Search backward for the word under the cursor, as a whole word."
  (star-search ed line col count :backward))

;;; Marks

(defun mark-position (ed char)
  (let* ((b (editor-buffer ed))
         (name (if (eql char #\`) #\' char))
         (off (get-mark b name)))
    (unless off (vi-error "Mark not set"))
    (offset-pos b off)))

(defmotion goto-mark-line ("'") (:kind :linewise :jump t :char-arg t) (ed line col count char)
  "To the first character that is not blank on the line of the mark typed next.
'' is the line the cursor was on before the last jump. Linewise."
  (line-first-nonblank ed (nth-value 0 (mark-position ed char))))

(defmotion goto-mark ("`") (:jump t :char-arg t) (ed line col count char)
  "To the position of the mark typed next.
`` is where the cursor was before the last jump, `. the last change, `[ and `]
the start and end of the text last changed."
  (mark-position ed char))
