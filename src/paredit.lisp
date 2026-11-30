;;;; paredit.lisp — changing the structure of Lisp code
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Commands that move brackets and elements, so the brackets stay balanced.
;;;; "The list" is the one the cursor is in (or whose bracket it is on).
;;;;
;;;;   >)   slurp: the list takes in the element after it        (a b) c  ->  (a b c)
;;;;   <)   barf: the list's last element moves out after it     (a b c)  ->  (a b) c
;;;;   <(   slurp backward                                       a (b c)  ->  (a b c)
;;;;   >(   barf backward                                        (a b c)  ->  a (b c)
;;;;   >e   move the element at the cursor right, past the next one
;;;;   <e   move it left
;;;;   gr   raise: the element at the cursor replaces the list   (a (b c))  ->  (a b), on b
;;;;   gs   splice: the list's brackets go                       (a (b c))  ->  (a b c)
;;;;   gw   wrap the element at the cursor in parentheses        a b  ->  (a) b
;;;;
;;;; All take a count and repeat with . The first six are spelled like an
;;;; operator and a motion; without 'lisp' they are that operator and motion.

(in-package #:lvi)

(defun structure-error (fmt &rest args)
  (error 'vi-error :message (apply #'format nil fmt args)))

(defun list-around-cursor (ed)
  "(values open-offset close-offset scanner) of the list the cursor is in or on."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b))
         (l (cursor-line ed)) (c (cursor-col ed)))
    (multiple-value-bind (ol oc)
        (cond ((lscan-bracket sc l c +open-brackets+) (values l c))
              ((lscan-bracket sc l c +close-brackets+) (find-matching-bracket b l c))
              (t (sx-enclosing-open sc l c)))
      (unless ol (structure-error "The cursor is not in a list"))
      (multiple-value-bind (ml mc) (find-matching-bracket b ol oc)
        (unless ml (structure-error "The list is not closed"))
        (values (pos-offset b ol oc) (pos-offset b ml mc) sc)))))

(defun elements-from (b sc l c)
  "The elements from L, C to the end of their list, as (start . end) offsets, END exclusive."
  (let ((elements '()))
    (sx-map-elements sc l c
                     (lambda (sl scol el ec)
                       (push (cons (pos-offset b sl scol) (1+ (pos-offset b el ec))) elements)
                       nil))
    (nreverse elements)))

(defun list-elements (b sc open)
  "The elements of the list whose open bracket is at offset OPEN."
  (multiple-value-bind (l c) (offset-pos b open)
    (elements-from b sc l (1+ c))))

(defun sibling-elements (b sc offset)
  "The elements of the list that holds OFFSET (of the top level, if none does)."
  (multiple-value-bind (l c) (offset-pos b offset)
    (multiple-value-bind (il ic) (sx-container-start sc l c)
      (elements-from b sc il ic))))

(defun keep-cursor-at (ed offset)
  (goto-offset ed (max 0 (min offset (buffer-length (editor-buffer ed))))))

(defun slurp-forward (ed)
  (multiple-value-bind (open close sc) (list-around-cursor ed)
    (let* ((b (editor-buffer ed))
           (cursor (cursor-offset ed))
           (next (find-if (lambda (e) (> (car e) close)) (sibling-elements b sc open))))
      (unless next (structure-error "Nothing after the list to take in"))
      (let* ((bracket (buffer-substring b close (1+ close)))
             (between (buffer-substring b (1+ close) (cdr next)))
             ;; An empty list takes the element without the blanks before it.
             (between (if (= close (1+ open)) (string-left-trim '(#\Space #\Tab #\Newline) between) between)))
        (buffer-replace b close (cdr next) (concatenate 'string between bracket))
        (keep-cursor-at ed (if (= cursor close) open cursor))))))

(defun barf-forward (ed)
  (multiple-value-bind (open close sc) (list-around-cursor ed)
    (let* ((b (editor-buffer ed))
           (cursor (cursor-offset ed))
           (elements (list-elements b sc open))
           (last (or (car (last elements)) (structure-error "The list is empty")))
           (before (car (last (butlast elements))))
           (new-close (if before (cdr before) (1+ open)))
           (bracket (buffer-substring b close (1+ close)))
           (moved (string-right-trim '(#\Space #\Tab #\Newline) (buffer-substring b new-close close)))
           (moved (if (and (plusp (length moved)) (not (blankp (char moved 0))) (char/= (char moved 0) #\Newline))
                      (concatenate 'string " " moved)
                      moved)))
      (declare (ignorable last))
      (buffer-replace b new-close (1+ close) (concatenate 'string bracket moved))
      (keep-cursor-at ed (if (>= cursor new-close) (max open (1- new-close)) cursor)))))

(defun list-element-start (b sc open)
  "Where the element that is the list at OPEN begins: before its prefix ('( #'( ,@()."
  (let ((e (find-if (lambda (e) (and (<= (car e) open) (< open (cdr e)))) (sibling-elements b sc open))))
    (if e (car e) open)))

(defun slurp-backward (ed)
  (multiple-value-bind (open close sc) (list-around-cursor ed)
    (declare (ignore close))
    (let* ((b (editor-buffer ed))
           (cursor (cursor-offset ed))
           (start (list-element-start b sc open))
           (previous (find-if (lambda (e) (<= (cdr e) start)) (sibling-elements b sc open) :from-end t)))
      (unless previous (structure-error "Nothing before the list to take in"))
      (let ((head (buffer-substring b start (1+ open)))
            (between (buffer-substring b (car previous) start)))
        (buffer-replace b (car previous) (1+ open) (concatenate 'string head between))
        (keep-cursor-at ed (if (<= start cursor open) (- cursor (- start (car previous))) cursor))))))

(defun barf-backward (ed)
  (multiple-value-bind (open close sc) (list-around-cursor ed)
    (let* ((b (editor-buffer ed))
           (cursor (cursor-offset ed))
           (elements (list-elements b sc open))
           (first (or (first elements) (structure-error "The list is empty")))
           (next (second elements))
           (start (list-element-start b sc open))
           (head (buffer-substring b start (1+ open)))
           (until (if next (car next) close))
           (moved (string-left-trim '(#\Space #\Tab #\Newline) (buffer-substring b (1+ open) until)))
           (moved (if (or (zerop (length moved)) (blankp (char moved (1- (length moved))))
                          (char= (char moved (1- (length moved))) #\Newline))
                      moved
                      (concatenate 'string moved " "))))
      (declare (ignorable first))
      (buffer-replace b start until (concatenate 'string moved head))
      (keep-cursor-at ed (if (< cursor until)
                             (+ start (length moved) (1- (length head)))
                             cursor)))))

(defun element-at-cursor (ed)
  "(values element siblings scanner): the element the cursor is on, or the next one after it."
  (let* ((b (editor-buffer ed))
         (sc (make-lscan b))
         (l (cursor-line ed)) (c (cursor-col ed)))
    ;; On a closing bracket, the element is the list it closes.
    (when (lscan-bracket sc l c +close-brackets+)
      (multiple-value-bind (ml mc) (find-matching-bracket b l c)
        (when ml (setf l ml c mc))))
    (let* ((off (pos-offset b l c))
           (siblings (sibling-elements b sc off))
           (e (or (find-if (lambda (e) (< off (cdr e))) siblings)
                  (structure-error "No element here"))))
      (values e siblings sc))))

(defun transpose-element (ed direction)
  "Swap the element at the cursor with the one after it (DIRECTION 1) or before it (-1)."
  (multiple-value-bind (e siblings) (element-at-cursor ed)
    (let* ((b (editor-buffer ed))
           (pos (position e siblings))
           (other (if (plusp direction)
                      (nth (1+ pos) siblings)
                      (and (plusp pos) (nth (1- pos) siblings)))))
      (unless other
        (structure-error (if (plusp direction) "This is the last element" "This is the first element")))
      (let* ((left (if (plusp direction) e other))
             (right (if (plusp direction) other e))
             (within (max 0 (- (cursor-offset ed) (car e))))
             (lt (buffer-substring b (car left) (cdr left)))
             (mid (buffer-substring b (cdr left) (car right)))
             (rt (buffer-substring b (car right) (cdr right))))
        (buffer-replace b (car left) (cdr right) (concatenate 'string rt mid lt))
        ;; The cursor stays on the element that moved.
        (keep-cursor-at ed (+ (if (plusp direction)
                                  (+ (car left) (length rt) (length mid))
                                  (car left))
                              within))))))

(defun raise-element (ed)
  (multiple-value-bind (e siblings sc) (element-at-cursor ed)
    (declare (ignore siblings))
    (let ((b (editor-buffer ed)))
      (multiple-value-bind (l c) (offset-pos b (car e))
        (multiple-value-bind (ol oc) (sx-enclosing-open sc l c)
          (unless ol (structure-error "The element is not in a list"))
          (multiple-value-bind (ml mc) (find-matching-bracket b ol oc)
            (unless ml (structure-error "The list is not closed"))
            (let* ((open (pos-offset b ol oc))
                   (start (list-element-start b sc open))
                   (text (buffer-substring b (car e) (cdr e))))
              (buffer-replace b start (1+ (pos-offset b ml mc)) text)
              (keep-cursor-at ed start))))))))

(defun splice-list (ed)
  (multiple-value-bind (open close) (list-around-cursor ed)
    (let ((b (editor-buffer ed))
          (cursor (cursor-offset ed)))
      (buffer-replace b close (1+ close) "")
      (buffer-replace b open (1+ open) "")
      (keep-cursor-at ed (cond ((<= cursor open) open)
                               ((>= cursor close) (max open (- close 2)))
                               (t (1- cursor)))))))

(defun wrap-element (ed)
  (let ((e (element-at-cursor ed))
        (b (editor-buffer ed)))
    (buffer-replace b (cdr e) (cdr e) ")")
    (buffer-replace b (car e) (car e) "(")
    (keep-cursor-at ed (car e))))

(defmacro define-structure-command (name key (operator motion) function doc)
  "A command on KEY that calls FUNCTION count times in a Lisp buffer. Elsewhere
KEY is OPERATOR applied to MOTION, as it is spelled. DOC is its documentation string."
  `(defcommand ,name (,key) (:repeat t) (ed cmd)
     ,doc
     (cond ((lisp-structure-p ed)
            (dotimes (i (or (cmd-count cmd) 1)) (,function ed)))
           (,(if operator t nil) (run-shorthand ed cmd ,operator ,motion))
           (t (structure-error "Only with 'lisp' set")))))

(define-structure-command slurp-forward-command ">)" (">" ")") slurp-forward
  "Slurp: the list takes in the element after it.  (a b) c  becomes  (a b c).
The list is the one the cursor is in, or whose bracket it is on. Without
'lisp' this is > applied to ), as it is spelled.")
(define-structure-command barf-forward-command "<)" ("<" ")") barf-forward
  "Barf: the last element of the list moves out after it.  (a b c)  becomes  (a b) c.
Without 'lisp' this is < applied to ).")
(define-structure-command slurp-backward-command "<(" ("<" "(") slurp-backward
  "Slurp backward: the list takes in the element before it.  a (b c)  becomes  (a b c).
Without 'lisp' this is < applied to (.")
(define-structure-command barf-backward-command ">(" (">" "(") barf-backward
  "Barf backward: the first element of the list moves out before it.  (a b c)  becomes  a (b c).
Without 'lisp' this is > applied to (.")
(define-structure-command move-element-right ">e" (">" "e") (lambda (ed) (transpose-element ed 1))
  "Move the element under the cursor right, past the one after it.  (a b c)  on a becomes  (b a c).
The cursor stays on the element. Without 'lisp' this is > applied to e.")
(define-structure-command move-element-left "<e" ("<" "e") (lambda (ed) (transpose-element ed -1))
  "Move the element under the cursor left, past the one before it.
Without 'lisp' this is < applied to e.")
(define-structure-command raise-element-command "gr" (nil nil) raise-element
  "Raise: the element under the cursor replaces the list it is in.  (a (b c))  on c becomes  (a c).
Only with 'lisp' set.")
(define-structure-command splice-list-command "gs" (nil nil) splice-list
  "Splice: the brackets of the list go and its elements stay.  (a (b c))  becomes  (a b c).
Only with 'lisp' set.")
(define-structure-command wrap-element-command "gw" (nil nil) wrap-element
  "Wrap the element under the cursor in parentheses.  a b  on a becomes  (a) b.
Only with 'lisp' set.")
