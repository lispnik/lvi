;;;; t/rope-tests.lisp — the rope against a plain-string model
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :rope :in :lvi)
(in-suite :rope)

(defun random-text (state n)
  (let ((alphabet (format nil "abcdefgh ~C~C" #\Newline #\Newline)))
    (coerce (loop repeat n collect (char alphabet (random (length alphabet) state))) 'string)))

(defun model-line-start (s line)
  (if (zerop line) 0
      (let ((pos -1))
        (dotimes (i line (1+ pos)) (setf pos (position #\Newline s :start (1+ pos)))))))

(test rope-random-edits-match-string-model
  (let ((state (sb-ext:seed-random-state 1234))
        (rope (lvi::string-to-rope ""))
        (model ""))
    (dotimes (i 5000)
      (if (or (zerop (length model)) (< (random 10 state) 6))
          (let* ((k (random (1+ (length model)) state))
                 (s (random-text state (if (zerop (random 50 state)) 3000 (1+ (random 12 state))))))
            (setf rope (lvi:rope-insert rope k s)
                  model (concatenate 'string (subseq model 0 k) s (subseq model k))))
          (let* ((a (random (length model) state))
                 (b (min (length model) (+ a (random 40 state)))))
            (setf rope (lvi:rope-delete rope a b)
                  model (concatenate 'string (subseq model 0 a) (subseq model b))))))
    (is (string= model (lvi:rope-string rope)))
    (is (lvi::rope-valid-p rope))
    (is (= (count #\Newline model) (lvi:rope-lines rope)))
    (loop for line from 0 to (lvi:rope-lines rope) by 7
          do (is (= (model-line-start model line) (lvi:rope-line-start rope line))))
    (loop for off from 0 below (length model) by 13
          do (is (= (count #\Newline model :end off) (lvi:rope-line-of rope off)))
             (is (char= (char model off) (lvi::rope-char rope off))))))

(test rope-persistence
  (let* ((a (lvi:string-to-rope "hello world"))
         (b (lvi:rope-insert a 5 ","))
         (c (lvi:rope-delete b 0 6)))
    (is (string= "hello world" (lvi:rope-string a)))
    (is (string= "hello, world" (lvi:rope-string b)))
    (is (string= " world" (lvi:rope-string c)))))

(test rope-large-is-balanced
  (let* ((s (make-string 200000 :initial-element #\x))
         (r (lvi:string-to-rope s)))
    (dotimes (i 2000) (setf r (lvi:rope-insert r (* i 97) (string #\Newline))))
    (is (lvi::rope-valid-p r))
    (is (< (lvi::height r) 40))
    (is (= 2000 (lvi:rope-lines r)))))
