;;;; t/buffer-tests.lisp — line mapping, marks, undo
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :buffer :in :lvi)
(in-suite :buffer)

(test line-mapping
  (let ((b (lvi::make-buffer (format nil "one~%~%three"))))
    (is (= 3 (lvi:line-count b)))
    (is (string= "one" (lvi:line-text b 0)))
    (is (string= "" (lvi:line-text b 1)))
    (is (string= "three" (lvi:line-text b 2)))
    (is (= 4 (lvi:line-start b 1)))
    (is (= 4 (lvi:line-end b 1)))
    (is (= 10 (lvi:line-end b 2)))
    (is (equal '(2 1) (multiple-value-list (lvi::offset-pos b 6))))))

(test empty-buffer-is-one-line
  (let ((b (lvi::make-buffer "")))
    (is (= 1 (lvi:line-count b)))
    (is (string= "" (lvi:line-text b 0)))))

(test marks-move-with-edits
  (let ((b (lvi::make-buffer (format nil "aaa~%bbb~%ccc"))))
    (lvi::set-mark b #\a 8)            ; start of ccc
    (lvi:buffer-replace b 0 0 "XX")
    (is (= 10 (lvi::get-mark b #\a)))
    (lvi:buffer-replace b 2 6 "")       ; delete "aaa\n"
    (is (= 6 (lvi::get-mark b #\a)))))

(test mark-invalidated-when-line-deleted
  (let ((b (lvi::make-buffer (format nil "aaa~%bbb~%ccc"))))
    (lvi::set-mark b #\a 5)
    (lvi:buffer-replace b 4 8 "")
    (is (null (lvi::get-mark b #\a)))))

(test mark-on-last-line-invalidated
  (let ((b (lvi::make-buffer (format nil "aaa~%bbb"))))
    (lvi::set-mark b #\a 5)
    (lvi:buffer-replace b 3 7 "")
    (is (null (lvi::get-mark b #\a)))))

(test mark-survives-partial-deletion
  (let ((b (lvi::make-buffer (format nil "abcdef"))))
    (lvi::set-mark b #\a 3)
    (lvi:buffer-replace b 1 5 "")
    (is (= 1 (lvi::get-mark b #\a)))))

(test modified-flag-follows-undo
  (let ((ed (run-keys "abc" "x")))
    (is (lvi::buffer-modified-p (lvi:editor-buffer ed)))
    (run-keys nil "u" :ed ed)
    (is (not (lvi::buffer-modified-p (lvi:editor-buffer ed))))))

(test registers-shift-on-linewise-delete
  (let ((ed (run-keys (format nil "|one~%two~%three") "dddd")))
    (is (string= "two" (lvi::reg-text (lvi:register-get ed #\1))))
    (is (string= "one" (lvi::reg-text (lvi:register-get ed #\2))))
    (is (lvi::reg-linewise (lvi:register-get ed #\")))))

(test small-delete-register
  (let ((ed (run-keys "|foo bar" "dw")))
    (is (string= "foo " (lvi::reg-text (lvi:register-get ed #\-))))
    (is (null (lvi:register-get ed #\1)))))

(test yank-register-zero-and-append
  (let ((ed (run-keys "|foo bar" "yw\"ayiww\"Ayiw")))
    (is (string= "foo " (lvi::reg-text (lvi:register-get ed #\0))))
    (is (string= "foobar" (lvi::reg-text (lvi:register-get ed #\a))))))

(test tracker-set-matches-individual-trackers
  (let* ((state (sb-ext:seed-random-state 99))
         (b (lvi::make-buffer (format nil "~{~A~^~%~}" (loop for i below 300 collect (format nil "line ~D" i)))))
         (starts (loop for l from 0 below 300 by 3 collect (lvi:line-start b l)))
         (singles (mapcar (lambda (o) (lvi::add-tracker b o)) starts))
         (ts (lvi::add-tracker-set b starts)))
    (dotimes (i 400)
      (let* ((len (lvi:buffer-length b))
             (s (random (1+ len) state))
             (e (min len (+ s (random 30 state))))
             (text (if (zerop (random 2 state)) "" (format nil "x~%y"))))
        (lvi:buffer-replace b s e text)))
    (loop for tr in singles
          for k from 0
          do (is (eq (lvi::tracker-valid tr) (lvi::ts-valid-p ts k)))
             (when (lvi::tracker-valid tr)
               (is (= (lvi::tracker-offset tr) (lvi::ts-offset ts k)))))))
