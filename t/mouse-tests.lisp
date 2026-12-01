;;;; t/mouse-tests.lisp — pasted text and the mouse
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :mouse :in :lvi)
(in-suite :mouse)

(defun run-events (ed &rest items)
  "Run ITEMS on editor ED as the terminal would deliver them: a string is keys
in <...> notation, (:paste . text) pasted text and (:mouse kind row col) a
mouse report."
  (let ((input (loop for item in items
                     append (if (stringp item) (lvi::parse-key-notation item) (list item)))))
    (setf (lvi::editor-read-key-fn ed)
          (lambda (e)
            (let ((k (if input (pop input) (error 'lvi::end-of-keys))))
              (cond ((not (consp k)) k)
                    ((eq (first k) :paste) (setf (lvi::editor-pasted e) (rest k)) :paste)
                    (t (setf (lvi::editor-mouse-event e) (rest k)) :mouse)))))
    (let ((lvi:*editor* ed) (lvi::*debug* t))
      (handler-case (catch 'lvi::quit-editor (loop (lvi::editor-step ed)))
        (lvi::end-of-keys () nil)))
    ed))

(defun text-of (ed) (lvi:buffer-string (lvi:editor-buffer ed)))
(defun at (ed) (list (lvi::cursor-line ed) (lvi::cursor-col ed)))
(defun paste (text) (cons :paste text))
(defun mouse (kind row col) (list :mouse kind row col))
(defun lines (&rest lines) (format nil "~{~A~^~%~}" lines))

;;; What the terminal sends

(defun terminal-with-input (string)
  (let* ((term (make-instance 'lvi::terminal :out (make-string-output-stream)))
         (bytes (lvi::encode-string string)))
    (replace (lvi::terminal-buf term) bytes)
    (setf (lvi::terminal-pos term) 0 (lvi::terminal-end term) (length bytes))
    term))

(test mouse-reports-are-decoded
  (is (equal '(:mouse :press 2 4) (lvi::mouse-event "<0;5;3" t)))
  (is (equal '(:mouse :release 2 4) (lvi::mouse-event "<0;5;3" nil)))
  (is (equal '(:mouse :drag 0 0) (lvi::mouse-event "<32;1;1" t)))
  (is (equal '(:mouse :wheel-up 9 0) (lvi::mouse-event "<64;1;10" t)))
  (is (equal '(:mouse :wheel-down 9 0) (lvi::mouse-event "<65;1;10" t)))
  ;; The other buttons and what cannot be read mean nothing.
  (is (null (lvi::mouse-event "<2;5;3" t)))
  (is (null (lvi::mouse-event "<0;5" t)))
  (let ((term (terminal-with-input (format nil "~C[<0;7;2Mx" #\Esc))))
    (is (equal '(:mouse :press 1 6) (lvi::terminal-read-key term)))
    (is (eql #\x (lvi::terminal-read-key term)))))

(test pasted-text-is-one-key
  (let ((term (terminal-with-input (format nil "~C[200~~one~Ctwo~C~Cthré~C[201~~z" #\Esc #\Return #\Return #\Newline #\Esc))))
    (is (equal (cons :paste (lines "one" "two" "thré")) (lvi::terminal-read-key term)))
    (is (eql #\z (lvi::terminal-read-key term)))))

;;; Pasting

(test paste-in-normal-mode
  (let ((ed (run-events (make-test-editor "a|bc") (paste "XY"))))
    (is (string= "aXYbc" (text-of ed)))
    (is (equal '(0 2) (at ed)))
    (run-events ed "u")
    (is (string= "abc" (text-of ed)))
    (run-events ed (paste "12") ".")
    (is (string= "a1122bc" (text-of ed))))
  ;; Nothing in it is a command.
  (let ((ed (run-events (make-test-editor (lines "|one" "two")) (paste (format nil "dd:q!~C" #\Newline)))))
    (is (string= (lines "dd:q!" "one" "two") (text-of ed)))))

(test paste-in-insert-mode-is-literal
  (let ((ed (make-test-editor "|")))
    (run-keys nil ":set ai<CR>:ab teh the<CR>:map! z ZZZ<CR>" :ed ed)
    (run-events ed "i  x" (paste (lines "teh z" "  indented" "end ")) "<Esc>")
    (is (string= (lines "  xteh z" "  indented" "end ") (text-of ed)))
    ;; One undo takes the insertion out; . puts the same text in again.
    (run-events ed "u")
    (is (string= "" (text-of ed)))
    (run-events ed "ia" (paste "bc") "<Esc>" "0" ".")
    (is (string= "abcabc" (text-of ed)))
    (is (search "abc" (lvi::editor-last-insert ed)))))

(test paste-on-the-command-line-and-over-a-selection
  (let ((ed (run-events (make-test-editor (lines "|one" "two" "three")) "/" (paste (format nil "thr~C" #\Newline)) "<CR>")))
    (is (equal '(2 0) (at ed))))
  (let ((ed (run-events (make-test-editor "|one two") "ve" (paste "1"))))
    (is (string= "1 two" (text-of ed)))))

(test a-macro-records-pasted-text-and-no-mouse
  (let ((ed (run-events (make-test-editor "|") "qai" (paste "hi") (mouse :wheel-down 0 0) "<Esc>q")))
    (is (string= "hi" (text-of ed)))
    (run-events ed "o<Esc>@a")
    (is (string= (lines "hi" "hi") (text-of ed)))))

;;; The mouse

(test a-click-puts-the-cursor-there
  (let ((ed (make-test-editor (lines "|one" "two" "three"))))
    (run-events ed (mouse :press 1 2) (mouse :release 1 2))
    (is (equal '(1 2) (at ed)))
    ;; Past the end of a line: its last character. Below the text: the last line.
    (run-events ed (mouse :press 0 40))
    (is (equal '(0 2) (at ed)))
    (run-events ed (mouse :press 10 3))
    (is (= 2 (first (at ed))))
    ;; The message line is not text.
    (run-events ed (mouse :press 0 0) (mouse :press 23 5))
    (is (equal '(0 0) (at ed)))))

(test a-click-allows-for-numbers-tabs-and-wrapping
  (let ((ed (make-test-editor (lines "|one" "two"))))
    (run-keys nil ":set nu<CR>" :ed ed)
    (run-events ed (mouse :press 1 (+ (lvi::number-width ed) 1)))
    (is (equal '(1 1) (at ed))))
  (let ((ed (make-test-editor (format nil "|~Cxy" #\Tab))))
    (run-events ed (mouse :press 0 3))
    (is (equal '(0 0) (at ed)))
    (run-events ed (mouse :press 0 9))
    (is (equal '(0 2) (at ed))))
  (let ((ed (make-test-editor (lines "|0123456789abcdefghijklmno" "next") :cols 10)))
    (run-events ed (mouse :press 1 3))
    (is (equal '(0 13) (at ed)))
    (run-events ed (mouse :press 3 1))
    (is (equal '(1 1) (at ed)))))

(test a-click-goes-to-another-window
  (let ((ed (make-test-editor (lines "|one" "two" "three"))))
    (run-keys nil ":split<CR>" :ed ed)
    (let* ((windows (lvi::editor-windows ed))
           (lower (second windows)))
      (is (eq (first windows) (lvi::editor-current-win ed)))
      (run-events ed (mouse :press (+ (lvi::win-y lower) 2) 1))
      (is (eq lower (lvi::editor-current-win ed)))
      (is (equal '(2 1) (at ed)))
      ;; Its status line: the window, not a place in the text.
      (run-events ed (mouse :press (+ (lvi::win-y (first windows)) (lvi::win-h (first windows)) -1) 0))
      (is (eq (first windows) (lvi::editor-current-win ed))))))

(test dragging-selects
  (let ((ed (run-events (make-test-editor (lines "|abcdefgh" "second"))
                        (mouse :press 0 1) (mouse :drag 0 2) (mouse :drag 0 4) (mouse :release 0 4) "d")))
    (is (string= (lines "afgh" "second") (text-of ed))))
  ;; Across lines, and a click ends the selection.
  (let ((ed (run-events (make-test-editor (lines "|abcdefgh" "second"))
                        (mouse :press 0 6) (mouse :drag 1 1) (mouse :release 1 1) "y"
                        (mouse :press 0 0) "P")))
    (is (string= (lines (format nil "gh~%seabcdefgh") "second") (text-of ed))))
  (let ((ed (run-events (make-test-editor "|abcdefgh")
                        (mouse :press 0 1) (mouse :drag 0 3) (mouse :press 0 5) "x")))
    (is (string= "abcdegh" (text-of ed)))))

(test the-wheel-scrolls
  (let ((ed (make-test-editor (format nil "|~{~D~^~%~}" (loop for i from 1 to 100 collect i)))))
    (run-events ed (mouse :wheel-down 5 5))
    (is (= 3 (lvi::window-top ed)))
    (is (= 3 (first (at ed))))
    (run-events ed (mouse :wheel-down 5 5) (mouse :wheel-up 5 5) (mouse :wheel-up 5 5) (mouse :wheel-up 5 5))
    (is (= 0 (lvi::window-top ed)))))

(test the-mouse-in-insert-mode
  (let ((ed (run-events (make-test-editor (lines "|one" "two")) "iA" (mouse :press 1 3) "B<Esc>")))
    (is (string= (lines "Aone" "twoB") (text-of ed)))))

(test the-mouse-is-described
  (dolist (map (list lvi::*command-map* lvi::*visual-map* lvi::*insert-map* lvi::*cmdline-map*))
    (is-true (lvi::keymap-lookup map (list :mouse)))
    (is-true (lvi::keymap-lookup map (list :paste))))
  (is (string= "<Mouse><Paste>" (lvi::keys-string (lvi::parse-key-notation "<Mouse><Paste>"))))
  (is-true (lvi::find-option "mouse")))
