;;;; t/slime-tests.lisp — completion, argument lists, compiler notes, inspector, macroexpand
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The tests that need a Lisp connect to a Swank server started in this one.

(in-package #:lvi-tests)

(def-suite :slime :in :lvi)
(in-suite :slime)

;;; Without a connection

(test complete-from-buffer-words
  (let ((ed (run-keys (format nil "alphabet alpine beta~%|") "ial<C-n>")))
    (is (string= "alphabet" (lvi::current-line-text ed)))
    (is (search "1 of 2" (message ed))))
  (check (format nil "alphabet alpine beta~%|") "ial<C-n><C-n><Esc>" (format nil "alphabet alpine beta~%alpin|e"))
  ;; Round to what was typed, and backwards from it.
  (check (format nil "alphabet alpine beta~%|") "ial<C-n><C-n><C-n><Esc>" (format nil "alphabet alpine beta~%a|l"))
  (check (format nil "alphabet alpine beta~%|") "ial<C-p><Esc>" (format nil "alphabet alpine beta~%alpin|e"))
  ;; Typing after a completion keeps it.
  (check (format nil "alphabet alpine beta~%|") "ibe<C-n>!<Esc>" (format nil "alphabet alpine beta~%beta|!")))

(test complete-nothing
  (let ((ed (run-keys "alpha |" "a<C-n>")))
    (is (string= "Nothing to complete" (message ed))))
  (let ((ed (run-keys "alpha |" "azz<C-n>")))
    (is (string= "No completions of zz" (message ed)))
    (is (string= "alpha zz" (lvi::current-line-text ed)))))

(test complete-lisp-symbols-as-words
  (let ((ed (run-keys (format nil "(with-open-file (s p))~%|") ":set lisp<CR>i(with-<C-n>")))
    (is (string= "(with-open-file" (lvi::current-line-text ed)))))

(test operator-before-cursor
  (flet ((op (text)
           (let ((ed (make-test-editor text)))
             (setf (lvi::cursor-col ed) (position #\| text))
             (lvi::operator-before-cursor ed))))
    (is (string= "mapcar" (op "(foo (mapcar |")))
    (is (null (op "(foo mapcar |")))
    (is (null (op "(mapcar|")))
    (is (null (op "(1 |")))))

(test form-at-cursor
  (flet ((form (text)
           (let ((ed (make-test-editor text)))
             (setf (lvi:option :lisp) t)
             (multiple-value-bind (s e) (lvi::form-at-cursor ed)
               (lvi::buffer-substring (lvi:editor-buffer ed) s e)))))
    (is (string= "(b c)" (form "(a |(b c) d)")))
    (is (string= "(b c)" (form "(a (b |c) d)")))
    (is (string= "(b c)" (form "(a (b c|) d)")))
    (is (string= "(a (b c) d)" (form "(a (b c) |d)")))))

(test inspector-text-and-parts
  (multiple-value-bind (text parts line)
      (lvi::inspector-text '(:title "A cons" :id 0
                             :content (("car: " (:value "1" 1) "
" "cdr: " (:value "(2 3)" 2) "
" (:action "[more]" 0)) 6 0 500)))
    (is (= 2 line))
    (is (string= (format nil "A cons~%------~%car: 1~%cdr: (2 3)~%[more]") text))
    (is (= 3 (length parts)))
    (destructuring-bind (start end kind id) (second parts)
      (is (string= "(2 3)" (subseq text start end)))
      (is (eq :value kind))
      (is (= 2 id)))))

(test compiler-notes-become-locations
  (let ((locs (lvi::compiler-note-locs
               '((:message "undefined
function FOO" :severity :style-warning
                  :location (:location (:file "/tmp/x.lisp") (:position 12) nil))
                 (:message "no place" :severity :warning :location (:error "none"))))))
    (is (= 1 (length locs)))
    (is (string= "style-warning: undefined function FOO" (lvi::loc-label (first locs))))
    (is (= 12 (lvi::loc-position (first locs))))))

;;; With a connection

(defvar *test-swank-port* nil)

(defun test-swank-port ()
  (or *test-swank-port*
      (setf *test-swank-port*
            (let ((lvi::*swank-port* nil))
              (lvi::start-swank-server 0)))))

(defun pump-until (ed test &optional (seconds 10))
  "Run what the Lisp has sent until TEST is true."
  (let ((lvi:*editor* ed)
        (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop until (funcall test)
          do (when (> (get-internal-real-time) deadline) (return nil))
             (if (lvi::remote-pending-p) (lvi::run-remote-calls ed) (sleep 0.005))
          finally (return t))))

(defmacro with-connected-editor ((ed text) &body body)
  "ED shows TEXT as a Lisp file buffer and is connected to a Lisp."
  `(let ((,ed (make-test-editor ,text)))
     (run-keys nil (format nil ":repl ~D<CR>" (test-swank-port)) :ed ,ed)
     (unwind-protect
          (progn
            (is-true (pump-until ,ed (lambda () (not (lvi::repl-busy (lvi::editor-repl ,ed))))))
            (run-keys nil "<C-^>:set lisp<CR>" :ed ,ed)
            ,@body)
       (ignore-errors (lvi::swank-close (lvi::repl-connection (lvi::editor-repl ,ed)))))))

(test complete-from-the-lisp
  (with-connected-editor (ed "|")
    (run-keys nil "i(with-open-f<C-n>" :ed ed)
    (is (string= "(with-open-file" (lvi::current-line-text ed)))
    (run-keys nil "cc(multiple-value-b<C-n>" :ed ed)
    (is (string= "(multiple-value-bind" (lvi::current-line-text ed)))
    (is (search "of" (message ed)))))

(test arglist-on-space
  (with-connected-editor (ed "|")
    (run-keys nil "i(mapcar " :ed ed)
    (is-true (pump-until ed (lambda () (and (message ed) (search "function" (string-downcase (message ed)))))))
    (run-keys nil ":arglist nth<CR>" :ed ed)
    (is-true (pump-until ed (lambda () (and (message ed) (search "(nth " (string-downcase (message ed)))))))))

(test macroexpand-in-place
  (with-connected-editor (ed (format nil "(progn~%  (when |x~%    (foo)))"))
    (run-keys nil ":macroexpand<CR>" :ed ed)
    (let ((text (lvi:buffer-string (lvi:editor-buffer ed))))
      (is (search "(if x" text))
      (is (not (search "(when" text)))
      ;; Lines after the first sit under the form.
      (is (every (lambda (l) (or (string= l "(progn") (lvi::string-prefix-p "  " l)))
                 (lvi::split-lines text))))
    (is (= 1 (lvi::cursor-line ed)))
    (is (= 2 (lvi::cursor-col ed)))
    (run-keys nil "u" :ed ed)
    (is (string= (format nil "(progn~%  (when x~%    (foo)))") (lvi:buffer-string (lvi:editor-buffer ed))))
    (run-keys nil "gg:macroexpand<CR>" :ed ed)
    (is (search "Not a macro call" (message ed)))))

(test inspect-and-go-into-a-part
  (with-connected-editor (ed "|")
    (run-keys nil ":inspect (list 1 (list :inner 2))<CR>" :ed ed)
    (let ((b (lvi:editor-buffer ed)))
      (is (eq :view (lvi::buffer-kind b)))
      (is (search "[Inspector]" (lvi::buffer-display-name b)))
      (is (search "cons" (string-downcase (lvi:buffer-string b))))
      (is (plusp (length (lvi::buffer-property b :inspector-parts)))))
    ;; Into the part that prints as the inner list, and back.
    (let* ((b (lvi:editor-buffer ed))
           (part (find-if (lambda (p)
                            (search ":INNER" (string-upcase (lvi::buffer-substring b (first p) (second p)))))
                          (lvi::buffer-property b :inspector-parts))))
      (is-true part)
      (when part
        (lvi::goto-offset ed (first part))
        (run-keys nil "<CR>" :ed ed)
        (is (search ":INNER" (string-upcase (lvi:buffer-string (lvi:editor-buffer ed)))))
        (run-keys nil "<C-t>" :ed ed)
        (is (eq :view (lvi::buffer-kind (lvi:editor-buffer ed))))
        (run-keys nil "<C-t>" :ed ed)
        (is (search "first object" (message ed)))))
    (run-keys nil ":inspect (error \"boom\")<CR>" :ed ed)
    (is (search "boom" (message ed)))))

(test compile-notes-fill-the-match-list
  (with-temp-dir (dir)
    (let ((path (namestring (merge-pathnames "noted.lisp" dir))))
      (write-octets path (octets (format nil "(in-package :cl-user)~%~%(defun lvi-test-noted (x)~%  (lvi-test-no-such-function x))~%")))
      (with-connected-editor (ed "|")
        (run-keys nil (format nil ":e ~A<CR>:compile<CR>" path) :ed ed)
        (is-true (pump-until ed (lambda () (search "Compiled" (or (message ed) ""))) 30))
        (is (search "note" (message ed)))
        (is (plusp (length (lvi::editor-matches ed))))
        (is (search "lvi-test-no-such-function"
                    (string-downcase (lvi::loc-label (first (lvi::editor-matches ed))))))
        (is (>= (lvi::cursor-line ed) 2))))))
