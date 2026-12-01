;;;; t/selfdoc-tests.lisp — finding out from inside the editor
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :selfdoc :in :lvi)
(in-suite :selfdoc)

(defun current-line-text (ed)
  (lvi::line-text (lvi:editor-buffer ed) (lvi::cursor-line ed)))

(defmacro with-state-directory ((dir) &body body)
  `(let* ((,dir (format nil "/tmp/lvi-selfdoc-~D-~D/" (sb-posix:getpid) (random 1000000)))
          (lvi::*swap-directory* (concatenate 'string ,dir "swap/")))
     (ensure-directories-exist ,dir)
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree (pathname ,dir) :validate t :if-does-not-exist :ignore))))

;;; Links in the help

(test help-links-go-and-come-back
  (let ((ed (run-keys "|x" ":help<CR>/:tutor teaches<CR>")))
    (is (lvi::string-prefix-p ":tutor" (subseq (current-line-text ed) (lvi::cursor-col ed))))
    (let ((from (lvi::cursor-line ed)))
      (run-keys nil "<C-]>" :ed ed)
      (is (lvi::string-prefix-p "  :tutor" (current-line-text ed)))
      (is (/= from (lvi::cursor-line ed)))
      (run-keys nil "<C-t>" :ed ed)
      (is (= from (lvi::cursor-line ed)))
      ;; Nothing further back.
      (run-keys nil "<C-t>" :ed ed)
      (is (search "Nowhere" (lvi::editor-message ed))))))

(test help-links-read-names-in-sentences
  (is (equal '("(:s," ":s") (lvi::help-link-names "(:s,")))
  (is (equal '("tabstop") (lvi::help-link-names "tabstop")))
  (is (equal '("'lisp'" "lisp") (lvi::help-link-names "'lisp'")))
  (is (equal '(".") (lvi::help-link-names ".")))
  ;; An option named in a sentence of the help.
  (let ((ed (run-keys "|x" ":help :tag<CR>")))
    (run-keys nil "/'lisp'<CR><C-]>" :ed ed)
    (is (lvi::string-prefix-p "  lisp " (current-line-text ed))))
  ;; A word that names nothing.
  (let ((ed (run-keys "|x" ":help<CR>/Everything<CR><C-]>")))
    (is (search "nothing under the name" (lvi::editor-message ed)))))

;;; An option says what it is for

(test set-shows-what-an-option-is-for
  (let ((ed (run-keys "|x" ":set tabstop?<CR>")))
    (is (search "tabstop=8" (lvi::editor-message ed)))
    (is (search "Columns per tab stop" (lvi::editor-message ed))))
  (let ((ed (run-keys "|x" ":set ic?<CR>")))
    (is (search "noignorecase" (lvi::editor-message ed)))
    (is (search "Ignore case" (lvi::editor-message ed)))))

;;; :whence

(test whence-opens-the-definition
  (flet ((whence (topic)
           (let ((ed (run-keys "|x" (format nil ":whence ~A<CR>" topic))))
             (values (current-line-text ed)
                     (file-namestring (or (lvi::buffer-pathname (lvi:editor-buffer ed)) ""))
                     ed))))
    (multiple-value-bind (line file) (whence ":tutor")
      (is (lvi::string-prefix-p "(defex \"tutor\"" line))
      (is (string= "tutor.lisp" file)))
    (multiple-value-bind (line file) (whence "tabstop")
      (is (lvi::string-prefix-p "(defoption tabstop" line))
      (is (string= "options.lisp" file)))
    (is (lvi::string-prefix-p "(defoperator" (whence "dd")))
    (is (lvi::string-prefix-p "(defmotion" (whence "gg")))
    (is (lvi::string-prefix-p "(definsert insert-delete-word" (whence "i_<lt>C-w>")))
    (is (lvi::string-prefix-p "(defarg \"--follow\"" (whence "--follow")))
    (is (lvi::string-prefix-p "(deftheme dark" (whence "dark")))
    (is (lvi::string-prefix-p "(defcommand mouse" (whence "<lt>Mouse>")))
    ;; Commands that say the same are told apart by name.
    (is (lvi::string-prefix-p "(defex \"tNext\"" (whence ":tNext")))
    (is (lvi::string-prefix-p "(defex \"cNext\"" (whence ":cNext")))
    (multiple-value-bind (line file ed) (whence "zzzz")
      (declare (ignore line file))
      (is (search "Nothing is called" (lvi::editor-message ed))))
    ;; ^T comes back.
    (with-state-directory (dir)
      (let* ((file (format nil "~Afile.txt" dir))
             (ed (progn (with-open-file (out file :direction :output) (write-line "mine" out))
                        (run-keys "|x" (format nil ":e ~A<CR>:whence :set<CR>" file)))))
        (is (string= "ex-commands.lisp" (file-namestring (lvi::buffer-pathname (lvi:editor-buffer ed)))))
        (run-keys nil "<C-t>" :ed ed)
        (is (string= "mine" (lvi:buffer-string (lvi:editor-buffer ed))))))))

(test every-ex-command-and-option-can-be-found-in-the-source
  ;; The files are read once here; :whence reads them each time.
  (let ((files (loop for path in (lvi::source-files)
                     collect (lvi::decode-text (lvi::read-file-octets path)))))
    (flet ((found (doc)
             (let ((needle (lvi::docstring-in-source doc)))
               (count-if (lambda (text) (search needle text)) files))))
      (dolist (c lvi::*ex-commands*)
        (is (<= 1 (found (lvi::excmd-doc c))) "the source of :~A" (lvi::excmd-name c)))
      (dolist (o lvi::*option-list*)
        (is (= 1 (found (lvi::opt-doc o))) "the source of ~A" (lvi::opt-name o)))
      (dolist (arg lvi::*args*)
        (is (= 1 (found (lvi::arg-doc arg))) "the source of ~A" (first (lvi::arg-names arg)))))))

;;; The tutorial

(test the-tutorial-opens-a-copy
  (with-state-directory (dir)
    (let* ((ed (run-keys "|x" ":tutor<CR>"))
           (b (lvi:editor-buffer ed)))
      (is (search "Lesson 1" (lvi:buffer-string b)))
      (is (search "Lesson 8" (lvi:buffer-string b)))
      (is (string= "tutor.txt" (file-namestring (lvi::buffer-pathname b))))
      (is (lvi::string-prefix-p dir (namestring (lvi::buffer-pathname b))))
      (is (not (lvi::buffer-modified-p b)))
      ;; It can be changed, and :tutor starts afresh.
      (run-keys nil "ggdGiscribble<Esc>:w<CR>:tutor<CR>" :ed ed)
      (is (search "Lesson 1" (lvi:buffer-string (lvi:editor-buffer ed)))))))

(test the-tutorial-fits-and-teaches-what-exists
  (dolist (line (lvi::split-lines lvi::*tutor-text*))
    (is (<= (length line) 79) "too long: ~A" line))
  (let ((ed (make-test-editor "|x")))
    ;; The ex commands it names.
    (dolist (name '("tutor" "q" "w" "e" "wq" "ls" "b" "split" "vsplit" "help" "set" "whence"
                    "earlier" "undolist" "s" "repl" "colorscheme"))
      (is-true (lvi::find-ex-command name) "no :~A" name))
    ;; The keys it names.
    (dolist (keys '("h" "j" "k" "l" "w" "b" "e" "0" "$" "gg" "G" "<C-f>" "<C-b>" "x" "i" "a" "A" "o" "O"
                    "d" "c" "y" "u" "<C-r>" "." "p" "P" "/" "?" "n" "N" "*" "%" "v" "V" "g-" "g+" "g?"
                    "<C-]>" "<C-t>" "<C-^>" "q" "@" "<C-w>j" "<C-w>c"))
      (let ((list (lvi::parse-key-notation keys)))
        (is-true (nth-value 1 (lvi::find-key-binding ed (lambda () (pop list)))) "no key ~A" keys)))))
