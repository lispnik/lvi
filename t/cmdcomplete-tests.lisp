;;;; t/cmdcomplete-tests.lisp — Tab on the : line
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :cmdcomplete :in :lvi)
(in-suite :cmdcomplete)

(defun line-after (keys &key (text "|abc") ed)
  "The : line, and what is shown after it, once KEYS have been typed and the editor waits:
(values line hint editor)."
  (let ((ed (or ed (make-test-editor text :cols 100)))
        (line nil) (hint nil))
    (setf (lvi::editor-before-block-fn ed)
          (lambda (e)
            (setf line (and (lvi::editor-cmdline e) (coerce (cdr (lvi::editor-cmdline e)) 'simple-string))
                  hint (lvi::editor-cmdline-hint e))))
    (run-keys nil keys :ed ed)
    (values line hint ed)))

(test command-names
  (is (string= "colorscheme" (line-after ":colo<Tab>")))
  ;; The command the letters stand for now comes first, then the others by name.
  (is (string= "substitute" (line-after ":s<Tab>")))
  (is (string= "saveimage" (line-after ":s<Tab><Tab>")))
  (multiple-value-bind (line hint) (line-after ":und<Tab>")
    (is (string= "undo" line))
    (is (search "(1 of 3) undodiff undolist" hint)))
  (is (string= "undodiff" (line-after ":und<Tab><Tab>")))
  ;; Round to what was typed, and backwards from it.
  (multiple-value-bind (line hint) (line-after ":und<Tab><Tab><Tab><Tab>")
    (is (string= "und" line))
    (is (string= "(3)" hint)))
  (is (string= "undolist" (line-after ":und<C-p>")))
  ;; After a range, and nothing for what is no command.
  (is (string= "1,5del" (line-after ":1,5del")))
  (is (string= "1,5delete" (line-after ":1,5del<Tab>")))
  (is (string= "%substitute" (line-after ":%s<Tab>")))
  (is (string= "'a,'bdelete" (line-after ":'a,'bdel<Tab>")))
  (is (string= "zzq" (line-after ":zzq<Tab>"))))

(test a-lone-candidate-is-taken
  ;; Tab again completes what follows it.
  (multiple-value-bind (line hint) (line-after ":colorsc<Tab>")
    (is (string= "colorscheme" line))
    (is (null hint)))
  (is (string= "colorscheme default" (line-after ":colorsc<Tab> de<Tab>"))))

(test typing-ends-the-round
  (multiple-value-bind (line hint) (line-after ":und<Tab>x")
    (is (string= "undox" line))
    (is (null hint)))
  (is (string= "undo" (line-after ":und<Tab><BS>o"))))

(test options
  (is (string= "set tabstop" (line-after ":set tabs<Tab>")))
  (is (string= "set number nowrap" (line-after ":set number now<Tab>")))
  (is (string= "set invwrap" (line-after ":set invwr<Tab>")))
  (is (string= "set invwrapscan" (line-after ":set invwr<C-n><C-n>")))
  ;; no and inv are for the options that are on or off.
  (is (string= "set notabs" (line-after ":set notabs<Tab>")))
  (is (string= "set ts=" (line-after ":set ts=<Tab>"))))

(test themes-and-faces
  (is (string= "colorscheme solarized-dark" (line-after ":colorscheme sol<Tab>")))
  (is (string= "colorscheme solarized-light" (line-after ":colorscheme sol<Tab><Tab>")))
  (is (string= "highlight comment" (line-after ":highlight com<Tab>")))
  (is (string= "hi comment fg=" (line-after ":hi comment f<Tab>")))
  (is (string= "hi comment fg=bright-blue" (line-after ":hi comment fg=bright-blu<Tab>")))
  (is (string= "hi comment fg=red italic" (line-after ":hi comment fg=red it<Tab>"))))

(test fixed-words-and-help
  (is (string= "yankas base64" (line-after ":yankas b<Tab>")))
  (is (string= "xref callees" (line-after ":xref calle<Tab>")))
  (is (string= "help :substitute" (line-after ":help :subst<Tab>")))
  (is (string= "help themes" (line-after ":help them<Tab>")))
  (is (string= "help tabstop" (line-after ":help tabst<Tab>")))
  (is (string= "au BufWritePre" (line-after ":au BufWriteP<Tab>"))))

(test files
  (with-temp-dir (dir)
    (let ((d (namestring dir)))
      (write-octets (concatenate 'string d "alpha.txt") (octets "a"))
      (write-octets (concatenate 'string d "alps.txt") (octets "a"))
      (write-octets (concatenate 'string d ".hidden") (octets "a"))
      (ensure-directories-exist (concatenate 'string d "sub/"))
      (write-octets (concatenate 'string d "sub/inner.lisp") (octets "a"))
      (multiple-value-bind (line hint) (line-after (format nil ":e ~Aal<Tab>" d))
        (is (string= (format nil "e ~Aalpha.txt" d) line))
        (is (search "(1 of 2)" hint)))
      (is (string= (format nil "e ~Aalps.txt" d) (line-after (format nil ":e ~Aal<Tab><Tab>" d))))
      ;; A directory has its slash, and Tab goes on into it.
      (is (string= (format nil "split ~Asub/" d) (line-after (format nil ":split ~Asu<Tab>" d))))
      (is (string= (format nil "split ~Asub/inner.lisp" d) (line-after (format nil ":split ~Asu<Tab><Tab>" d))))
      ;; Hidden files only when a dot is typed.
      (is (= 3 (length (lvi::complete-file d))))
      (is (equal (list (concatenate 'string d ".hidden")) (lvi::complete-file (concatenate 'string d "."))))
      (is (string= (format nil "w! ~Aalpha.txt" d) (line-after (format nil ":w! ~Aalph<Tab>" d))))
      ;; Relative to the working directory.
      (let ((ed (make-test-editor "|" :cols 100)))
        (run-keys nil (format nil ":cd ~A<CR>" d) :ed ed)
        (is (string= "e alpha.txt" (line-after ":e alp<Tab>" :ed ed)))
        (is (string= "e sub/inner.lisp" (line-after ":e sub/i<Tab>" :ed ed)))
        ;; A buffer that is loaded.
        (run-keys nil ":e sub/inner.lisp<CR>:e alpha.txt<CR>" :ed ed)
        (is (string= "b sub/inner.lisp" (line-after ":b su<Tab>" :ed ed)))))))

(test other-lines-and-commands-without-arguments
  ;; On a search line Tab is a tab.
  (is (string= (format nil "ab~C" #\Tab) (line-after "/ab<Tab>")))
  ;; A command that says nothing of its arguments completes nothing.
  (is (string= "undo x" (line-after ":undo x<Tab>"))))

(test the-candidates-are-drawn-after-the-line
  (let ((ed (make-test-editor "|abc" :rows 5 :cols 60))
        (row nil))
    (setf (lvi::editor-before-block-fn ed)
          (lambda (e)
            (let ((g (lvi::render e)))
              (setf row (string-right-trim " " (lvi::grid-row-string g (1- (lvi::grid-rows g))))))))
    (run-keys nil ":und<Tab>" :ed ed)
    (is (string= ":undo   (1 of 3) undodiff undolist" row))
    ;; Gone with the line.
    (run-keys nil "<Esc>" :ed ed)
    (is (null (lvi::editor-cmdline-hint ed)))))

(test what-is-completed-is-said-in-the-definition
  (is (eq :file (lvi::excmd-complete (lvi::find-ex-command "edit"))))
  (is (eq :theme (lvi::excmd-complete (lvi::find-ex-command "colorscheme"))))
  (is (null (lvi::excmd-complete (lvi::find-ex-command "undo"))))
  ;; A command of your own.
  (lvi:defex "zzpick" (:complete '("apple" "apricot" "banana") :range :none) (ed inv)
    "Pick a fruit, to see that a list of words completes."
    nil)
  (unwind-protect
       (progn
         (is (string= "zzpick apple" (line-after ":zzpick ap<Tab>")))
         (is (string= "zzpick apricot" (line-after ":zzpick ap<Tab><Tab>"))))
    (setf lvi::*ex-commands* (remove "zzpick" lvi::*ex-commands* :key #'lvi::excmd-name :test #'string=))))

(test a-long-hint-stops-short-of-the-last-column
  (let ((ed (make-test-editor "|x" :rows 5 :cols 30)))
    (setf (lvi::editor-cmdline ed) (cons ":" "e a")
          (lvi::editor-cmdline-hint ed) (format nil "(1 of 9) ~{~A~^ ~}" (loop repeat 9 collect "a-long-name/")))
    (let* ((g (lvi::render ed))
           (row (lvi::grid-row-string g 4)))
      (is (lvi::string-prefix-p ":e a   (1 of 9) a-long-name/" row))
      (is (char= #\Space (char row 29)) "the bottom right cell is left alone")
      (is (find-if-not (lambda (ch) (char= ch #\Space)) row :start 24 :end 29)
          "the hint runs up to the column before it"))))
