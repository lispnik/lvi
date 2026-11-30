;;;; operators.lisp — d c y < > ! g~ gu gU and the editing primitives they share
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun delete-lines (ed l1 l2)
  "Delete whole lines L1..L2 and put the cursor on the following line."
  (let* ((b (editor-buffer ed))
         (last (last-line b)))
    (cond ((< l2 last) (buffer-replace b (line-start b l1) (line-start b (1+ l2)) ""))
          ((> l1 0) (buffer-replace b (line-end b (1- l1)) (buffer-length b) ""))
          (t (buffer-replace b 0 (buffer-length b) "")))
    (goto-line-first-nonblank ed (min l1 (last-line b)))))

(defun delete-region (ed region)
  (cond
    ((region-block-p region) (delete-block ed region))
    ((region-linewise-p region)
     (delete-lines ed (region-start-line region) (region-end-line region)))
    (t
     (buffer-replace (editor-buffer ed) (region-start region) (region-end region) "")
     (goto-offset ed (region-start region)))))

(defun yank-region (ed region register kind)
  (register-store ed register (region-text (editor-buffer ed) region)
                  (region-linewise-p region) :kind kind :block (region-block-p region)))

(defoperator delete ("d") (ed region register)
  "Delete the text a motion or text object covers, into a register.
dd deletes lines. Without a named register a line or more goes to \"1, pushing
\"1-\"8 down, and less than a line to \"-."
  (let ((n (1+ (- (region-end-line region) (region-start-line region)))))
    (yank-region ed region register :delete)
    (delete-region ed region)
    (when (region-linewise-p region) (report-lines ed n "fewer"))))

(defoperator change ("c") (ed region register)
  "Delete the text a motion or text object covers and insert in its place.
cc changes whole lines, keeping the indentation with 'autoindent'. cw changes
to the end of the word, like ce."
  (when (region-block-p region)
    (return-from change (change-block ed region register)))
  (let ((b (editor-buffer ed)))
    (yank-region ed region register :delete)
    (setf (editor-mode ed) :insert)
    (if (region-linewise-p region)
        (let* ((l1 (region-start-line region))
               (indent (if (option :autoindent) (leading-whitespace (line-text b l1)) "")))
          (buffer-replace b (line-start b l1) (line-end b (region-end-line region)) indent)
          (setf (cursor-line ed) l1 (cursor-col ed) (length indent)))
        (progn
          (buffer-replace b (region-start region) (region-end region) "")
          (multiple-value-bind (l c) (offset-pos b (region-start region))
            (setf (cursor-line ed) l (cursor-col ed) c))))
    (run-insert ed)))

(defoperator yank ("y") (ed region register)
  "Copy the text a motion or text object covers into a register; yy copies lines.
Without a named register it goes to \"0."
  (let ((b (editor-buffer ed)))
    (yank-region ed region register :yank)
    (cond
      ((region-block-p region)
       (let ((top (first (block-spans b region))))
         (set-cursor ed (first top) (second top))))
      ((region-linewise-p region)
          (when (< (region-start-line region) (cursor-line ed))
            (set-cursor ed (region-start-line region) (cursor-col ed)))
          (report-lines ed (1+ (- (region-end-line region) (region-start-line region))) "yanked"))
      ((< (region-start region) (cursor-offset ed))
       (goto-offset ed (region-start region))))
    b))

(defun shift-lines (ed l1 l2 amount)
  "Shift lines L1..L2 by AMOUNT shiftwidths (negative shifts left)."
  (let ((b (editor-buffer ed))
        (sw (option :shiftwidth)))
    (loop for l from l1 to l2
          for s = (line-text b l)
          unless (zerop (length s))
            do (let* ((w (indent-width s))
                      (new (if (plusp amount)
                               (+ w (* sw amount))
                               (max 0 (- w (* sw (- amount)))))))
                 (buffer-replace b (line-start b l) (line-end b l) (reindent s new))))
    (goto-line-first-nonblank ed l1)
    (report-lines ed (1+ (- l2 l1)) (if (plusp amount) ">ed 1 time" "<ed 1 time"))))

(defoperator shift-right (">") (ed region register)
  "Shift lines right by 'shiftwidth'; >> shifts the line, 3>> three lines."
  (shift-lines ed (region-start-line region) (region-end-line region) 1))

(defoperator shift-left ("<") (ed region register)
  "Shift lines left by 'shiftwidth'; << shifts the line."
  (shift-lines ed (region-start-line region) (region-end-line region) -1))

(defun transform-region (ed region fn)
  (when (region-block-p region)
    (return-from transform-region (transform-block ed region fn)))
  (let* ((b (editor-buffer ed))
         (text (region-text b region))
         (new (map 'string fn text)))
    (unless (string= text new)
      (buffer-replace b (region-start region) (region-end region) new))
    (if (region-linewise-p region)
        (set-cursor ed (region-start-line region) (cursor-col ed))
        (goto-offset ed (region-start region)))))

(defun toggle-case (ch)
  (cond ((upper-case-p ch) (char-downcase ch))
        ((lower-case-p ch) (char-upcase ch))
        (t ch)))

(defoperator toggle-case ("g~") (ed region register)
  "Change upper case to lower and lower to upper; g~~ does the line."
  (transform-region ed region #'toggle-case))

(defoperator downcase ("gu") (ed region register)
  "Make the text lower case; guu does the line."
  (transform-region ed region #'char-downcase))

(defoperator upcase ("gU") (ed region register)
  "Make the text upper case; gUU does the line."
  (transform-region ed region #'char-upcase))

(defoperator filter ("!") (ed region register)
  "Replace lines with what a shell command makes of them: !}sort sorts the paragraph.
The command is read on the command line; !! filters the current line."
  (let* ((l1 (region-start-line region))
         (l2 (region-end-line region))
         (range (if (= l1 l2) "." (format nil ".,.+~D" (- l2 l1))))
         (command (read-cmdline ed (format nil ":~A!" range))))
    (filter-lines ed l1 l2 (expand-shell-command ed command))))

;;; Put

(defun put-register (ed name count after)
  (let ((r (register-get ed name)))
    (unless r (vi-error "Nothing in register ~A" (if name (key-name name) "\"")))
    (put-reg ed r count after)))

(defun put-reg (ed r count after)
  (when (reg-block r)
    (return-from put-reg (put-block ed r count after)))
  (let ((b (editor-buffer ed))
        (count (or count 1)))
    (if (reg-linewise r)
        (let* ((text (join-lines (loop repeat count collect (reg-text r))))
               (l (cursor-line ed)))
          (if after
              (progn (buffer-replace b (line-end b l) (line-end b l)
                                     (concatenate 'string (string #\Newline) text))
                     (goto-line-first-nonblank ed (1+ l)))
              (progn (buffer-replace b (line-start b l) (line-start b l)
                                     (concatenate 'string text (string #\Newline)))
                     (goto-line-first-nonblank ed l))))
        (let* ((text (repeat-string (reg-text r) count))
               (off (cursor-offset ed))
               (at (if (and after (< (cursor-col ed) (line-length b (cursor-line ed))))
                       (1+ off)
                       off)))
          (buffer-replace b at at text)
          (if (find #\Newline text)
              (goto-offset ed at)
              (goto-offset ed (max at (1- (+ at (length text))))))))))

;;; Join

(defun join-lines-at (ed line count &key (spaces t))
  "Join COUNT lines starting at LINE (at least two), vi style."
  (let* ((b (editor-buffer ed))
         (n (max 2 (or count 2)))
         (last (min (last-line b) (+ line (1- n)))))
    (when (= line last) (vi-error))
    (let ((col 0))
      (loop repeat (- last line) do
        (let* ((cur (line-text b line))
               (next (line-text b (1+ line)))
               (stripped (if spaces (string-left-trim '(#\Space #\Tab) next) next))
               (cur-trim (if spaces (string-right-trim '(#\Space #\Tab) cur) cur))
               (sep (cond ((not spaces) "")
                          ((zerop (length stripped)) "")
                          ((zerop (length cur-trim)) "")
                          ((char= (char stripped 0) #\)) "")
                          (t " ")))
               (joined (concatenate 'string cur-trim sep stripped)))
          (setf col (length cur-trim))
          (buffer-replace b (line-start b line) (line-end b (1+ line)) joined)))
      (set-cursor ed line col))))
