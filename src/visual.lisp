;;;; visual.lisp — characterwise and linewise visual mode
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defvar *visual-key* nil "The key that invoked the current visual command.")

(defun visual-bounds (ed)
  "Ordered selection: (values l1 c1 l2 c2)."
  (let ((sl (car (visual-start ed))) (sc (cdr (visual-start ed)))
        (cl (cursor-line ed)) (cc (cursor-col ed)))
    (if (or (< cl sl) (and (= cl sl) (< cc sc)))
        (values cl cc sl sc)
        (values sl sc cl cc))))

(defun visual-region (ed)
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (l1 c1 l2 c2) (visual-bounds ed)
      (case (visual-mode ed)
        (:line (make-line-region b l1 l2))
        (:block (block-visual-region ed))
        (t (make-char-region b (pos-offset b l1 c1)
                             (min (buffer-length b) (1+ (pos-offset b l2 c2)))))))))

(defun set-visual-marks (ed)
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (l1 c1 l2 c2) (visual-bounds ed)
      (when (eq (visual-mode ed) :line)
        (setf c1 0 c2 (max 0 (1- (line-length b l2)))))
      (set-mark b #\< (pos-offset b l1 c1))
      (set-mark b #\> (pos-offset b l2 c2)))))

(defun read-visual-command (ed)
  "Returns (values binding cmd)."
  (let* ((cmd (make-cmd))
         (k (read-prefix ed cmd (next-key ed))))
    (when (eql k +esc+) (return-from read-visual-command (values :exit cmd)))
    (setf *visual-key* k)
    (let ((b (lookup-binding ed k (list *visual-map* *textobj-map* *motion-map*))))
      (when (or (and (motion-p b) (motion-char-arg b))
                (and (visual-command-p b) (visual-command-char-arg b)))
        (setf (cmd-char cmd) (next-char ed)))
      (values b cmd))))

(defun run-visual (ed mode)
  (setf (visual-start ed) (cons (cursor-line ed) (cursor-col ed))
        (visual-mode ed) mode
        (editor-mode ed) :visual)
  (when (option :showmode) (setf (editor-message ed) nil))
  (unwind-protect
       (loop
         (multiple-value-bind (b cmd) (handler-case (read-visual-command ed)
                                        (vi-error (e)
                                          (when (vi-error-bell e) (ring-bell ed))
                                          (values nil nil)))
           (cond
             ((null b))
             ((eq b :exit) (set-visual-marks ed) (return))
             ((motion-p b)
              (handler-case (move-by-motion ed b (cmd-count cmd) (cmd-char cmd))
                (vi-error () (ring-bell ed))))
             ((textobj-p b)
              (handler-case
                  (let ((r (funcall (textobj-fn b) ed (cursor-line ed) (cursor-col ed) (cmd-count cmd)))
                        (buf (editor-buffer ed)))
                    (when (region-linewise-p r) (setf (visual-mode ed) :line))
                    (multiple-value-bind (sl sc) (offset-pos buf (region-start r))
                      (setf (visual-start ed) (cons sl sc)))
                    (goto-offset ed (max (region-start r) (1- (region-end r)))))
                (vi-error () (ring-bell ed))))
             ((visual-command-p b)
              (let ((region (visual-region ed)))
                (set-visual-marks ed)
                (let ((result (with-change-group (ed)
                                (funcall (visual-command-fn b) ed region cmd))))
                  (unless (eq result :stay) (return))))))))
    (setf (editor-mode ed) :normal
          (visual-mode ed) nil
          (visual-start ed) nil)
    (clamp-cursor ed)))

;;; Visual commands

(defun visual-linewise (ed region)
  (make-line-region (editor-buffer ed) (region-start-line region) (region-end-line region)))

(defmacro visual-operator (op-spec region-form)
  `(funcall (operator-fn (find-operator ,op-spec)) ed ,region-form (cmd-register cmd)))

(defvisual visual-delete ("d" "x" "<Del>") () (ed region cmd)
  "Delete the selection into a register."
  (visual-operator "d" region))

(defvisual visual-delete-lines ("D" "X") () (ed region cmd)
  "Delete the lines of the selection; in a block, from its left edge to the end of each line."
  (visual-operator "d" (if (region-block-p region)
                           (block-eol-region region)
                           (visual-linewise ed region))))

(defvisual visual-yank ("y") () (ed region cmd)
  "Copy the selection into a register."
  (visual-operator "y" region)
  (unless (region-block-p region)
    (goto-offset ed (region-start region))))

(defvisual visual-yank-lines ("Y") () (ed region cmd)
  "Copy the lines of the selection; in a block, from its left edge to the end of each line."
  (visual-operator "y" (if (region-block-p region)
                           (block-eol-region region)
                           (visual-linewise ed region))))

(defvisual visual-change ("c" "s") () (ed region cmd)
  "Delete the selection and insert in its place."
  (setf (visual-mode ed) nil)
  (visual-operator "c" region))

(defvisual visual-change-lines ("C" "S" "R") () (ed region cmd)
  "Change the lines of the selection; C in a block changes to the end of each line."
  (setf (visual-mode ed) nil)
  (visual-operator "c" (if (and (region-block-p region) (eql *visual-key* #\C))
                           (block-eol-region region)
                           (visual-linewise ed region))))

(defvisual visual-shift-right (">") () (ed region cmd)
  "Shift the selected lines right by 'shiftwidth', or by count times that."
  (shift-lines ed (region-start-line region) (region-end-line region) (or (cmd-count cmd) 1)))

(defvisual visual-shift-left ("<lt>") () (ed region cmd)
  "Shift the selected lines left by 'shiftwidth', or by count times that."
  (shift-lines ed (region-start-line region) (region-end-line region) (- (or (cmd-count cmd) 1))))

(defvisual visual-toggle-case ("~") () (ed region cmd)
  "Change upper case to lower and lower to upper in the selection."
  (visual-operator "g~" region))
(defvisual visual-downcase ("u") () (ed region cmd)
  "Make the selection lower case."
  (visual-operator "gu" region))
(defvisual visual-upcase ("U") () (ed region cmd)
  "Make the selection upper case."
  (visual-operator "gU" region))

(defvisual visual-join ("J") () (ed region cmd)
  "Join the selected lines into one, with one space between them."
  (join-lines-at ed (region-start-line region)
                 (max 2 (1+ (- (region-end-line region) (region-start-line region))))))

(defvisual visual-replace ("r") (:char-arg t) (ed region cmd)
  "Replace every character of the selection with the one typed next."
  (when (region-block-p region)
    (return-from visual-replace (replace-block ed region (cmd-char cmd))))
  (let* ((b (editor-buffer ed))
         (text (region-text b region))
         (new (map 'string (lambda (ch) (if (char= ch #\Newline) ch (cmd-char cmd))) text)))
    (buffer-replace b (region-start region) (region-end region) new)
    (goto-offset ed (region-start region))))

(defvisual visual-swap-ends ("o") () (ed region cmd)
  "Move the cursor to the other end of the selection."
  (let ((start (visual-start ed)))
    (setf (visual-start ed) (cons (cursor-line ed) (cursor-col ed)))
    (set-cursor ed (car start) (cdr start))
    :stay))

(defvisual visual-swap-corner ("O") () (ed region cmd)
  "In a block, move the cursor to the other corner on its line; otherwise like o."
  (if (eq (visual-mode ed) :block)
      ;; Other corner on the same line: swap screen columns.
      (let* ((b (editor-buffer ed))
             (sl (car (visual-start ed)))
             (sv (vcol-of (line-text b sl) (cdr (visual-start ed))))
             (cv (vcol-of (current-line-text ed) (cursor-col ed))))
        (setf (visual-start ed) (cons sl (col-at-vcol (line-text b sl) cv)))
        (set-cursor ed (cursor-line ed) (col-at-vcol (current-line-text ed) sv)))
      (let ((start (visual-start ed)))
        (setf (visual-start ed) (cons (cursor-line ed) (cursor-col ed)))
        (set-cursor ed (car start) (cdr start))))
  :stay)

(defvisual visual-char-mode ("v") () (ed region cmd)
  "Select by characters; from a selection of characters, leave visual mode."
  (if (eq (visual-mode ed) :char)
      nil
      (progn (setf (visual-mode ed) :char) :stay)))

(defvisual visual-line-mode ("V") () (ed region cmd)
  "Select by whole lines; from a selection of lines, leave visual mode."
  (if (eq (visual-mode ed) :line)
      nil
      (progn (setf (visual-mode ed) :line) :stay)))

(defvisual visual-block-mode ("<C-v>") () (ed region cmd)
  "Select a rectangle; from a rectangle, leave visual mode."
  (if (eq (visual-mode ed) :block)
      nil
      (progn (setf (visual-mode ed) :block) :stay)))

(defvisual visual-ex (":") () (ed region cmd)
  "Read an ex command that begins with the range of the selected lines: '<,'>."
  (setf (visual-mode ed) nil)
  (ex-prompt ed "'<,'>"))

(defvisual visual-filter ("!") () (ed region cmd)
  "Replace the selected lines with what a shell command makes of them."
  (setf (visual-mode ed) nil)
  (let ((command (read-cmdline ed ":'<,'>!")))
    (filter-lines ed (region-start-line region) (region-end-line region)
                  (expand-shell-command ed command))))

(defvisual visual-put ("p" "P") () (ed region cmd)
  "Replace the selection with a register's text; the text replaced goes to the unnamed register."
  (let ((r (register-get ed (cmd-register cmd)))
        (b (editor-buffer ed)))
    (unless r (vi-error "Nothing in register"))
    (when (region-block-p region)
      (let ((saved (copy-reg r)))
        (visual-operator "d" region)
        (put-reg ed saved (cmd-count cmd) nil)
        (return-from visual-put nil)))
    ;; The replaced text goes to the unnamed register, as in vim.
    (let ((saved (copy-reg r))
          (count (or (cmd-count cmd) 1)))
      (visual-operator "d" region)
      (cond
        ((region-linewise-p region)
         (let ((l1 (region-start-line region))
               (text (if (reg-linewise saved)
                         (join-lines (loop repeat count collect (reg-text saved)))
                         (repeat-string (reg-text saved) count))))
           (cond ((and (= (line-count b) 1) (zerop (buffer-length b)))
                  (buffer-replace b 0 0 text))
                 ((<= l1 (last-line b))
                  (buffer-replace b (line-start b l1) (line-start b l1)
                                  (concatenate 'string text (string #\Newline))))
                 (t (buffer-replace b (buffer-length b) (buffer-length b)
                                    (concatenate 'string (string #\Newline) text))))
           (goto-line-first-nonblank ed (min l1 (last-line b)))))
        ((reg-linewise saved)
         (let ((off (region-start region)))
           (buffer-replace b off off (concatenate 'string (string #\Newline)
                                                  (join-lines (loop repeat count collect (reg-text saved)))
                                                  (string #\Newline)))
           (goto-line-first-nonblank ed (1+ (offset-line b off)))))
        (t
         (let ((off (region-start region)))
           (buffer-replace b off off (repeat-string (reg-text saved) count))
           (goto-offset ed (max off (1- (+ off (* count (length (reg-text saved)))))))))))))
