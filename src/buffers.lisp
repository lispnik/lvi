;;;; buffers.lisp — commands for the buffer list and split windows
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Every file that has been opened stays loaded in the buffer list, with its
;;;; undo history, until :bdelete. A modified buffer may only leave its window
;;;; if it is shown in another one or 'hidden' is set (or with !).

(in-package #:lvi)

;;; Buffers

(defun buffer-list-line (ed b)
  (let ((current (eq b (editor-buffer ed)))
        (alt (editor-alternate-file ed)))
    (format nil "~3D ~C~C~C \"~A\"~40T line ~D"
            (buffer-number b)
            (cond (current #\%)
                  ((and alt (buffer-visits-p b alt)) #\#)
                  (t #\Space))
            (if (or current (buffer-in-other-window-p ed b)) #\a #\h)
            (if (buffer-modified-p b) #\+ #\Space)
            (buffer-display-name b)
            (1+ (if current (cursor-line ed) (or (first (buffer-saved-cursor b)) 0))))))

(defex "buffers" (:abbrev "buffers" :range :none) (ed inv)
  (show-lines ed (mapcar (lambda (b) (buffer-list-line ed b)) (file-buffers ed))))

(defex "ls" (:range :none) (ed inv)
  (show-lines ed (mapcar (lambda (b) (buffer-list-line ed b)) (file-buffers ed))))

(defex "files" (:range :none) (ed inv)
  (show-lines ed (mapcar (lambda (b) (buffer-list-line ed b)) (file-buffers ed))))

(defun find-buffer-by-argument (ed arg)
  "The buffer named by ARG: a buffer number, a file name, or part of one."
  (let ((buffers (file-buffers ed)))
    (if (every #'digit-char-p arg)
        (or (find (parse-integer arg) buffers :key #'buffer-number)
            (ex-error "No buffer ~A" arg))
        (or (find-if (lambda (b) (and (buffer-pathname b) (buffer-visits-p b arg))) buffers)
            (let ((matches (remove-if-not (lambda (b) (search arg (buffer-display-name b))) buffers)))
              (cond ((null matches) (ex-error "No buffer matches ~A" arg))
                    ((rest matches) (ex-error "More than one buffer matches ~A" arg))
                    (t (first matches))))))))

(defun step-buffer (ed inv delta)
  (let* ((buffers (file-buffers ed))
         (pos (or (position (editor-buffer ed) buffers) 0))
         (target (nth (mod (+ pos delta) (length buffers)) buffers)))
    (unless (eq target (editor-buffer ed))
      (check-can-abandon ed inv)
      (show-file-buffer ed target))))

(defex "buffer" (:abbrev "b" :range :none :bang t) (ed inv)
  (let ((arg (trim-blanks (exinv-args inv))))
    (if (string= arg "")
        (file-info-message ed)
        (let ((target (find-buffer-by-argument ed arg)))
          (unless (eq target (editor-buffer ed))
            (when (eq (buffer-kind (editor-buffer ed)) :file) (check-can-abandon ed inv))
            (show-file-buffer ed target))))))

(defex "bnext" (:abbrev "bn" :range :none :bang t) (ed inv) (step-buffer ed inv 1))
(defex "bprevious" (:abbrev "bp" :range :none :bang t) (ed inv) (step-buffer ed inv -1))
(defex "bNext" (:abbrev "bN" :range :none :bang t) (ed inv) (step-buffer ed inv -1))

(defun new-empty-buffer (ed)
  (register-buffer ed (make-buffer)))

(defex "bdelete" (:abbrev "bd" :range :none :bang t) (ed inv)
  (let* ((arg (trim-blanks (exinv-args inv)))
         (target (if (string= arg "") (editor-buffer ed) (find-buffer-by-argument ed arg))))
    (unless (eq (buffer-kind target) :file) (ex-error "Not a file buffer"))
    (when (and (buffer-modified-p target) (not (exinv-bang inv)))
      (ex-error "No write since last change for buffer ~D (add ! to override)" (buffer-number target)))
    ;; Windows showing it move to the buffer before it, or to a new empty one.
    (let* ((buffers (file-buffers ed))
           (pos (position target buffers))
           (others (remove target buffers))
           (replacement (if others
                            (nth (max 0 (min (1- (length others)) (1- (or pos 1)))) others)
                            (new-empty-buffer ed))))
      (replace-buffer-in-windows ed target replacement)
      (when (eq target (editor-buffer ed))
        (switch-to-buffer ed replacement)
        (setf (editor-alternate-buffer ed) nil))
      (discard-buffer-files target)
      (unregister-buffer ed target)
      (set-message ed "Buffer ~D deleted" (buffer-number target)))))

;;; Windows

(defun split-and-edit (ed inv dir &key new)
  "Split, then edit the file given, or with NEW start an empty buffer."
  (let ((name (file-arg ed (exinv-args inv))))
    (split-window ed dir)
    (handler-case
        (cond (name (edit-file ed name))
              (new (switch-to-buffer ed (new-empty-buffer ed))
                   (setf (editor-alternate-buffer ed) nil)))
      (vi-error (e)
        (close-window ed)
        (error e)))))

(defex "split" (:abbrev "sp" :range :none) (ed inv) (split-and-edit ed inv :stacked))
(defex "vsplit" (:abbrev "vs" :range :none) (ed inv) (split-and-edit ed inv :side))
(defex "new" (:range :none) (ed inv) (split-and-edit ed inv :stacked :new t))
(defex "vnew" (:abbrev "vne" :range :none) (ed inv) (split-and-edit ed inv :side :new t))

(defex "sbuffer" (:abbrev "sb" :range :none) (ed inv)
  (let ((target (find-buffer-by-argument ed (trim-blanks (exinv-args inv)))))
    (split-window ed :stacked)
    (show-file-buffer ed target)))

(defex "close" (:abbrev "clo" :range :none :bang t) (ed inv)
  (unless (rest (editor-windows ed)) (ex-error "Cannot close the last window"))
  (check-can-abandon ed inv)
  (close-window ed))

(defex "only" (:abbrev "on" :range :none :bang t) (ed inv)
  (only-window ed))

(defun cycle-window (ed delta &optional count)
  (let ((windows (editor-windows ed)))
    (when (rest windows)
      (select-window ed (if count
                            (or (nth (1- count) windows) (vi-error "No window ~D" count))
                            (nth (mod (+ (position (editor-current-win ed) windows) delta)
                                      (length windows))
                                 windows))))))

(defun move-window (ed direction count)
  (dotimes (i (or count 1))
    (let ((w (and (editor-layout ed) (window-in-direction ed direction))))
      (unless w (return))
      (select-window ed w))))

(defcommand window-split ("<C-w>s" "<C-w>S" "<C-w><C-s>") (:undo nil) (ed cmd)
  (split-window ed :stacked))
(defcommand window-vsplit ("<C-w>v" "<C-w><C-v>") (:undo nil) (ed cmd)
  (split-window ed :side))
(defcommand window-new ("<C-w>n" "<C-w><C-n>") (:undo nil) (ed cmd)
  (execute-ex-line ed "new" :record nil))
(defcommand window-close ("<C-w>c") (:undo nil) (ed cmd)
  (execute-ex-line ed "close" :record nil))
(defcommand window-quit ("<C-w>q" "<C-w><C-q>") (:undo nil) (ed cmd)
  (execute-ex-line ed "quit" :record nil))
(defcommand window-only ("<C-w>o" "<C-w><C-o>") (:undo nil) (ed cmd)
  (only-window ed))
(defcommand window-next ("<C-w>w" "<C-w><C-w>") (:undo nil) (ed cmd)
  (cycle-window ed 1 (cmd-count cmd)))
(defcommand window-previous ("<C-w>W" "<C-w>p" "<C-w><C-p>") (:undo nil) (ed cmd)
  (cycle-window ed -1))
(defcommand window-down ("<C-w>j" "<C-w><C-j>" "<C-w><Down>") (:undo nil) (ed cmd)
  (move-window ed :down (cmd-count cmd)))
(defcommand window-up ("<C-w>k" "<C-w><C-k>" "<C-w><Up>") (:undo nil) (ed cmd)
  (move-window ed :up (cmd-count cmd)))
(defcommand window-left ("<C-w>h" "<C-w><C-h>" "<C-w><Left>") (:undo nil) (ed cmd)
  (move-window ed :left (cmd-count cmd)))
(defcommand window-right ("<C-w>l" "<C-w><C-l>" "<C-w><Right>") (:undo nil) (ed cmd)
  (move-window ed :right (cmd-count cmd)))
(defcommand window-first ("<C-w>t" "<C-w><C-t>") (:undo nil) (ed cmd)
  (cycle-window ed 0 1))
(defcommand window-last ("<C-w>b" "<C-w><C-b>") (:undo nil) (ed cmd)
  (cycle-window ed 0 (window-count ed)))
