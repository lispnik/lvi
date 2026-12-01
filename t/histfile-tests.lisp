;;;; t/histfile-tests.lisp — the history file
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :histfile :in :lvi)
(in-suite :histfile)

(defun history-of (ed kind) (gethash kind (lvi::editor-history ed)))

(defun file-lines (path)
  (lvi::split-lines (string-right-trim '(#\Newline) (uiop:read-file-string path :external-format :utf-8))))

(test history-is-saved-and-read-back
  (with-swap-dir (dir)
    (let ((path (lvi::history-file-path)))
      (is (string= (namestring (merge-pathnames "history" dir)) path))
      (let ((ed (make-test-editor (lines "|one" "two"))))
        (lvi::load-history ed)
        (run-keys nil ":set nu<CR>/two<CR>?one<CR>:set nonu<CR>:set nu<CR>" :ed ed)
        (is-true (lvi::save-history ed))
        ;; Oldest first; a line typed twice is there once, where it was last typed.
        (is (equal '("/two" "?one" ":set nonu" ":set nu") (file-lines path)))
        ;; Only the user can read it.
        (is (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path)))))
        ;; Nothing new: nothing written.
        (is (null (lvi::save-history ed))))
      ;; A new editor has it, newest first, and Up on the : line finds it.
      (let ((ed (make-test-editor "|x")))
        (lvi::load-history ed)
        (is (equal '("set nu" "set nonu") (history-of ed #\:)))
        (is (equal '("two") (history-of ed #\/)))
        (is (equal '("one") (history-of ed #\?)))
        (run-keys nil ":<Up><Up><CR>" :ed ed)
        (is (null (lvi:option :number)))
        (reset-options)))))

(test sessions-add-to-what-the-file-holds
  (with-swap-dir (dir)
    (declare (ignorable dir))
    (let ((a (make-test-editor "|x")) (b (make-test-editor "|x")))
      (lvi::load-history a)
      (lvi::load-history b)
      (run-keys nil ":set ts=4<CR>" :ed a)
      (run-keys nil ":set sw=2<CR>" :ed b)
      (lvi::save-history a)
      (lvi::save-history b)
      (is (equal '(":set ts=4" ":set sw=2") (file-lines (lvi::history-file-path))))
      (reset-options))))

(test the-file-can-be-edited-and-the-option-limits-it
  (with-swap-dir (dir)
    (declare (ignorable dir))
    (let ((path (lvi::history-file-path)))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :external-format :utf-8)
        (format out ":first~%not history~%/héllo~%~%:second~%:third~%"))
      (let ((ed (make-test-editor "|x")))
        (lvi::load-history ed)
        (is (equal '("third" "second" "first") (history-of ed #\:)))
        (is (equal '("héllo") (history-of ed #\/))))
      ;; 'history' is how many of each kind are kept.
      (let ((ed (make-test-editor "|x")))
        (setf (lvi:option :history) 2)
        (lvi::load-history ed)
        (is (equal '("third" "second") (history-of ed #\:)))
        (run-keys nil ":set ic<CR>" :ed ed)
        (is (= 2 (length (history-of ed #\:))))
        (lvi::save-history ed)
        (is (equal '("/héllo" ":third" ":set ic") (file-lines path)))
        ;; 0 leaves the file alone.
        (setf (lvi:option :history) 0)
        (run-keys nil ":set noic<CR>" :ed ed)
        (is (null (lvi::save-history ed)))
        (is (equal '("/héllo" ":third" ":set ic") (file-lines path))))
      (reset-options))))

(test an-editor-that-read-no-history-writes-none
  (with-swap-dir (dir)
    (declare (ignorable dir))
    (let ((ed (run-keys "|x" ":set nu<CR>")))
      (is (null (lvi::save-history ed)))
      (is (null (probe-file (lvi::history-file-path))))
      (reset-options))))

(test the-history-window-can-be-written
  (with-swap-dir (dir)
    (declare (ignorable dir))
    (let ((path (lvi::history-file-path))
          (ed (make-test-editor "|x")))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :external-format :utf-8)
        (format out ":first~%/a search~%:second~%:third~%"))
      (lvi::load-history ed)
      ;; Forget one line and change another, then write.
      (run-keys nil "q:ggdd2GAchanged<Esc>:w<CR>" :ed ed)
      (is (search "The history is now these 2 lines" (lvi::editor-message ed)))
      (is (equal '("thirdchanged" "second") (history-of ed #\:)))
      ;; The other kinds are as they were, in the file as well.
      (is (equal '("a search") (history-of ed #\/)))
      (is (equal '("/a search" ":second" ":thirdchanged") (file-lines path)))
      ;; The window is still open. Closing it and leaving brings back nothing
      ;; that was deleted: only the :q typed since is added.
      (is (lvi::history-buffer-p (lvi:editor-buffer ed)))
      (run-keys nil ":q<CR>" :ed ed)
      (lvi::save-history ed)
      (is (equal '("/a search" ":second" ":thirdchanged" ":q") (file-lines path)))
      ;; Searches are edited the same way.
      (run-keys nil "q/ggdd:w<CR>:q<CR>" :ed ed)
      (is (null (history-of ed #\/)))
      (is (equal '(":second" ":thirdchanged" ":q") (file-lines path)))
      ;; :wq is :w and then :q, and ZZ writes what was changed.
      (run-keys nil "q:ggdd:wq<CR>" :ed ed)
      (is (not (lvi::history-buffer-p (lvi:editor-buffer ed))))
      (is (equal '(":thirdchanged" ":w" ":q") (file-lines path)))
      (run-keys nil "q:ggddZZ" :ed ed)
      (is (not (lvi::history-buffer-p (lvi:editor-buffer ed))))
      (is (equal '(":w" ":q") (file-lines path)))))
  ;; The line being typed when the window was opened is not history.
  (with-swap-dir (dir)
    (declare (ignorable dir))
    (let ((ed (make-test-editor "|x")))
      (lvi::load-history ed)
      (run-keys nil ":set nu<CR>:set nonu<CR>:half typed<C-f>:w<CR>:q<CR>" :ed ed)
      (is (equal '("q" "set nonu" "set nu") (history-of ed #\:)))
      (is (equal '(":set nu" ":set nonu") (file-lines (lvi::history-file-path))))
      (reset-options)))
  ;; With no history file, only what the editor remembers changes.
  (let ((ed (run-keys "|x" ":set nu<CR>:set nonu<CR>q:ggdd:w<CR>:q<CR>")))
    (is (equal '("q" "set nonu") (history-of ed #\:)))
    (reset-options)))
