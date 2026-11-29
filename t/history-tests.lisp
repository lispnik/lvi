;;;; t/history-tests.lisp — the history window
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :history :in :lvi)
(in-suite :history)

(defun history-p (ed) (lvi::history-buffer-p (lvi:editor-buffer ed)))

(test open-edit-and-run
  (let ((ed (make-test-editor (nl "|one" "two" "three") :rows 24 :cols 40)))
    (run-keys nil ":s/one/ONE/<CR>:2<CR>" :ed ed)
    (run-keys nil "q:" :ed ed)
    (is (history-p ed))
    (is (= 2 (win-count ed)))
    ;; Oldest first, then an empty line to type on; the cursor starts there.
    (is (string= (nl "s/one/ONE/" "2" "") (buf-text ed)))
    (is (= 2 (lvi:cursor-line ed)))
    ;; Eight rows for the history window, the rest for the file.
    (is (equal '((0 0 8 40) (8 0 15 40)) (geometry ed)))
    (is (search "[History]" (nth 7 (screen-rows ed))))
    ;; Edit an old command with vi commands and run it with Enter.
    (run-keys nil "ggfocwtwo<Esc>fOcwTWO<Esc><CR>" :ed ed)
    (is (not (history-p ed)))
    (is (= 1 (win-count ed)))
    (is (null (lvi::editor-layout ed)))
    (is (string= (nl "ONE" "TWO" "three") (buf-text ed)))
    ;; What ran joins the history; the edit did not change the old entry.
    (is (equal '("s/two/TWO/" "2" "s/one/ONE/") (gethash #\: (lvi::editor-history ed))))))

(test cedit-key-carries-the-line
  (let ((ed (make-test-editor (nl "|one" "two" "three"))))
    (run-keys nil ":3<C-f>" :ed ed)
    (is (history-p ed))
    (is (string= "3" (buf-text ed)))
    (is (null (lvi::editor-cmdline ed)))
    (run-keys nil "r2<CR>" :ed ed)
    (is (not (history-p ed)))
    (is (= 1 (lvi:cursor-line ed)))
    ;; With cedit empty the key is nothing special.
    (run-keys nil ":set cedit=<CR>:1<C-f><Esc>" :ed ed)
    (is (not (history-p ed)))
    (is (= 1 (win-count ed)))))

(test quit-closes-without-running
  (let ((ed (make-test-editor (nl "|one" "two"))))
    (run-keys nil ":2<CR>gg" :ed ed)
    (run-keys nil "q:ggccs/one/X/<Esc>:q<CR>" :ed ed)
    (is (not (history-p ed)))
    (is (= 1 (win-count ed)))
    (is (string= (nl "one" "two") (buf-text ed)))
    (is (equal '("q" "2") (gethash #\: (lvi::editor-history ed))))
    ;; An empty line runs nothing either.
    (run-keys nil "q:<CR>" :ed ed)
    (is (= 1 (win-count ed)))
    (is (string= (nl "one" "two") (buf-text ed)))
    ;; The modified history buffer never blocks quitting.
    (run-keys nil "q:ccjunk<Esc>:only<CR>" :ed ed)
    (is (history-p ed))
    (is (not (eq :stayed (catch 'lvi::quit-editor
                    (let ((lvi:*editor* ed)) (lvi::execute-ex-line ed "q"))
                    :stayed))))))

(test search-history
  (let ((ed (make-test-editor (nl "|alpha" "beta" "gamma" "beta again"))))
    (run-keys nil "/beta<CR>gg" :ed ed)
    (run-keys nil "q/" :ed ed)
    (is (string= (nl "beta" "") (buf-text ed)))
    (run-keys nil "ccgam<Esc><CR>" :ed ed)
    (is (not (history-p ed)))
    (is (= 2 (lvi:cursor-line ed)))
    (is (equal '("gam" "beta") (gethash #\/ (lvi::editor-history ed))))
    ;; q? searches backward; :history / is the ex spelling.
    (run-keys nil "?alpha<CR>G" :ed ed)
    (run-keys nil "q?ccbeta<Esc><CR>" :ed ed)
    (is (= 1 (lvi:cursor-line ed)))
    (run-keys nil ":history /<CR>" :ed ed)
    (is (history-p ed))
    (is (string= (nl "beta" "gam" "") (buf-text ed)))))

(test returns-to-the-window-it-came-from
  (let ((ed (make-test-editor (nl "|one" "two" "three") :rows 30 :cols 40)))
    (run-keys nil ":split<CR>:split<CR><C-w>j" :ed ed)
    (let ((origin (lvi::editor-current-win ed)))
      (run-keys nil "q:" :ed ed)
      (is (= 4 (win-count ed)))
      (run-keys nil "cc3<Esc><CR>" :ed ed)
      (is (= 3 (win-count ed)))
      (is (eq origin (lvi::editor-current-win ed)))
      (is (= 2 (lvi:cursor-line ed)))
      ;; The remaining windows share the space equally again.
      (is (equal '(10 10 9) (mapcar #'third (geometry ed)))))
    ;; No nesting, and q still records macros.
    (run-keys nil "q:q:" :ed ed)
    (is (search "Already in the history window" (message ed)))
    (run-keys nil ":q<CR>qaxq" :ed ed)
    (is (string= "x" (lvi::reg-text (gethash #\a (lvi::editor-registers ed)))))))

(test no-room-for-history-window
  (let ((ed (make-test-editor "|x" :rows 4 :cols 40)))
    (run-keys nil "q:" :ed ed)
    (is (search "Not enough room" (message ed)))
    (is (not (history-p ed)))
    (is (= 1 (win-count ed)))))
