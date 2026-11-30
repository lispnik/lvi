;;;; t/logview-tests.lisp — :follow and :filter
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :logview :in :lvi)
(in-suite :logview)

(defun append-octets (path string)
  (with-open-file (out path :direction :output :if-exists :append :element-type '(unsigned-byte 8))
    (write-sequence (octets string) out)))

(defun poll (ed)
  (let ((lvi:*editor* ed)) (lvi::follow-poll ed)))

(defmacro with-log ((ed path initial) &body body)
  `(with-temp-dir (dir)
     (let ((,path (namestring (merge-pathnames "app.log" dir)))
           (,ed (make-test-editor "|")))
       (write-octets ,path (octets ,initial))
       (run-keys nil (format nil ":e ~A<CR>" ,path) :ed ,ed)
       ,@body)))

(test follow-appends-whole-lines
  (with-log (ed path (format nil "one~%two~%"))
    (run-keys nil ":follow<CR>" :ed ed)
    (is (search "Following" (message ed)))
    (is (= 1 (lvi::cursor-line ed)))
    (is (not (poll ed)))
    (append-octets path (format nil "three~%fo"))
    (is-true (poll ed))
    (is (string= (nl "one" "two" "three") (text-of ed)))
    ;; The cursor was on the last line and stays on it; nothing counts as a change.
    (is (= 2 (lvi::cursor-line ed)))
    (is (not (lvi::buffer-modified-p (lvi:editor-buffer ed))))
    ;; The line that was half written arrives whole.
    (append-octets path (format nil "ur~%"))
    (is-true (poll ed))
    (is (string= (nl "one" "two" "three" "four") (text-of ed)))
    (is (not (poll ed)))))

(test follow-leaves-a-cursor-that-is-not-at-the-end
  (with-log (ed path (format nil "one~%two~%"))
    (run-keys nil ":follow<CR>gg" :ed ed)
    (append-octets path (format nil "three~%"))
    (poll ed)
    (is (= 0 (lvi::cursor-line ed)))
    (is (= 3 (lvi::line-count (lvi:editor-buffer ed))))))

(test follow-a-file-that-starts-empty-or-is-cut-short
  (with-log (ed path "")
    (run-keys nil ":follow<CR>" :ed ed)
    (append-octets path (format nil "a~%b~%"))
    (poll ed)
    (is (string= (nl "a" "b") (text-of ed)))
    ;; Rotated: the name is given to a new file.
    (rename-file path (concatenate 'string path ".1"))
    (write-octets path (octets (format nil "new~%")))
    (poll ed)
    (is (string= "new" (text-of ed)))
    (append-octets path (format nil "more~%"))
    (poll ed)
    (is (string= (nl "new" "more") (text-of ed)))
    ;; Cut short in place.
    (write-octets path (octets (format nil "x~%")))
    (poll ed)
    (is (string= "x" (text-of ed)))))

(test follow-stops
  (with-log (ed path (format nil "one~%"))
    (run-keys nil ":follow<CR>:follow!<CR>" :ed ed)
    (is (search "No longer following" (message ed)))
    (append-octets path (format nil "two~%"))
    (is (not (poll ed)))
    (is (string= "one" (text-of ed)))
    ;; A change to the buffer stops it too.
    (run-keys nil ":follow<CR>" :ed ed)
    (is (string= (nl "one" "two") (text-of ed)))
    (run-keys nil "x" :ed ed)
    (append-octets path (format nil "three~%"))
    (poll ed)
    (is (search "the buffer was changed" (message ed)))
    (is (string= (nl "one" "wo") (text-of ed)))
    (run-keys nil ":follow<CR>" :ed ed)
    (is (search "No write since last change" (message ed)))))

;;; The filter window

(defun source-text (ed)
  (lvi:buffer-string (lvi::fview-source (lvi::filter-view (lvi:editor-buffer ed)))))

(defparameter *log* (nl "INFO start" "ERROR disk" "INFO tick" "ERROR net" "INFO stop"))

(defun filtered (&optional (keys ""))
  (run-keys (concatenate 'string "|" *log*) (concatenate 'string ":filter /ERROR/<CR>" keys)))

(test filter-shows-matching-lines
  (let ((ed (filtered)))
    (is (string= (nl "ERROR disk" "ERROR net") (text-of ed)))
    (is (= 2 (lvi::window-count ed)))
    (is (search "2 lines" (message ed)))
    (is (search "[Filter]" (lvi::buffer-display-name (lvi:editor-buffer ed)))))
  (let ((ed (run-keys (concatenate 'string "|" *log*) ":filter! /INFO/<CR>")))
    (is (string= (nl "ERROR disk" "ERROR net") (text-of ed))))
  (let ((ed (run-keys (concatenate 'string "|" *log*) ":filter tick<CR>")))
    (is (string= "INFO tick" (text-of ed))))
  (let ((ed (run-keys (concatenate 'string "|" *log*) ":filter /nothing/<CR>")))
    (is (string= "" (text-of ed)))
    (is (search "0 lines" (message ed)))))

(test filter-edits-change-the-file
  (let ((ed (filtered "jcwWARN<Esc>")))
    (is (string= (nl "ERROR disk" "WARN net") (text-of ed)))
    (is (string= (nl "INFO start" "ERROR disk" "INFO tick" "WARN net" "INFO stop") (source-text ed)))
    ;; Typing at the start of a line, and at its end.
    (run-keys nil "ggI> <Esc>A!<Esc>" :ed ed)
    (is (string= (nl "INFO start" "> ERROR disk!" "INFO tick" "WARN net" "INFO stop") (source-text ed)))))

(test filter-deletes-and-adds-lines
  (let ((ed (filtered "dd")))
    (is (string= "ERROR net" (text-of ed)))
    (is (string= (nl "INFO start" "INFO tick" "ERROR net" "INFO stop") (source-text ed))))
  ;; A line opened below goes below that line of the file; one above, above it.
  (let ((ed (filtered "onote<Esc>")))
    (is (string= (nl "INFO start" "ERROR disk" "note" "INFO tick" "ERROR net" "INFO stop") (source-text ed))))
  (let ((ed (filtered "Ofirst<Esc>")))
    (is (string= (nl "INFO start" "first" "ERROR disk" "INFO tick" "ERROR net" "INFO stop") (source-text ed)))
    ;; And the lines still line up.
    (run-keys nil "GA.<Esc>" :ed ed)
    (is (string= (nl "INFO start" "first" "ERROR disk" "INFO tick" "ERROR net." "INFO stop") (source-text ed))))
  (let ((ed (filtered "J")))
    (is (string= "ERROR disk ERROR net" (text-of ed)))
    (is (string= (nl "INFO start" "ERROR disk ERROR net" "INFO tick" "INFO stop") (source-text ed))))
  (let ((ed (filtered "dGp")))
    (is (string= (nl "INFO start" "INFO tick" "INFO stop") (source-text ed)))))

(test filter-substitute-over-all-lines
  (let ((ed (filtered ":%s/ERROR/E/<CR>")))
    (is (string= (nl "INFO start" "E disk" "INFO tick" "E net" "INFO stop") (source-text ed)))))

(test filter-undo-is-the-files-undo
  (let ((ed (filtered "A!<Esc>")))
    (is (string= (nl "INFO start" "ERROR disk!" "INFO tick" "ERROR net" "INFO stop") (source-text ed)))
    (run-keys nil "u" :ed ed)
    (is (string= *log* (source-text ed)))
    (is (string= (nl "ERROR disk" "ERROR net") (text-of ed)))
    (run-keys nil "<C-r>" :ed ed)
    (is (string= (nl "ERROR disk!" "ERROR net") (text-of ed)))
    (run-keys nil "uu" :ed ed)
    (is (string= "Already at oldest change" (message ed)))
    ;; In the file's window it is one step.
    (run-keys nil "A?<Esc><C-w>j" :ed ed)
    (is (eq :file (lvi::buffer-kind (lvi:editor-buffer ed))))
    (run-keys nil "u" :ed ed)
    (is (string= *log* (text-of ed)))))

(test a-line-that-stops-matching-stays-until-the-file-is-filtered-again
  (let ((ed (filtered "cwWARN<Esc>")))
    (is (string= (nl "WARN disk" "ERROR net") (text-of ed)))
    (run-keys nil ":filter /ERROR/<CR>" :ed ed)
    (is (string= "ERROR net" (text-of ed)))
    (is (= 2 (lvi::window-count ed)))))

(test match-filter-lines
  (flet ((m (old new)
           (multiple-value-bind (claimed deleted)
               (lvi::match-filter-lines (coerce old 'vector) (coerce new 'vector))
             (list (coerce claimed 'list) deleted))))
    (is (equal '((0 1 2) ()) (m '("a" "b" "c") '("a" "b" "c"))))
    (is (equal '((0 1 2) ()) (m '("a" "b" "c") '("a" "B" "c"))))
    (is (equal '((0 2) (1)) (m '("a" "b" "c") '("a" "c"))))
    (is (equal '((0 nil 1) ()) (m '("a" "b") '("a" "x" "b"))))
    (is (equal '((0) (1)) (m '("a" "b") '("a b"))))
    (is (equal '((0 1 nil) ()) (m '("a" "b") '("A" "B" "C"))))))

(test filter-enter-goes-to-the-file-line
  (let ((ed (filtered "j<CR>")))
    (is (eq :file (lvi::buffer-kind (lvi:editor-buffer ed))))
    (is (= 3 (lvi::cursor-line ed)))))

(test filter-follows-changes-made-in-the-file
  (let ((ed (filtered "<C-w>jggOERROR early<Esc><C-w>k")))
    (is (eq :view (lvi::buffer-kind (lvi:editor-buffer ed))))
    ;; Seen once a command is given in the filter window.
    (run-keys nil "l" :ed ed)
    (is (string= (nl "ERROR early" "ERROR disk" "ERROR net") (text-of ed)))
    (run-keys nil "GA!<Esc>" :ed ed)
    (is (string= (nl "ERROR early" "INFO start" "ERROR disk" "INFO tick" "ERROR net!" "INFO stop")
                 (source-text ed)))))

(test filter-of-a-followed-file-grows
  (with-log (ed path (format nil "INFO a~%ERROR b~%"))
    (run-keys nil ":follow<CR>:filter /ERROR/<CR>" :ed ed)
    (is (string= "ERROR b" (text-of ed)))
    (append-octets path (format nil "INFO c~%ERROR d~%ERROR e~%"))
    (poll ed)
    (is (string= (nl "ERROR b" "ERROR d" "ERROR e") (text-of ed)))
    (is (= 2 (lvi::cursor-line ed)))
    ;; The new lines are tied to the file's like the others.
    (run-keys nil "<CR>" :ed ed)
    (is (= 4 (lvi::cursor-line ed)))
    (is (string= "ERROR e" (lvi::current-line-text ed)))))
