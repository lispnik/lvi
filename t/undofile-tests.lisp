;;;; t/undofile-tests.lisp — undo history kept across sessions
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :undofile :in :lvi)
(in-suite :undofile)

(defmacro with-undo-dir ((dir) &body body)
  `(with-swap-dir (,dir)
     (let ((lvi::*undo-directory* (namestring (merge-pathnames "undo/" ,dir)))
           (lvi::*undo-files-swept* nil))
       ,@body)))

(defun undo-files (dir)
  (mapcar #'file-namestring (directory (merge-pathnames "undo/*.*" dir))))

(defun session (path keys)
  "A new editor that opens PATH and types KEYS."
  (let ((ed (make-test-editor "|")))
    (run-keys nil (format nil ":e ~A<CR>~A" path keys) :ed ed)
    ed))

(defun text-of (ed) (lvi:buffer-string (lvi:editor-buffer ed)))

(test undo-history-survives-the-session
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir)))
          (original (format nil "one~%twö~%three~%four~%")))
      (write-octets path (octets original))
      (let ((ed (session path "xjddGOtop<Esc>:w<CR>")))
        (is (string= (format nil "ne~%three~%top~%four") (text-of ed)))
        (is (= 1 (length (undo-files dir)))))
      (let* ((ed (session path ""))
             (b (lvi:editor-buffer ed)))
        (is (string= (format nil "ne~%three~%top~%four") (text-of ed)))
        (is (not (lvi::buffer-modified-p b)))
        (is (= 3 (length (lvi::buffer-undo-list b))))
        (run-keys nil "u" :ed ed)
        (is (string= (format nil "ne~%three~%four") (text-of ed)))
        (is (lvi::buffer-modified-p b))
        (is (= 2 (lvi::cursor-line ed)) "the cursor goes where the change was")
        (run-keys nil "u" :ed ed)
        (is (string= (format nil "ne~%twö~%three~%four") (text-of ed)))
        (is (= 1 (lvi::cursor-line ed)))
        (run-keys nil "u" :ed ed)
        (is (string= (format nil "one~%twö~%three~%four") (text-of ed)))
        (run-keys nil "u" :ed ed)
        (is (string= "Already at oldest change" (message ed)))
        ;; And forward again, to exactly what is in the file.
        (run-keys nil "<C-r><C-r><C-r>" :ed ed)
        (is (string= (format nil "ne~%three~%top~%four") (text-of ed)))
        (is (not (lvi::buffer-modified-p b)))
        (is (lvi::rope-valid-p (lvi::buffer-text b)))))))

(test redo-steps-are-saved-too
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (write-octets path (octets (format nil "abcdef~%")))
      (session path "xxxuu:w<CR>")
      (let ((ed (session path "")))
        (is (string= "bcdef" (text-of ed)))
        (run-keys nil "<C-r>" :ed ed)
        (is (string= "cdef" (text-of ed)))
        (run-keys nil "<C-r>" :ed ed)
        (is (string= "def" (text-of ed)))
        (run-keys nil "uuu" :ed ed)
        (is (string= "abcdef" (text-of ed)))))))

(test history-grows-over-several-sessions
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (write-octets path (octets (format nil "abcdef~%")))
      (session path "x:w<CR>")
      (session path "x:w<CR>")
      (session path ":s/d/D/<CR>:w<CR>")
      (let ((ed (session path "")))
        (is (string= "cDef" (text-of ed)))
        (run-keys nil "uuu" :ed ed)
        (is (string= "abcdef" (text-of ed)))))))

(test a-change-to-every-line-is-undone
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir)))
          (text (format nil "~{line ~D~%~}" (loop for i below 3000 collect i))))
      (write-octets path (octets text))
      (session path ":%s/line/LINE/<CR>:1500<CR>dd:w<CR>")
      (let ((ed (session path "uu")))
        (is (string= text (format nil "~A~%" (text-of ed))))
        (run-keys nil "<C-r>" :ed ed)
        (is (string= "LINE 2999" (lvi::line-text (lvi:editor-buffer ed) 2999)))))))

(test a-file-changed-elsewhere-has-no-history
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (write-octets path (octets (format nil "abcdef~%")))
      (session path "x:w<CR>")
      (write-octets path (octets (format nil "bcdeX~%")))
      (let ((ed (session path "u")))
        (is (string= "Already at oldest change" (message ed)))
        (is (string= "bcdeX" (text-of ed)))))))

(test a-damaged-undo-file-is-ignored
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (write-octets path (octets (format nil "abcdef~%ghi~%")))
      (session path "xjx:w<CR>")
      (let* ((undo (first (directory (merge-pathnames "undo/*.*" dir))))
             (octets (read-octets undo)))
        (flet ((attempt (damaged)
                 (write-octets undo damaged)
                 (let ((ed (session path "u")))
                   (list (message ed) (text-of ed)))))
          ;; Cut short, a step that reaches past the end of the text, and not an undo file.
          (dolist (damaged (list (subseq octets 0 (- (length octets) 3))
                                 (lvi::encode-string
                                  (cl-ppcre:regex-replace "(?m)^U (\\d+) (\\d+) l 0 0 \\d+"
                                                          (lvi::decode-text octets)
                                                          "U \\1 \\2 l 0 0 99999"))
                                 (octets "hello")))
            (is (equal (list "Already at oldest change" (format nil "bcdef~%hi"))
                       (attempt damaged)))))))))

(test no-undo-file-when-the-option-is-off
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (write-octets path (octets (format nil "abcdef~%")))
      (session path ":set noundofile<CR>x:w<CR>")
      (is (null (undo-files dir)))
      ;; Written with nothing to undo, a file's old history is removed.
      (session path "x:w<CR>")
      (is (= 1 (length (undo-files dir))))
      (let ((ed (make-test-editor "|")))
        (run-keys nil (format nil ":set undolevels=1<CR>:e ~A<CR>" path) :ed ed)
        (setf (lvi::buffer-undo-list (lvi:editor-buffer ed)) '())
        (run-keys nil ":w!<CR>" :ed ed))
      (is (null (undo-files dir))))))

(test line-endings-of-a-step-are-kept
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir)))
          (crlf (format nil "a~C~%b~C~%" #\Return #\Return)))
      (write-octets path (octets crlf))
      (session path "x:w<CR>")
      (let ((ed (session path "u:w<CR>")))
        (is (eq :crlf (lvi::buffer-line-ending (lvi:editor-buffer ed))))
        (is (equalp (octets crlf) (read-octets path)))))))

(test old-undo-files-are-swept
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir)))
          (old (namestring (merge-pathnames "undo/%gone%file.undo" dir))))
      (write-octets path (octets (format nil "abcdef~%")))
      (ensure-directories-exist old)
      (write-octets old (octets "x"))
      (sb-posix:utime old 1000 1000)
      (session path "x:w<CR>")
      (is (not (probe-file old)))
      (is (= 1 (length (undo-files dir)))))))

(test hex-view-writes-keep-no-history
  (with-undo-dir (dir)
    (let ((path (namestring (merge-pathnames "f.txt" dir))))
      (write-octets path (octets (format nil "abcdef~%")))
      (session path "x:w<CR>")
      (is (= 1 (length (undo-files dir))))
      (session path ":hex<CR>x:w<CR>")
      (is (null (undo-files dir))))))
