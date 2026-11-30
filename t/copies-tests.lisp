;;;; t/copies-tests.lisp — private copies of a large file are deleted once nothing reads them
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :copies :in :lvi)
(in-suite :copies)

(defun base-files (dir)
  (remove-if-not (lambda (n) (search ".base" n)) (swap-files dir)))

(defun write-big-text (path &optional (lines 2000))
  (let ((original (octets (format nil "~{~A~%~}"
                                  (loop for i below lines
                                        collect (format nil "line ~D of the file, with an é in it" i))))))
    (write-octets path original)
    original))

(test changing-view-without-a-change-makes-no-copy
  (with-lazy-files (dir :chunk 4096)
    (let* ((path (namestring (merge-pathnames "big.txt" dir)))
           (original (write-big-text path))
           (ed (make-test-editor "|")))
      (hex-keys ed (format nil ":e ~A<CR>" path))
      (is (= 1 (length (base-files dir))))
      (hex-keys ed ":hex<CR>:nohex<CR>:hex<CR>:nohex<CR>:hex<CR>")
      (is (= 1 (length (base-files dir))))
      (is (equalp original (hex-bytes ed)))
      (lvi::discard-buffer-files (lvi:editor-buffer ed))
      (is (null (base-files dir))))))

(test copies-go-once-nothing-reads-them
  (with-lazy-files (dir :chunk 4096)
    (let* ((path (namestring (merge-pathnames "big.txt" dir)))
           (original (write-big-text path))
           (ed (make-test-editor "|")))
      (hex-keys ed (format nil ":e ~A<CR>:set undolevels=1<CR>" path))
      ;; Each round changes a byte in the hex view and comes back to text: a new copy each time.
      (dotimes (i 6)
        (hex-keys ed (format nil ":hex<CR>:~D<CR><Tab>rX:nohex<CR>" (* 10 (1+ i))))
        (is (not (lvi::hex-buffer-p (lvi:editor-buffer ed))))
        ;; The text, and the one step that can be undone, need two copies at most.
        (is (<= (length (base-files dir)) 2)
            "~D copies after round ~D" (length (base-files dir)) i))
      (let ((expected (copy-seq original)))
        (dotimes (i 6) (setf (aref expected (* 10 (1+ i))) (char-code #\X)))
        (hex-keys ed ":w<CR>")
        (is (equalp expected (read-octets path)))
        (is (<= (length (base-files dir)) 2))
        ;; The copies that are left still read correctly.
        (hex-keys ed ":hex<CR>")
        (is (equalp expected (hex-bytes ed))))
      (lvi::discard-buffer-files (lvi:editor-buffer ed))
      (is (null (base-files dir))))))

(test copies-that-undo-needs-are-kept
  (with-lazy-files (dir :chunk 4096)
    (let* ((path (namestring (merge-pathnames "big.txt" dir)))
           (original (write-big-text path))
           (ed (make-test-editor "|")))
      (hex-keys ed (format nil ":e ~A<CR>" path))
      (dotimes (i 4)
        (hex-keys ed (format nil ":hex<CR>:~D<CR><Tab>rX:nohex<CR>" (* 10 (1+ i)))))
      ;; Every step can still be undone, all the way back to the file as it was.
      (hex-keys ed ":hex<CR>uuuu")
      (is (equalp original (hex-bytes ed)))
      (is (not (lvi::buffer-modified-p (lvi:editor-buffer ed))))
      (hex-keys ed "<C-r><C-r><C-r><C-r>:nohex<CR>")
      (is (string= "line 0 of Xhe file, Xith an éXin it" (lvi::line-text (lvi:editor-buffer ed) 0)))
      (lvi::discard-buffer-files (lvi:editor-buffer ed)))))

(test a-swap-file-never-names-a-deleted-copy
  (with-lazy-files (dir :chunk 4096)
    (let* ((path (namestring (merge-pathnames "big.txt" dir)))
           (ed (make-test-editor "|")))
      (write-big-text path)
      (hex-keys ed (format nil ":e ~A<CR>:set undolevels=1<CR>" path))
      (dotimes (i 4)
        (hex-keys ed (format nil ":hex<CR>:~D<CR><Tab>rX:nohex<CR>" (* 10 (1+ i))))
        (is (lvi::write-swap ed)))
      (hex-keys ed ":hex<CR>:100<CR><Tab>rY:nohex<CR>")
      (let ((info (lvi::read-swap (lvi::editor-swap-path ed))))
        (is (getf info :sources))
        (dolist (source (getf info :sources))
          (is (probe-file (cdr source)) "~A is named by the swap file" (cdr source))))
      (lvi::discard-buffer-files (lvi:editor-buffer ed)))))

(test no-text-view-when-the-disk-is-nearly-full
  (with-lazy-files (dir :chunk 4096)
    (let* ((path (namestring (merge-pathnames "big.txt" dir)))
           (ed (make-test-editor "|")))
      (write-big-text path)
      (hex-keys ed (format nil ":e ~A<CR>:hex<CR><Tab>rX" path))
      (let ((lvi::*free-disk-bytes* 1000))
        (hex-keys ed ":nohex<CR>"))
      (is (search "No room for a text view" (message ed)))
      (is (lvi::hex-buffer-p (lvi:editor-buffer ed)))
      (is (= 1 (length (base-files dir))))
      ;; With room, it goes ahead.
      (hex-keys ed ":nohex<CR>")
      (is (not (lvi::hex-buffer-p (lvi:editor-buffer ed))))
      (is (string= "Xine 0 of the file, with an é in it" (lvi::line-text (lvi:editor-buffer ed) 0)))
      (lvi::discard-buffer-files (lvi:editor-buffer ed)))))

(test free-disk-space-is-found
  (let ((free (lvi::free-disk-bytes "/tmp")))
    (is (integerp free))
    (is (plusp free))))

(test discarding-an-old-swap-file
  (with-lazy-files (dir :chunk 4096)
    (let* ((path (namestring (merge-pathnames "big.txt" dir)))
           (ed (make-test-editor "|")))
      (write-big-text path)
      ;; An earlier session changed the file and died after writing its swap file.
      (hex-keys ed (format nil ":e ~A<CR>1000GccEDIT<Esc>" path))
      (is (lvi::write-swap ed))
      (is (= 1 (length (base-files dir))))
      (let ((ed2 (make-test-editor "|")))
        (hex-keys ed2 (format nil ":e ~A<CR>" path))
        (is (search ":discard deletes it" (message ed2)))
        (is (= 2 (length (base-files dir))))
        (hex-keys ed2 ":discard<CR>")
        (is (string= "1 swap file deleted" (message ed2)))
        (is (= 1 (length (base-files dir))) "the old session's copy went with its swap file")
        (is (null (remove-if (lambda (n) (search ".base" n)) (swap-files dir))))
        (is (string= "line 999 of the file, with an é in it" (lvi::line-text (lvi:editor-buffer ed2) 999)))
        (hex-keys ed2 ":discard<CR>")
        (is (search "No swap file from an earlier session" (message ed2)))
        (lvi::discard-buffer-files (lvi:editor-buffer ed2))
        (is (null (swap-files dir)))))))
