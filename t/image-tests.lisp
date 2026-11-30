;;;; t/image-tests.lisp — what :saveimage remembers
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Writing an image needs a process of one thread, which the tests are not;
;;;; the real thing is tried against the built program.

(in-package #:lvi-tests)

(def-suite :image :in :lvi)
(in-suite :image)

(test image-remembers-mappings-and-abbreviations
  (let* ((ed (run-keys "|x" ":map Q dd<CR>:map! jj <lt>Esc><CR>:ab teh the<CR>"))
         (lvi::*saved-image* (lvi::image-description ed))
         (new (make-test-editor "|one two")))
    (is (zerop (hash-table-count (lvi::editor-normal-maps new))))
    (lvi::restore-saved-editor-state new)
    (is (= 1 (hash-table-count (lvi::editor-normal-maps new))))
    (is (= 1 (hash-table-count (lvi::editor-insert-maps new))))
    (run-keys nil "Q" :ed new)
    (is (string= "" (lvi:buffer-string (lvi:editor-buffer new))))
    (run-keys nil "iteh <Esc>" :ed new)
    (is (string= "the " (lvi:buffer-string (lvi:editor-buffer new))))
    ;; The image has its own copies: later mappings in the editor that saved are not in it.
    (run-keys nil ":map Z x<CR>" :ed ed)
    (is (= 1 (hash-table-count (getf lvi::*saved-image* :normal-maps))))))

(test init-is-read-again-only-when-it-changed
  (with-temp-dir (dir)
    (let ((init (namestring (merge-pathnames "init.lisp" dir))))
      (write-octets init (octets "(+ 1 2)"))
      (let ((stamp (lvi::file-stamp init)))
        (is (equal init (first stamp)))
        (is (= 7 (third stamp)))
        (is (equal stamp (lvi::file-stamp init)))
        (write-octets init (octets "(+ 1 2 3)"))
        (is (not (equal stamp (lvi::file-stamp init))))))
    (is (null (lvi::file-stamp (namestring (merge-pathnames "none.lisp" dir))))))
  (let ((lvi::*saved-image* nil))
    (is (not (lvi::saved-init-current-p)))))

(test saveimage-refuses
  (is (search "Usage" (message (run-keys "|x" ":saveimage<CR>"))))
  (with-temp-dir (dir)
    (let ((path (namestring (merge-pathnames "there" dir))))
      (write-octets path (octets "x"))
      (is (search "exists" (message (run-keys "|x" (format nil ":saveimage ~A<CR>" path))))))))
