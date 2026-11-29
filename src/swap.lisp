;;;; swap.lisp — swap files for crash recovery
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A modified file buffer is written to $XDG_STATE_HOME/lvi/swap/ (default
;;;; ~/.local/state/lvi/swap/) after 200 changes or 4 seconds of idle time. The
;;;; name encodes the file's path (/ becomes %); if a swap file already exists
;;;; when a file is opened, the editor uses .swo, .swn, ... and reports it, so
;;;; :recover can restore the old one. Writing the buffer removes the swap file.

(in-package #:lvi)

(defvar *swap-directory* nil "Override the swap directory (tests).")
(defparameter +swap-changes+ 200)
(defparameter +swap-idle-seconds+ 4)
(defparameter +swap-chunk-chars+ 65536 "Characters encoded per write when saving a swap file.")

(defun swap-directory ()
  (or *swap-directory*
      (let ((state (uiop:getenvp "XDG_STATE_HOME")))
        (concatenate 'string
                     (if state
                         (string-right-trim "/" (uiop:getenv "XDG_STATE_HOME"))
                         (concatenate 'string (string-right-trim "/" (namestring (user-homedir-pathname)))
                                      "/.local/state"))
                     "/lvi/swap/"))))

(defun ensure-swap-directory ()
  (let ((dir (swap-directory)))
    (ensure-directories-exist (uiop:parse-native-namestring dir))
    (ignore-errors (sb-posix:chmod dir #o700))
    dir))

(defun swap-base-name (b)
  (let ((p (buffer-pathname b)))
    (if p
        (substitute #\% #\/ (namestring (merge-pathnames p)))
        ;; Unnamed buffers after the first need names of their own.
        (format nil "%noname-~D~@[-~D~]" (sb-posix:getpid)
                (and (buffer-number b) (> (buffer-number b) 1) (buffer-number b))))))

(defun swap-candidates (b)
  "Possible swap file names for B: .swp, .swo, .swn ... .swa"
  (let ((dir (swap-directory)) (base (swap-base-name b)))
    (loop for c across "ponmlkjihgfedcba"
          collect (format nil "~A~A.sw~C" dir base c))))

(defun native-probe (path) (probe-file (uiop:parse-native-namestring path)))

(defun choose-swap-path (ed)
  "Pick the first unused swap name for the current buffer. Returns any existing ones."
  (let* ((cands (swap-candidates (editor-buffer ed)))
         (existing (remove-if-not #'native-probe cands)))
    (setf (editor-swap-path ed) (find-if-not #'native-probe cands)
          (editor-swap-root ed) nil
          (editor-swap-changes ed) 0)
    existing))

(defun file-buffer-p (b) (eq (buffer-kind b) :file))

(defun write-swap (ed)
  "Write the current buffer to its swap file."
  (let ((b (editor-buffer ed))
        (path (editor-swap-path ed)))
    (when (and path (option :swapfile) (file-buffer-p b))
      (ensure-swap-directory)
      (let* ((header (format nil "lvi-swap 1~%pid: ~D~%file: ~A~%line: ~D~%col: ~D~%time: ~D~%~%"
                             (sb-posix:getpid)
                             (if (buffer-pathname b) (namestring (merge-pathnames (buffer-pathname b))) "")
                             (cursor-line ed) (cursor-col ed) (get-universal-time)))
             (tmp (concatenate 'string path ".tmp"))
             (text (buffer-text b))
             (len (rope-chars text)))
        (with-open-file (out (uiop:parse-native-namestring tmp) :direction :output
                             :element-type '(unsigned-byte 8) :if-exists :supersede)
          (write-sequence (encode-string header) out)
          ;; Encode in pieces: a whole-buffer copy of a large file exhausts the heap.
          (loop for start from 0 below len by +swap-chunk-chars+
                do (write-sequence
                    (encode-string
                     (rope-substring text start (min len (+ start +swap-chunk-chars+))))
                    out)))
        (sb-posix:chmod tmp #o600)
        (sb-posix:rename tmp path)
        (setf (editor-swap-root ed) (buffer-text b)
              (editor-swap-changes ed) 0)
        path))))

(defun remove-buffer-swap (b)
  (let ((path (buffer-swap-path b)))
    (when (and path (native-probe path))
      (ignore-errors (delete-file (uiop:parse-native-namestring path))))
    (setf (buffer-swap-root b) nil)))

(defun remove-swap (ed)
  (remove-buffer-swap (editor-buffer ed)))

(defun swap-after-command (ed)
  "Called after each command: count changes, write after +swap-changes+,
remove the swap file once the buffer is unmodified."
  (let ((b (editor-buffer ed)))
    (when (file-buffer-p b)
      (cond ((not (buffer-modified-p b))
             (when (editor-swap-root ed) (remove-swap ed)))
            ((not (eq (buffer-text b) (editor-seen-root ed)))
             (when (>= (incf (editor-swap-changes ed)) +swap-changes+)
               (ignore-errors (write-swap ed))))))
    (setf (editor-seen-root ed) (buffer-text b))))

(defun swap-idle (ed)
  "Called after +swap-idle-seconds+ without input."
  (let ((b (editor-buffer ed)))
    (when (and (file-buffer-p b) (buffer-modified-p b)
               (not (eq (buffer-text b) (editor-swap-root ed))))
      (ignore-errors (write-swap ed)))))

(defun read-swap (path)
  "Returns a plist :pid :file :line :col :time :text, or NIL."
  (let* ((s (decode-text (read-file-octets (uiop:parse-native-namestring path))))
         (sep (search (format nil "~%~%") s)))
    (when (and sep (string-prefix-p "lvi-swap" s))
      (let ((plist '()))
        (dolist (line (rest (split-lines (subseq s 0 sep))))
          (let ((colon (position #\: line)))
            (when colon
              (let ((key (intern (string-upcase (subseq line 0 colon)) :keyword))
                    (value (trim-blanks (subseq line (1+ colon)))))
                (setf (getf plist key)
                      (if (member key '(:pid :line :col :time))
                          (or (parse-integer value :junk-allowed t) 0)
                          value))))))
        (list* :text (subseq s (+ sep 2)) plist)))))

(defun pid-alive-p (pid)
  (and (plusp pid)
       (handler-case (progn (sb-posix:kill pid 0) t)
         (sb-posix:syscall-error (e) (= (sb-posix:syscall-errno e) sb-posix:eperm)))))

(defun check-swap-on-open (ed)
  "After loading a file: pick our swap name and warn about existing ones."
  (let ((existing (choose-swap-path ed)))
    (when existing
      (let ((info (ignore-errors (read-swap (first existing)))))
        (set-error-message
         ed
         (if (and info (pid-alive-p (getf info :pid)) (/= (getf info :pid) (sb-posix:getpid)))
             (format nil "Swap file exists: another lvi (pid ~D) is editing this file" (getf info :pid))
             "Found a swap file from an earlier session: :recover restores it"))))))

(defun recover-buffer (ed &optional path)
  "Load the newest existing swap file (other than ours) into the current buffer."
  (let* ((b (editor-buffer ed))
         (cands (if path (list path)
                    (remove (editor-swap-path ed) (remove-if-not #'native-probe (swap-candidates b))
                            :test #'equal)))
         (file (or (first cands) (vi-error "No swap file found for ~A" (buffer-display-name b))))
         (info (or (read-swap file) (vi-error "~A is not an lvi swap file" file))))
    (buffer-replace b 0 (buffer-length b) (getf info :text))
    (set-cursor ed (getf info :line 0) (getf info :col 0))
    ;; Our own swap now holds the recovered text; the old one can go.
    (ignore-errors (write-swap ed))
    (ignore-errors (delete-file (uiop:parse-native-namestring file)))
    (set-message ed "Recovered from ~A; :w to keep it" (file-namestring file))))

(defun list-swap-files ()
  "Lines describing every swap file, for lvi -r."
  (let ((dir (swap-directory)))
    (if (not (native-probe dir))
        (list (format nil "No swap files in ~A" dir))
        (or (loop for f in (directory (merge-pathnames "*.*" (uiop:parse-native-namestring dir)))
                  for info = (ignore-errors (read-swap (namestring f)))
                  when info
                    collect (format nil "~A~%    file: ~A~%    pid: ~D~:[~; (still running)~]"
                                    (file-namestring f)
                                    (let ((name (getf info :file))) (if (string= name "") "[No Name]" name))
                                    (getf info :pid) (pid-alive-p (getf info :pid))))
            (list (format nil "No swap files in ~A" dir))))))
