;;;; undofile.lisp — undo history that outlives the session
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; With the 'undofile' option, writing a file also writes its undo and redo
;;;; steps to $XDG_STATE_HOME/lvi/undo/ (beside the swap directory), under the
;;;; file's path with / as %. Reading the file later brings them back, so u
;;;; works on changes made before the editor was last closed.
;;;;
;;;; An undo step in memory is the whole text as it was, sharing most of its
;;;; rope with its neighbours. On disk each step is only how it differs from the
;;;; step after it: one replaced stretch of text. The steps are rebuilt from
;;;; the text of the file, newest first, so the file must be exactly what was
;;;; written: the undo file carries a SHA-256 of it and is ignored otherwise.
;;;;
;;;; Kept only for a file read whole into memory and written from the text
;;;; view. A step made in the hex view ends the history that is saved.

(in-package #:lvi)

(defoption undofile :default t :abbrev "udf"
  :doc "Keep a file's undo history when the editor is closed.")

(defvar *undo-directory* nil
  "Override the undo directory (tests). :NONE keeps no undo files at all.")

(defparameter +undo-file-max-bytes+ (* 16 1024 1024)
  "Older steps are left out of an undo file once it would be larger than this.")
(defparameter +undo-file-days+ 90 "An undo file not written for this long is deleted.")

(defun undo-directory ()
  (cond ((eq *undo-directory* :none) nil)
        (*undo-directory*)
        (t (let ((swap (string-right-trim "/" (swap-directory))))
             (concatenate 'string (subseq swap 0 (1+ (or (position #\/ swap :from-end t) -1)))
                          "undo/")))))

(defun undo-file-path (b)
  "Where B's undo file is, or NIL if it has none: no file name, or no undo directory."
  (let ((dir (undo-directory))
        (p (buffer-pathname b)))
    (and dir p
         (format nil "~A~A.undo" dir (substitute #\% #\/ (namestring (merge-pathnames p)))))))

(defun file-digest (path)
  (digest-hex (digest-update (make-digest :sha256) (read-file-octets path))))

;;; Differences between steps

(defun rope-delta (from to)
  "How rope FROM becomes rope TO: (values start length text), meaning that
LENGTH characters at START are replaced by TEXT."
  (let ((p (rope-mismatch from to)))
    (if (null p)
        (values 0 0 "")
        (let ((s (min (rope-common-suffix from to)
                      (- (min (rope-chars from) (rope-chars to)) p))))
          (values p (- (rope-chars from) s p)
                  (rope-substring to p (- (rope-chars to) s)))))))

(defun savable-undo-entry-p (entry)
  (destructuring-bind (rope line col &optional tag) entry
    (declare (ignore line col))
    (and tag (not (tag-hex-p tag)) (not (large-rope-p rope)))))

(defun undo-records (kind b text entries budget)
  "Records for ENTRIES, a list of undo steps leading away from rope TEXT, as
octet vectors, stopping at a step that cannot be saved or when BUDGET bytes are
used. Second value is the bytes used."
  (let ((records '()) (used 0) (state text))
    (dolist (entry entries)
      (unless (savable-undo-entry-p entry) (return))
      (destructuring-bind (rope line col tag) entry
        (multiple-value-bind (start length new) (rope-delta state rope)
          (let* ((body (encode-string new))
                 (head (encode-string
                        (format nil "~A ~D ~D ~A ~D ~D ~D ~D ~D ~D~%" kind line col
                                (if (eq (second tag) :crlf) "c" "l")
                                (if (third tag) 1 0) (if (fourth tag) 1 0)
                                start length (length body)
                                ;; When this text was made, for :earlier and :later.
                                (let ((node (find-unode b rope)))
                                  (if node (unode-time node) 0))))))
            (incf used (+ (length head) (length body) 1))
            (when (> used budget) (return))
            (push head records)
            (push body records)
            (push (encode-string (string #\Newline)) records)))
        (setf state rope)))
    (values (nreverse records) used)))

;;; Writing

(defun undo-file-wanted-p (b)
  "True if B is a buffer whose undo history is saved: text, held in memory."
  (and (option :undofile) (file-buffer-p b) (not (buffer-hex b))
       (null (buffer-sources b)) (not (large-rope-p (buffer-text b)))))

(defvar *undo-files-swept* nil)

(defun sweep-undo-files ()
  "Once a session: delete undo files that have not been written for a long time."
  (unless *undo-files-swept*
    (setf *undo-files-swept* t)
    (ignore-errors
     (let ((oldest (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)
                      (* +undo-file-days+ 86400))))
       (dolist (f (uiop:directory-files (uiop:parse-native-namestring (undo-directory))))
         (let ((m (file-mtime (uiop:native-namestring f))))
           (when (and m (< m oldest) (equal (pathname-type f) "undo"))
             (ignore-errors (delete-file f)))))))))

(defun remove-undo-file (b)
  (let ((path (undo-file-path b)))
    (when (and path (native-probe path))
      (ignore-errors (delete-file (uiop:parse-native-namestring path))))))

(defun save-undo-file (b)
  "B has just been written to its file: write its undo history beside it.
Returns the undo file's name if one was written."
  (let ((path (undo-file-path b))
        (text (buffer-text b)))
    (when path
      (multiple-value-bind (undo used)
          (and (undo-file-wanted-p b)
               (undo-records "U" b text (buffer-undo-list b) +undo-file-max-bytes+))
        (let ((redo (and (undo-file-wanted-p b)
                         (undo-records "R" b text (buffer-redo-list b)
                                       (- +undo-file-max-bytes+ (or used 0))))))
          (cond ((and (null undo) (null redo))
                 (remove-undo-file b)
                 nil)
                (t
                 (ensure-directories-exist (uiop:parse-native-namestring (undo-directory)))
                 (ignore-errors (sb-posix:chmod (undo-directory) #o700))
                 (sweep-undo-files)
                 (let ((tmp (concatenate 'string path ".tmp"))
                       (file (namestring (merge-pathnames (buffer-pathname b)))))
                   (with-private-output (out tmp)
                     (write-sequence
                      (encode-string (format nil "lvi-undo 1~%file: ~A~%hash: ~A~%time: ~D~%~%"
                                             file (file-digest file)
                                             (let ((node (find-unode b text)))
                                               (if node (unode-time node) 0))))
                      out)
                     (dolist (r undo) (write-sequence r out))
                     (dolist (r redo) (write-sequence r out)))
                   (sb-posix:rename tmp path)
                   path))))))))

;;; Reading

(defun parse-undo-file (octets)
  "(values hash undo-records redo-records time). A record is (line col tag start
length text time), in the order written; a time is 0 if it is not known. Signals
an error if OCTETS is not an undo file."
  (let* ((sep (or (search #(10 10) octets) (error "No header")))
         (header (split-lines (decode-text (subseq octets 0 sep))))
         (hash (let ((line (find-if (lambda (l) (string-prefix-p "hash: " l)) header)))
                 (and line (subseq line 6))))
         (time (let ((line (find-if (lambda (l) (string-prefix-p "time: " l)) header)))
                 (or (and line (parse-integer line :start 6 :junk-allowed t)) 0)))
         (pos (+ sep 2)) (n (length octets))
         (undo '()) (redo '()))
    (unless (equal (first header) "lvi-undo 1") (error "Not an undo file"))
    (loop while (< pos n) do
      (let* ((eol (or (position 10 octets :start pos) (error "Cut short")))
             (fields (cl-ppcre:split " " (decode-text (subseq octets pos eol)))))
        (unless (<= 9 (length fields) 10) (error "Bad record"))
        (destructuring-bind (line col missing binary start length bytes &optional (made 0))
            (mapcar #'parse-integer (list* (second fields) (third fields) (nthcdr 4 fields)))
          (let ((end (+ eol 1 bytes)))
            (unless (and (<= end n) (< end n) (= (aref octets end) 10)) (error "Cut short"))
            (let ((record (list line col
                                (list :text (if (string= (fourth fields) "c") :crlf :lf)
                                      (= missing 1) (= binary 1))
                                start length
                                (decode-text (subseq octets (1+ eol) end))
                                made)))
              (cond ((string= (first fields) "U") (push record undo))
                    ((string= (first fields) "R") (push record redo))
                    (t (error "Bad record"))))
            (setf pos (1+ end))))))
    (values hash (nreverse undo) (nreverse redo) time)))

(defun rebuild-undo-steps (text records &optional times)
  "The undo steps that RECORDS describe, each made from the one before, starting
at rope TEXT. TIMES, a hash table, is given the time each step's text was made."
  (let ((state text) (steps '()))
    (dolist (record records)
      (destructuring-bind (line col tag start length new &optional (made 0)) record
        (unless (and (<= 0 start) (<= 0 length) (<= (+ start length) (rope-chars state))
                     (<= 0 line) (<= 0 col))
          (error "A step does not fit the text"))
        (setf state (rope-insert (rope-delete state start (+ start length)) start new))
        (when (and times (plusp made)) (setf (gethash state times) made))
        (push (list state line col tag) steps)))
    (nreverse steps)))

(defun load-undo-file (b)
  "B has just been read from its file: give it the undo history saved for that
file, if there is one and the file is as it was. Returns true if it did."
  (let ((path (undo-file-path b)))
    (when (and path (undo-file-wanted-p b) (native-probe path))
      ;; Nothing in the undo file is trusted: anything wrong with it and it is ignored.
      (handler-case
          (multiple-value-bind (hash undo redo time)
              (parse-undo-file (read-file-octets (uiop:parse-native-namestring path)))
            (when (equal hash (file-digest (buffer-pathname b)))
              (let* ((times (make-hash-table :test 'eq))
                     (undo (rebuild-undo-steps (buffer-text b) undo times))
                     (redo (rebuild-undo-steps (buffer-text b) redo times))
                     (levels (max 1 (option :undolevels))))
                (when (plusp time) (setf (gethash (buffer-text b) times) time))
                (setf (buffer-undo-list b) (subseq undo 0 (min levels (length undo)))
                      (buffer-redo-list b) redo)
                (let ((here (rebuild-undo-nodes b (buffer-text b) (lambda (r) (gethash r times)))))
                  ;; The file holds this text.
                  (setf (unode-written here) t))
                t)))
        (interrupted (e) (error e))
        (error () nil)))))
