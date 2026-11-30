;;;; logview.lisp — following a growing file, and a view of only some of its lines
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :follow    Lines added to the file by another program appear at the end of
;;;;            the buffer as they are written, as with tail -f. A window whose
;;;;            cursor is on the last line stays on the last line. Changing the
;;;;            buffer, or :follow!, stops it.
;;;;
;;;; :filter /pattern/   A window that holds only the lines that match (with !,
;;;;            only those that do not). It is the file seen through a filter,
;;;;            not a copy: a line changed, deleted or added there is changed,
;;;;            deleted or added in the file's buffer, as one undo step of the
;;;;            file, and u and ^R there undo and redo the file. Enter goes to
;;;;            the line in the file. Lines that :follow adds are filtered too.
;;;;
;;;; The filter window remembers the lines it held and has a tracker on the
;;;; file's line for each (a tracker set, buffer.lisp). After a command there,
;;;; its lines are compared with those it held: a line that changed is changed
;;;; in the file, one that went is deleted, one that is new is put in after the
;;;; file's line of the line above it.

(in-package #:lvi)

;;; Following

(defparameter +follow-chunk-bytes+ (* 4 1024 1024) "The most read from a growing file at once.")
(defparameter +follow-seconds+ 0.5 "How often a followed file is looked at.")

(defun following-p (b) (and (buffer-property b :follow) t))

(defun file-inode (path)
  (ignore-errors (sb-posix:stat-ino (sb-posix:stat (namestring path)))))

(defun any-following-p (ed)
  (some #'following-p (editor-buffers ed)))

(defun read-file-range (path start count)
  (with-open-file (in (uiop:parse-native-namestring (namestring path)) :element-type '(unsigned-byte 8))
    (file-position in start)
    (let* ((buf (make-array count :element-type '(unsigned-byte 8)))
           (n (read-sequence buf in)))
      (if (= n count) buf (subseq buf 0 n)))))

(defun move-end-followers (ed b old-last)
  "Windows on B whose cursor was on its last line, OLD-LAST, go to the new last line."
  (let ((last (last-line b)))
    (dolist (w (other-windows ed))
      (when (and (eq (win-buffer w) b) (>= (win-line w) old-last))
        (setf (win-line w) last (win-col w) 0)))
    (when (and (eq (editor-buffer ed) b) (>= (cursor-line ed) old-last)
               (not (editor-cmdline ed)))
      (set-cursor ed last 0))))

(defun append-followed-text (ed b text)
  "Add TEXT, whole lines without the last newline, to the end of followed buffer B."
  (let ((old-last (last-line b))
        (n (buffer-length b)))
    (buffer-replace b n n (cond ((buffer-missing-eol b) text)   ; the last line goes on
                                ((and (zerop n) (zerop (buffer-property b :follow))) text)
                                (t (concatenate 'string (string #\Newline) text))))
    ;; What the file holds is not a change, and there is nothing in it to undo.
    (setf (buffer-missing-eol b) nil
          (buffer-undo-list b) '()
          (buffer-redo-list b) '()
          (buffer-undo-nodes b) '())
    (mark-buffer-saved b)
    (filter-source-appended ed b (if (zerop n) 0 (1+ old-last)))
    (move-end-followers ed b old-last)))

(defun follow-buffer (ed b)
  "Read what has been added to B's file. Returns true if B changed."
  (let* ((path (buffer-pathname b))
         (consumed (buffer-property b :follow))
         (size (file-size path)))
    (cond
      ((buffer-modified-p b)
       (setf (buffer-property b :follow) nil)
       (set-message ed "No longer following ~A: the buffer was changed" (buffer-display-name b))
       t)
      ((null size) nil)
      ((or (< size consumed)
           (not (eql (file-inode path) (buffer-property b :follow-inode))))
       ;; Cut short or replaced: begin again with what it holds now.
       (buffer-replace b 0 (buffer-length b) "")
       (setf (buffer-property b :follow) 0
             (buffer-property b :follow-inode) (file-inode path)
             (buffer-missing-eol b) nil
             (buffer-undo-list b) '() (buffer-redo-list b) '() (buffer-undo-nodes b) '())
       (mark-buffer-saved b)
       (filter-source-appended ed b 0 :all t)
       (follow-buffer ed b)
       t)
      ((> size consumed)
       (let* ((octets (read-file-range path consumed (min (- size consumed) +follow-chunk-bytes+)))
              (end (position 10 octets :from-end t)))
         ;; A line still being written waits for its end.
         (when end
           (let* ((text (decode-text (subseq octets 0 end)))
                  (text (if (eq (buffer-line-ending b) :crlf)
                            (remove #\Return text)
                            text)))
             (append-followed-text ed b text)
             (setf (buffer-property b :follow) (+ consumed end 1)
                   (buffer-mtime b) (file-mtime path))
             t)))))))

(defun follow-poll (ed)
  "Look at every followed file. Returns true if something is to be drawn again."
  (let ((changed nil))
    (dolist (b (editor-buffers ed))
      (when (following-p b)
        (when (ignore-errors (follow-buffer ed b)) (setf changed t))))
    changed))

(defex "follow" (:abbrev "fol" :range :none :bang t) (ed inv)
  "Show the lines another program adds to the file as they are written, like tail -f.
A window whose cursor is on the last line stays on the last line. A file that
is cut short or replaced is read again from its start. Changing the buffer,
or :follow!, stops it."
  (let ((b (editor-buffer ed)))
    (cond
      ((exinv-bang inv)
       (unless (following-p b) (ex-error "Not following this file"))
       (setf (buffer-property b :follow) nil)
       (set-message ed "No longer following ~A" (buffer-display-name b)))
      (t
       (unless (and (file-buffer-p b) (buffer-pathname b)) (ex-error "Only a file can be followed"))
       (when (buffer-hex b) (ex-error "Not in the hex view: :nohex first"))
       (when (buffer-modified-p b) (ex-error "No write since last change: write or :e! first"))
       (let* ((path (namestring (buffer-pathname b)))
              (size (or (file-size path) (ex-error "~A: no such file" path))))
         ;; Read it afresh, so that what has been read is known to the byte.
         (edit-file ed path)
         (let ((b (editor-buffer ed)))
           (setf (buffer-property b :follow) size
                 (buffer-property b :follow-inode) (file-inode path))
           (set-cursor ed (last-line b) 0)
           (follow-buffer ed b)
           (set-message ed "Following ~A: lines appear as they are written, :follow! stops"
                        (buffer-display-name b))))))))

;;; The filter window

(defstruct fview
  source                   ; the file's buffer
  pattern scanner invert
  (lines #())              ; the window's lines when it last agreed with the file
  sts                      ; a tracker set on the file's line of each of them
  filter-text source-text) ; the two texts when they last agreed

(defun filter-view (b) (buffer-property b :filter))

(defun fview-wants-p (fv text)
  (if (first-match-after (fview-scanner fv) text -1)
      (not (fview-invert fv))
      (fview-invert fv)))

(defun set-fview-lines (fb fv lines source-offsets)
  "The window now holds LINES, which are the file's lines at SOURCE-OFFSETS."
  (let ((source (fview-source fv)))
    (when (fview-sts fv) (remove-tracker-set source (fview-sts fv)))
    (setf (fview-lines fv) (coerce lines 'vector)
          (fview-sts fv) (and source-offsets (add-tracker-set source source-offsets))
          (fview-filter-text fv) (buffer-text fb)
          (fview-source-text fv) (buffer-text source))))

(defun drop-fview (fb)
  "Take FB's trackers out of the file it filtered."
  (let ((fv (filter-view fb)))
    (when fv
      (when (fview-sts fv) (remove-tracker-set (fview-source fv) (fview-sts fv)))
      (setf (fview-sts fv) nil
            (buffer-property fb :filter) nil))))

(defun buffer-shown-p (ed b)
  (or (eq b (editor-buffer ed)) (buffer-in-other-window-p ed b)))

(defun build-filter (ed fb)
  "Fill filter window buffer FB from its file. Returns how many lines it holds."
  (declare (ignorable ed))
  (let* ((fv (filter-view fb))
         (source (fview-source fv))
         (texts '()) (offsets '()))
    (map-lines source (lambda (l text)
                        (when (fview-wants-p fv text)
                          (push text texts)
                          (push (line-start source l) offsets))
                        nil)
               0 (last-line source))
    (let ((texts (nreverse texts)))
      (set-buffer-string fb (join-lines texts))
      (set-fview-lines fb fv texts (nreverse offsets))
      (length texts))))

(defun tracker-line (b ts k)
  (offset-line b (min (ts-offset ts k) (buffer-length b))))

(defun delete-buffer-line (b l)
  (cond ((< l (last-line b)) (buffer-replace b (line-start b l) (line-start b (1+ l)) ""))
        ((plusp l) (buffer-replace b (1- (line-start b l)) (line-end b l) ""))
        (t (buffer-replace b 0 (line-end b 0) ""))))

(defun match-filter-lines (old new)
  "Which line of vector OLD each line of vector NEW is: (values claimed deleted),
CLAIMED a vector with an index into OLD, or NIL for a new line, for each line of
NEW, and DELETED the indexes into OLD that are no line of NEW, last first.
Where a run of lines was replaced by another, they pair off in order."
  (let ((claimed (make-array (length new) :initial-element nil))
        (deleted '())
        (i 0) (j 0)
        (gone '()) (come '()))
    (flet ((settle ()
             (let ((gone (nreverse gone)) (come (nreverse come)))
               (loop while (and gone come)
                     do (setf (aref claimed (pop come)) (pop gone)))
               (dolist (k gone) (push k deleted)))
             (setf gone '() come '())))
      (dolist (op (diff-lines old new))
        (ecase (car op)
          (:same (settle) (setf (aref claimed j) i) (incf i) (incf j))
          (:delete (push i gone) (incf i))
          (:insert (push j come) (incf j))))
      (settle))
    (values claimed deleted)))

(defun push-filter-edits (ed fb)
  "The filter window's lines have changed: make the file's lines agree."
  (let* ((fv (filter-view fb))
         (source (fview-source fv))
         (sts (fview-sts fv))
         ;; An empty window holds no lines, not one empty line.
         (new (if (zerop (buffer-length fb))
                  (vector)
                  (coerce (split-lines (buffer-string fb)) 'vector)))
         (n (length new))
         (before (buffer-text source)))
    (when (buffer-hex source) (vi-error "The file is in the hex view: :nohex there first"))
    (multiple-value-bind (claimed deleted) (match-filter-lines (fview-lines fv) new)
      (flet ((live (k) (and sts (ts-valid-p sts k))))
        ;; Lines that went, last first.
        (dolist (k deleted)
          (when (live k) (delete-buffer-line source (tracker-line source sts k))))
        (cond
          ((not (find-if (lambda (k) (and k (live k))) claimed))
           ;; Nothing is left to say where new lines would go: show the file again.
           (unless (eq before (buffer-text source)) (record-undo source before 0 0))
           (build-filter ed fb)
           (setf *undo-touched* t)
           (set-cursor ed (min (cursor-line ed) (last-line fb)) 0))
          (t
           ;; Lines that changed.
           (dotimes (l n)
             (let ((k (aref claimed l)))
               (when (and k (live k))
                 (let ((sl (tracker-line source sts k)))
                   (unless (string= (aref new l) (line-text source sl))
                     (buffer-replace source (line-start source sl) (line-end source sl) (aref new l)))))))
           ;; Lines that are new: each goes after the file's line of the one above it.
           (let ((starts (make-array n :initial-element nil)))
             (dotimes (l n)
               (let ((k (aref claimed l)))
                 (cond
                   ((and k (live k))
                    (setf (aref starts l) (line-start source (tracker-line source sts k))))
                   ((plusp l)
                    (let ((end (line-end source (offset-line source (aref starts (1- l))))))
                      (buffer-replace source end end (concatenate 'string (string #\Newline) (aref new l)))
                      (setf (aref starts l) (1+ end))))
                   (t
                    ;; Above the first line: before the file's line of the first that was here.
                    (let* ((below (aref claimed (position-if (lambda (k) (and k (live k))) claimed)))
                           (at (line-start source (tracker-line source sts below))))
                      (buffer-replace source at at (concatenate 'string (aref new l) (string #\Newline)))
                      (setf (aref starts l) at))))))
             ;; One step to undo, in the file's own history.
             (unless (eq before (buffer-text source))
               (let ((w (find source (other-windows ed) :key #'win-buffer)))
                 (record-undo source before (if w (win-line w) 0) (if w (win-col w) 0))))
             (set-fview-lines fb fv new (coerce starts 'list)))))))
    ;; The window keeps no history of its own: u there undoes the file.
    (setf (buffer-undo-list fb) '() (buffer-redo-list fb) '() (buffer-undo-nodes fb) '())))

(defun filter-sync (ed)
  "After a command: if the current buffer is a filter window, make it and its file agree."
  (let* ((fb (editor-buffer ed))
         (fv (filter-view fb)))
    (when fv
      (let ((source (fview-source fv)))
        (cond
          ((not (member source (editor-buffers ed)))
           (drop-fview fb)
           (set-error-message ed "The file this window filtered is no longer open"))
          ((not (eq (buffer-text fb) (fview-filter-text fv)))
           (push-filter-edits ed fb))
          ((not (eq (buffer-text source) (fview-source-text fv)))
           ;; The file was changed in its own window.
           (let ((line (cursor-line ed)) (col (cursor-col ed)))
             (build-filter ed fb)
             (set-cursor ed (min line (last-line fb)) col))))))))

(defun filter-undo (ed from to)
  "u or ^R in a filter window: undo or redo the file."
  (let* ((fb (editor-buffer ed))
         (fv (filter-view fb))
         (source (fview-source fv))
         (entry (first (funcall from source))))
    (unless entry
      (vi-error (if (eq from 'buffer-undo-list) "Already at oldest change" "Already at newest change")))
    (destructuring-bind (text line col &optional tag) entry
      (when (or (buffer-hex source) (tag-hex-p tag))
        (vi-error "That change was made in the hex view: undo it in the file's window"))
      (funcall (fdefinition (list 'setf from)) (rest (funcall from source)) source)
      (funcall (fdefinition (list 'setf to))
               (cons (list (buffer-text source) line col (buffer-view-tag source)) (funcall to source))
               source)
      (setf (buffer-text source) text)
      (apply-view-tag source tag)
      (let ((here (cursor-line ed)))
        (build-filter ed fb)
        (setf *undo-touched* t)
        (set-cursor ed (min here (last-line fb)) 0)))))

(defun filter-source-appended (ed source from-line &key all)
  "Lines FROM-LINE on of SOURCE are new (with ALL, everything is): show those that pass in its filter windows."
  (dolist (fb (buffer-property source :filters))
    (let ((fv (filter-view fb)))
      (when (and fv (eq (fview-source fv) source))
        (if (or all (null (fview-sts fv)))
            (build-filter ed fb)
            (let ((texts '()) (offsets '())
                  (old-last (last-line fb)))
              (map-lines source (lambda (l text)
                                  (when (fview-wants-p fv text)
                                    (push text texts)
                                    (push (line-start source l) offsets))
                                  nil)
                         from-line (last-line source))
              (when texts
                (let* ((sts (fview-sts fv))
                       (n (buffer-length fb))
                       (texts (nreverse texts)))
                  (buffer-replace fb n n (format nil "~{~%~A~}" texts))
                  (set-fview-lines fb fv
                                   (concatenate 'vector (fview-lines fv) texts)
                                   (append (loop for k below (ts-size sts) collect (ts-offset sts k))
                                           (nreverse offsets)))
                  (move-end-followers ed fb old-last)))
              (setf (fview-source-text fv) (buffer-text source))))))))

(defun filter-goto-source (ed)
  "Enter in a filter window: go to the line in the file."
  (let* ((fb (editor-buffer ed))
         (fv (filter-view fb))
         (sts (fview-sts fv))
         (k (cursor-line ed)))
    (unless (and sts (< k (ts-size sts)) (ts-valid-p sts k))
      (vi-error "This line is not in the file"))
    (let* ((source (fview-source fv))
           (line (tracker-line source sts k))
           (w (find source (other-windows ed) :key #'win-buffer)))
      (if w
          (select-window ed w)
          (switch-to-buffer ed source))
      (set-jump-mark ed)
      (goto-line-first-nonblank ed line))))

(defex "filter" (:abbrev "filt" :args "/pattern/" :range :none :bang t :bar nil) (ed inv)
  "Open a window of only the lines that match a pattern; ! of only those that do not.
It is the file seen through a filter, not a copy: a line changed, deleted or
added there is changed, deleted or added in the file's buffer, and u there
undoes the file. Enter goes to the line in the file. Lines that :follow adds
appear as they arrive."
  (let* ((args (trim-blanks (exinv-args inv)))
         (here (editor-buffer ed))
         ;; From a filter window, the file is filtered again.
         (source (if (filter-view here) (fview-source (filter-view here)) here)))
    (when (string= args "") (ex-error "Usage: filter /pattern/   (! for the lines that do not match)"))
    (unless (and (file-buffer-p source) (member source (file-buffers ed)))
      (ex-error "Only a file can be filtered"))
    (when (buffer-hex source) (ex-error "Not in the hex view: :nohex first"))
    (let* ((pattern (if (and (not (alphanumericp (char args 0))) (not (find (char args 0) "\\\"|")))
                        (let ((e (find-delimited args 1 (char args 0))))
                          (unescape-delimiter (subseq args 1 (or e (length args))) (char args 0)))
                        args))
           (pattern (if (string= pattern "")
                        (or (editor-last-search ed) (ex-error "No previous regular expression"))
                        pattern))
           (fv (make-fview :source source :pattern pattern :invert (exinv-bang inv)
                           :scanner (editor-scanner ed pattern))))
      ;; Windows of earlier filters that are closed give up their trackers.
      (setf (buffer-property source :filters)
            (remove-if (lambda (fb)
                         (unless (buffer-shown-p ed fb) (drop-fview fb) t))
                       (buffer-property source :filters)))
      (let ((fb (show-view ed "Filter" "")))
        (drop-fview fb)
        (setf (buffer-property fb :filter) fv
              (buffer-property fb :enter-fn) #'filter-goto-source
              (buffer-lisp fb) (buffer-lisp source)
              (option :lisp) (and (buffer-lisp source) t))
        (pushnew fb (buffer-property source :filters))
        (let ((count (build-filter ed fb)))
          (set-cursor ed 0 0)
          (set-message ed "~D line~:P of ~A ~:[match~;do not match~] ~A: changes here change the file, Enter goes to the line"
                       count (buffer-display-name source) (exinv-bang inv) pattern))))))
