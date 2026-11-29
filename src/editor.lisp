;;;; editor.lisp — editor state, cursor, key sources, change groups
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defvar *editor* nil "The running editor.")

(defclass editor ()
  ((buffer :initform (make-buffer) :accessor editor-buffer)
   (line :initform 0 :accessor cursor-line)
   (col :initform 0 :accessor cursor-col)
   (want-col :initform 0 :accessor want-col
             :documentation "Screen column j/k try to return to (vi curswant).")
   (top :initform 0 :accessor window-top)
   (leftcol :initform 0 :accessor window-leftcol)
   (rows :initform 24 :initarg :rows :accessor editor-rows)
   (cols :initform 80 :initarg :cols :accessor editor-cols)
   (mode :initform :normal :accessor editor-mode)
   (visual-start :initform nil :accessor visual-start)
   (visual-mode :initform nil :accessor visual-mode)
   (message :initform nil :accessor editor-message)
   (message-error :initform nil :accessor editor-message-error)
   (long-message :initform '() :accessor editor-long-message)
   (cmdline :initform nil :accessor editor-cmdline)
   (confirm-match :initform nil :accessor editor-confirm-match)
   (registers :initform (make-hash-table) :reader editor-registers)
   (sources :initform '() :accessor editor-sources)
   (read-key-fn :initarg :read-key-fn :accessor editor-read-key-fn)
   (key-pending-fn :initform (constantly nil) :initarg :key-pending-fn :accessor editor-key-pending-fn)
   (before-block-fn :initform nil :initarg :before-block-fn :accessor editor-before-block-fn)
   (bell-fn :initform nil :initarg :bell-fn :accessor editor-bell-fn)
   (clipboard-fn :initform nil :accessor editor-clipboard-fn)
   (shell-fn :initform nil :accessor editor-shell-fn
             :documentation "Runs an interactive shell command on the terminal, or NIL when headless.")
   (suspend-fn :initform nil :accessor editor-suspend-fn)
   (recording :initform nil :accessor editor-recording)
   (record-buffer :initform (make-array 0 :adjustable t :fill-pointer t) :accessor editor-record-buffer)
   (map-depth :initform 0 :accessor editor-map-depth)
   (last-command :initform nil :accessor editor-last-command)
   (last-find :initform nil :accessor editor-last-find)
   (last-search :initform nil :accessor editor-last-search)
   (last-search-dir :initform :forward :accessor editor-last-search-dir)
   (last-substitute :initform nil :accessor editor-last-substitute)
   (last-replacement :initform nil :accessor editor-last-replacement)
   (last-ex :initform nil :accessor editor-last-ex)
   (last-shell :initform nil :accessor editor-last-shell)
   (last-macro :initform nil :accessor editor-last-macro)
   (last-insert :initform "" :accessor editor-last-insert)
   (hl-suppressed :initform nil :accessor editor-hl-suppressed)
   (normal-maps :initform (make-hash-table :test 'equal) :reader editor-normal-maps)
   (insert-maps :initform (make-hash-table :test 'equal) :reader editor-insert-maps)
   (history :initform (make-hash-table) :reader editor-history)
   (files :initform '() :accessor editor-files)
   (file-index :initform 0 :accessor editor-file-index)
   (alternate-file :initform nil :accessor editor-alternate-file)
   (redraw-full :initform t :accessor editor-redraw-full)
   (u-text :initform nil :accessor editor-u-text
           :documentation "Text of the line U restores; the line is tracked by mark #\\Nul.")
   (abbrevs :initform (make-hash-table :test 'equal) :reader editor-abbrevs)
   (swap-path :initform nil :accessor editor-swap-path)
   (swap-root :initform nil :accessor editor-swap-root)
   (swap-changes :initform 0 :accessor editor-swap-changes)
   (seen-root :initform nil :accessor editor-seen-root)
   (alternate-buffer :initform nil :accessor editor-alternate-buffer)
   (repl :initform nil :accessor editor-repl)
   (tag-stack :initform '() :accessor editor-tag-stack
              :documentation "Places ^] jumped from: (buffer path line col), newest first.")
   (matches :initform '() :accessor editor-matches
            :documentation "Locations found by the last ^], :tag or :xref.")
   (match-index :initform 0 :accessor editor-match-index)
   (match-title :initform "" :accessor editor-match-title)
   (list-buffer :initform nil :accessor editor-list-buffer)))

;;; Cursor

(defun ed-buffer () (editor-buffer *editor*))

(defun current-line-text (ed)
  (line-text (editor-buffer ed) (cursor-line ed)))

(defun cursor-offset (ed)
  (pos-offset (editor-buffer ed) (cursor-line ed) (cursor-col ed)))

(defun insert-like-mode-p (ed)
  (member (editor-mode ed) '(:insert :replace)))

(defun clamp-cursor (ed)
  (let* ((b (editor-buffer ed))
         (n (line-count b)))
    (setf (cursor-line ed) (max 0 (min (cursor-line ed) (1- n))))
    (let ((len (line-length b (cursor-line ed))))
      (setf (cursor-col ed)
            (max 0 (min (cursor-col ed)
                        (if (insert-like-mode-p ed) len (max 0 (1- len)))))))))

(defun update-want-col (ed)
  (setf (want-col ed) (vcol-of (current-line-text ed) (cursor-col ed))))

(defun set-cursor (ed line col &key (want t))
  (setf (cursor-line ed) line (cursor-col ed) col)
  (clamp-cursor ed)
  (when want (update-want-col ed))
  (values (cursor-line ed) (cursor-col ed)))

(defun goto-offset (ed off)
  (multiple-value-bind (l c) (offset-pos (editor-buffer ed) off)
    (set-cursor ed l c)))

(defun goto-line-first-nonblank (ed line)
  (let ((line (max 0 (min line (last-line (editor-buffer ed))))))
    (set-cursor ed line (first-nonblank-col (line-text (editor-buffer ed) line)))))

(defun set-jump-mark (ed)
  (set-mark (editor-buffer ed) #\' (cursor-offset ed)))

;;; Messages

(defun set-message (ed fmt &rest args)
  (setf (editor-message ed) (apply #'format nil fmt args)
        (editor-message-error ed) nil))

(defun set-error-message (ed string)
  (setf (editor-message ed) string
        (editor-message-error ed) t))

(defun show-lines (ed lines)
  "Show output lines; more than one line needs a Press ENTER prompt."
  (if (and (= (length lines) 1) (< (length (first lines)) (editor-cols ed))
           (null (editor-long-message ed)))
      (set-message ed "~A" (first lines))
      (setf (editor-long-message ed) (append (editor-long-message ed) lines))))

(defun ring-bell (ed)
  (when (editor-bell-fn ed) (funcall (editor-bell-fn ed))))

(defun report-lines (ed n what)
  (when (> n (option :report))
    (set-message ed "~D ~:[line~;lines~] ~A" n (/= n 1) what)))

;;; Key sources

(defstruct (key-source (:constructor %make-key-source))
  (keys #() :type simple-vector)
  (index 0 :type fixnum)
  noremap
  barrier)

(defun source-has-keys (src)
  (< (key-source-index src) (length (key-source-keys src))))

(defun push-keys (ed keys &key noremap barrier)
  "Push KEYS to be read before anything else. A BARRIER source yields ESC
forever once empty, so a :normal argument can never read the terminal."
  (let ((src (%make-key-source :keys (coerce keys 'simple-vector)
                               :noremap noremap :barrier barrier)))
    (push src (editor-sources ed))
    src))

(defun pop-source (ed src)
  (setf (editor-sources ed) (remove src (editor-sources ed))))

(defun abort-key-sources (ed)
  (setf (editor-sources ed) '()
        (editor-map-depth ed) 0))

(defun keys-pending-p (ed)
  (or (some #'source-has-keys (editor-sources ed))
      (funcall (editor-key-pending-fn ed) ed)))

(defun next-key (ed)
  "Return the next key, and true as second value if it must not be remapped."
  (loop
    (let ((src (first (editor-sources ed))))
      (cond ((null src)
             (when (and (editor-before-block-fn ed)
                        (not (funcall (editor-key-pending-fn ed) ed)))
               (funcall (editor-before-block-fn ed) ed))
             (let ((k (funcall (editor-read-key-fn ed) ed)))
               (setf (editor-map-depth ed) 0)
               (when (editor-recording ed)
                 (vector-push-extend k (editor-record-buffer ed)))
               (return (values k nil))))
            ((source-has-keys src)
             (let ((k (svref (key-source-keys src) (key-source-index src))))
               (incf (key-source-index src))
               (return (values k (key-source-noremap src)))))
            ((key-source-barrier src)
             (return (values +esc+ t)))
            (t (pop (editor-sources ed)))))))

(defun next-char (ed)
  "Next key, which must be a character (for f, t, r, m, q, @ ...)."
  (let ((k (next-key ed)))
    (unless (and (characterp k) (not (eql k +esc+)))
      (cancel-silently))
    k))

;;; Mappings

(defstruct mapping lhs rhs noremap)

(defun mapping-prefix-p (table seq)
  (loop for lhs being the hash-keys of table
        thereis (and (> (length lhs) (length seq))
                     (equal seq (subseq lhs 0 (length seq))))))

(defun wait-for-key-p (ed)
  "True if another key arrives within timeoutlen."
  (or (some #'source-has-keys (editor-sources ed))
      (let ((fn (editor-key-pending-fn ed)))
        (loop repeat (max 1 (floor (option :timeoutlen) 50))
              thereis (funcall fn ed :timeout 0.05)))))

(defun read-mapped-key (ed table)
  "Read a key, expanding mappings in TABLE."
  (multiple-value-bind (k noremap) (next-key ed)
    (if (or noremap (zerop (hash-table-count table)))
        (values k noremap)
        (let ((seq (list k)))
          (loop
            (let ((exact (gethash seq table))
                  (prefix (mapping-prefix-p table seq)))
              (cond ((and exact (or (not prefix) (not (wait-for-key-p ed))))
                     (when (> (incf (editor-map-depth ed)) 1000)
                       (vi-error "Recursive mapping"))
                     (push-keys ed (mapping-rhs exact) :noremap (mapping-noremap exact))
                     (return (read-mapped-key ed table)))
                    (prefix
                     (multiple-value-bind (k2 nr2) (next-key ed)
                       (if nr2
                           (progn (push-keys ed (list k2) :noremap t)
                                  (push-keys ed (rest seq) :noremap t)
                                  (return (values (first seq) nil)))
                           (setf seq (append seq (list k2))))))
                    (t
                     (when (rest seq) (push-keys ed (rest seq) :noremap t))
                     (return (values (first seq) nil))))))))))

;;; Change groups and undo

(defvar *u-command* nil "True while U runs, so it does not record itself as a line change.")

(defmacro with-change-group ((ed) &body body)
  "Run BODY; if it changed the buffer, record one undo step. Nested groups merge."
  (let ((b (gensym "B")) (before (gensym)) (l (gensym)) (c (gensym)) (lt (gensym)) (n (gensym)))
    `(if *in-change-group*
         (progn ,@body)
         (let* ((*in-change-group* t)
                (*undo-touched* nil)
                (*u-command* nil)
                (,b (editor-buffer ,ed))
                (,before (buffer-text ,b))
                (,l (cursor-line ,ed))
                (,c (cursor-col ,ed))
                (,lt (line-text ,b ,l))
                (,n (line-count ,b)))
           (unwind-protect (progn ,@body)
             (when (and (eq ,b (editor-buffer ,ed))
                        (not *undo-touched*)
                        (not (eq ,before (buffer-text ,b))))
               (record-undo ,b ,before ,l ,c)
               (unless *u-command*
                 (note-line-change ,ed ,l ,lt (/= ,n (line-count ,b))))))))))

(defparameter +u-mark+ (code-char 0))

(defun note-line-change (ed line old-text lines-changed)
  "Remember the text of LINE before its first change, for U."
  (let* ((b (editor-buffer ed))
         (off (get-mark b +u-mark+)))
    (cond (lines-changed
           (remhash +u-mark+ (buffer-marks b))
           (setf (editor-u-text ed) nil))
          ((and off (editor-u-text ed) (= (offset-line b off) line)))
          (t (set-mark b +u-mark+ (line-start b (min line (last-line b))))
             (setf (editor-u-text ed) old-text)))))

(defun line-undo (ed)
  "U: restore the last changed line; a second U redoes."
  (let* ((b (editor-buffer ed))
         (off (get-mark b +u-mark+))
         (text (editor-u-text ed)))
    (unless (and off text) (vi-error))
    (let* ((l (offset-line b off))
           (current (line-text b l)))
      (setf *u-command* t)
      (buffer-replace b (line-start b l) (line-end b l) text)
      (setf (editor-u-text ed) current)
      (set-mark b +u-mark+ (line-start b l))
      (set-cursor ed l (cursor-col ed)))))

(defun undo (ed)
  (let* ((b (editor-buffer ed))
         (entry (pop (buffer-undo-list b))))
    (unless entry (vi-error "Already at oldest change"))
    (push (list (buffer-text b) (cursor-line ed) (cursor-col ed)) (buffer-redo-list b))
    (setf (buffer-text b) (first entry)
          *undo-touched* t)
    (set-cursor ed (second entry) (third entry))))

(defun redo (ed)
  (let* ((b (editor-buffer ed))
         (entry (pop (buffer-redo-list b))))
    (unless entry (vi-error "Already at newest change"))
    (push (list (buffer-text b) (cursor-line ed) (cursor-col ed)) (buffer-undo-list b))
    (setf (buffer-text b) (first entry)
          *undo-touched* t)
    (set-cursor ed (second entry) (third entry))))

;;; Files

(defun buffer-display-name (b)
  (cond ((buffer-pathname b) (namestring (buffer-pathname b)))
        ((eq (buffer-kind b) :list) "[Locations]")
        ((eq (buffer-kind b) :help) "[Help]")
        (t "[No Name]")))

(defun file-info-message (ed)
  (let* ((b (editor-buffer ed))
         (n (line-count b)))
    (set-message ed "\"~A\"~:[~; [Modified]~] ~D line~:P --~D%--"
                 (buffer-display-name b) (buffer-modified-p b) n
                 (floor (* 100 (1+ (cursor-line ed))) n))))

(defun edit-file (ed path)
  "Make PATH the current buffer."
  (let* ((b (make-buffer))
         (old-buffer (editor-buffer ed))
         (old (buffer-pathname old-buffer)))
    (multiple-value-bind (lines chars converted)
        (handler-case (load-file-into-buffer b path)
          (error (e) (vi-error "~A: ~A" path e)))
      (when old (setf (editor-alternate-file ed) old))
      (when (eq (buffer-kind old-buffer) :file) (remove-swap ed))
      (setf (editor-alternate-buffer ed) (and (eq (buffer-kind old-buffer) :repl) old-buffer))
      (detect-file-type path)
      (setf (editor-buffer ed) b
            (window-top ed) 0
            (window-leftcol ed) 0
            (editor-redraw-full ed) t)
      (set-cursor ed 0 0)
      (goto-line-first-nonblank ed 0)
      (if lines
          (set-message ed "\"~A\"~:[~; [converted]~]~:[~; [CRLF]~]~:[~; [noeol]~] ~D line~:P, ~D character~:P"
                       path converted (eq (buffer-line-ending b) :crlf)
                       (buffer-missing-eol b) lines chars)
          (set-message ed "\"~A\" [New File]" path))
      (check-swap-on-open ed)
      (run-hooks ed :buf-read-post)
      (run-hooks ed :buf-enter))))
