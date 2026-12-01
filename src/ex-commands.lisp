;;;; ex-commands.lisp — the ex command set
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defun quit-editor (ed)
  (run-hooks ed :editor-quit)
  (dolist (b (file-buffers ed)) (discard-buffer-files b))
  (discard-buffer-files (editor-buffer ed))
  (let ((repl (editor-repl ed)))
    (when repl (swank-close (repl-connection repl))))
  (throw 'quit-editor t))

(defun ex-pathname (ed name)
  "Expand % (current file) and # (alternate file) in NAME."
  (let ((cur (buffer-pathname (editor-buffer ed)))
        (alt (editor-alternate-file ed)))
    (with-output-to-string (out)
      (loop with i = 0 while (< i (length name))
            do (let ((ch (char name i)))
                 (cond ((and (char= ch #\\) (< (1+ i) (length name)))
                        (write-char (char name (1+ i)) out) (incf i 2))
                       ((char= ch #\%)
                        (unless cur (ex-error "No file name to substitute for \"%\""))
                        (write-string (namestring cur) out) (incf i))
                       ((char= ch #\#)
                        (unless alt (ex-error "No alternate file name to substitute for \"#\""))
                        (write-string (namestring alt) out) (incf i))
                       (t (write-char ch out) (incf i))))))))

(defun expand-tilde (name)
  (if (and (plusp (length name)) (char= (char name 0) #\~))
      (concatenate 'string (string-right-trim "/" (namestring (user-homedir-pathname)))
                   (subseq name 1))
      name))

(defun file-arg (ed args)
  (and (plusp (length args)) (expand-tilde (ex-pathname ed (trim-blanks args)))))

;;; Shell

(defun expand-shell-command (ed command)
  "Expand ! (previous command) and % / # in a shell command."
  (let ((expanded (with-output-to-string (out)
                    (loop with i = 0 while (< i (length command))
                          do (let ((ch (char command i)))
                               (cond ((and (char= ch #\\) (< (1+ i) (length command)))
                                      (write-char (char command (1+ i)) out) (incf i 2))
                                     ((char= ch #\!)
                                      (write-string (or (editor-last-shell ed)
                                                        (ex-error "No previous command"))
                                                    out)
                                      (incf i))
                                     ((find ch "%#")
                                      (write-string (ex-pathname ed (string ch)) out) (incf i))
                                     (t (write-char ch out) (incf i))))))))
    (setf (editor-last-shell ed) expanded)
    expanded))

(defun run-shell-capture (command &optional input)
  "Run COMMAND with the shell, returning its output (stdout and stderr) as a string."
  (multiple-value-bind (out err code)
      (uiop:run-program (list (option :shell) "-c" command)
                        :input (and input (make-string-input-stream input))
                        :output :string :error-output :output
                        :ignore-error-status t)
    (declare (ignore err))
    (values out code)))

(defun shell-output-lines (output)
  (let ((lines (split-lines output)))
    (if (and lines (string= (car (last lines)) "")) (butlast lines) lines)))

(defun filter-lines (ed l1 l2 command)
  "Replace lines L1..L2 with the output of COMMAND run on them."
  (let* ((b (editor-buffer ed))
         (input (concatenate 'string (lines-text b l1 l2) (string #\Newline)))
         (output (run-shell-capture command input))
         (lines (shell-output-lines output)))
    (if lines
        (buffer-replace b (line-start b l1) (line-end b l2) (join-lines lines))
        (delete-lines ed l1 l2))
    (goto-line-first-nonblank ed (min l1 (last-line b)))
    (report-lines ed (max (length lines) (1+ (- l2 l1))) "filtered")))

(defun run-shell-command (ed command)
  "Run COMMAND interactively on the terminal, or capture its output when headless."
  (if (editor-shell-fn ed)
      (funcall (editor-shell-fn ed) command)
      (show-lines ed (shell-output-lines (run-shell-capture command)))))

;;; Files and quitting

(defun check-can-abandon (ed inv)
  "Refuse to take a modified buffer out of its window, unless it stays visible or 'hidden' is set."
  (unless (or (exinv-bang inv) (can-abandon-p ed))
    (ex-error "No write since last change (add ! to override)")))

(defun call-with-buffer (ed b fn)
  "Call FN with B as the current buffer, then put everything back."
  (let ((cur (editor-buffer ed)))
    (if (eq cur b)
        (funcall fn)
        (let ((l (cursor-line ed)) (c (cursor-col ed)) (top (window-top ed)) (left (window-leftcol ed)))
          (unwind-protect
               (progn (setf (editor-buffer ed) b (cursor-line ed) 0 (cursor-col ed) 0)
                      (funcall fn))
            (setf (editor-buffer ed) cur (cursor-line ed) l (cursor-col ed) c
                  (window-top ed) top (window-leftcol ed) left))))))

(defun write-all-buffers (ed)
  "Write every modified file buffer."
  (dolist (b (file-buffers ed))
    (when (buffer-modified-p b)
      (unless (buffer-pathname b) (ex-error "No file name for buffer ~D" (buffer-number b)))
      (call-with-buffer ed b (lambda () (execute-ex-line ed "w" :record nil))))))

(defun leave-window-or-quit (ed inv)
  "What :q does once the current buffer is dealt with: close the window, or quit from the last one."
  (if (rest (editor-windows ed))
      (close-window ed)
      (progn (check-other-buffers ed inv)
             (quit-editor ed))))

(defun check-unmodified (ed inv)
  (when (and (buffer-modified-p (editor-buffer ed)) (file-buffer-p (editor-buffer ed))
             (not (exinv-bang inv)))
    (ex-error "No write since last change (add ! to override)")))

(defun write-command (ed inv &key quit-after)
  (let* ((b (editor-buffer ed))
         (args (exinv-args inv))
         (whole (and (= (exinv-line1 inv) 0) (= (exinv-line2 inv) (last-line b)))))
    ;; From a hex selection, :w FILE writes the selected bytes.
    (when (and *hex-selection* (buffer-hex b) (not quit-after)
               (plusp (length (trim-blanks args))) (not (find (char (trim-blanks args) 0) "!>")))
      (return-from write-command (hex-write-selection ed (file-arg ed args))))
    (cond
      ((and (plusp (length args)) (char= (char args 0) #\!))
       (let ((command (expand-shell-command ed (subseq args 1))))
         (if (editor-shell-fn ed)
             (funcall (editor-shell-fn ed) command
                      (concatenate 'string (lines-text b (exinv-line1 inv) (exinv-line2 inv))
                                   (string #\Newline)))
             (show-lines ed (shell-output-lines
                             (run-shell-capture command
                                                (concatenate 'string (lines-text b (exinv-line1 inv) (exinv-line2 inv))
                                                             (string #\Newline))))))))
      (t
       (let* ((append (string-prefix-p ">>" args))
              (name (file-arg ed (if append (subseq args 2) args)))
              (path (or name (and (buffer-pathname b) (namestring (buffer-pathname b)))
                        (ex-error "No file name")))
              (current (and (buffer-pathname b)
                            (string= path (namestring (buffer-pathname b))))))
         (when (and (option :readonly) current (not (exinv-bang inv)))
           (ex-error "'readonly' option is set (add ! to override)"))
         (when (and name (not current) (not append) (probe-file path) (not (exinv-bang inv)))
           (ex-error "File exists (add ! to override)"))
         (when (and current (not whole) (not append) (not (exinv-bang inv)))
           (ex-error "Use ! to write partial buffer"))
         (when (and current whole (buffer-mtime b) (not (exinv-bang inv))
                    (let ((m (file-mtime path))) (and m (/= m (buffer-mtime b)))))
           (ex-error "File changed since reading it (add ! to override)"))
         (when (and whole (or current (null (buffer-pathname b))))
           (run-hooks ed :buf-write-pre)
           ;; A pre-write hook may change the line count.
           (setf (exinv-line2 inv) (last-line b)))
         (multiple-value-bind (lines bytes)
             (handler-case (write-buffer-lines b path (exinv-line1 inv) (exinv-line2 inv)
                                               :append append :whole whole)
               (error (e) (ex-error "Can't write ~A: ~A" path e)))
           (unless (buffer-pathname b) (setf (buffer-pathname b) (pathname path)))
           (when (and whole (or current (null name) (string= path (namestring (buffer-pathname b)))))
             (mark-buffer-saved b)
             (setf (buffer-mtime b) (file-mtime path))
             ;; What was saved before may have been the last thing reading a private copy.
             (when (buffer-sources b) (collect-buffer-sources ed b))
             ;; A failure to keep undo history is not a failure to write the file.
             (ignore-errors (save-undo-file b)))
           (set-message ed "\"~A\" ~:[~;[New] ~]~D line~:P, ~D byte~:P ~:[written~;appended~]"
                        path nil lines bytes append)
           (when (and whole (string= path (namestring (buffer-pathname b))))
             (run-hooks ed :buf-write-post))))))
    (when quit-after (quit-editor ed))))

(defex "write" (:complete :file :abbrev "w" :args "[file] | >>file | !cmd" :bang t :bar nil :default :all) (ed inv)
  "Write the buffer, or the lines of a range, to its file or to another.
:w >>file adds the lines to the end of a file, and :w !cmd gives them to a
shell command as its input. The file is replaced in one step and keeps its
mode; a symbolic or hard link is written through. ! writes where a check
would refuse. Writing the whole buffer to its own file removes its swap file
and, with 'undofile', saves its undo history beside it. In the history
window, :w alone makes what the window holds the history."
  (write-buffer-or-history ed inv))

(defun write-buffer-or-history (ed inv)
  "Write as :w does: in the history window with no file named, save the history."
  (if (and (history-buffer-p (editor-buffer ed)) (string= (trim-blanks (exinv-args inv)) ""))
      (save-history-window ed)
      (write-command ed inv)))

(defex "wq" (:complete :file :abbrev "wq" :args "[file]" :bang t :default :all) (ed inv)
  "Write the buffer, then close the window or quit.
This is :w followed by :q, in the history window as elsewhere."
  (write-buffer-or-history ed inv)
  (execute-ex-line ed (if (exinv-bang inv) "q!" "q") :record nil))

(defex "wall" (:abbrev "wa" :range :none) (ed inv)
  "Write every buffer that has unsaved changes."
  (write-all-buffers ed))

(defex "wqall" (:abbrev "wqa" :range :none :bang t) (ed inv)
  "Write every buffer that has unsaved changes, then quit."
  (when (or (buffer-modified-p (editor-buffer ed)) (buffer-pathname (editor-buffer ed)))
    (execute-ex-line ed "w" :record nil))
  (write-all-buffers ed)
  (quit-editor ed))

(defex "xit" (:complete :file :abbrev "x" :args "[file]" :bang t :default :all) (ed inv)
  "Write the buffer if it has changed, then close the window or quit (ZZ).
In the history window this saves the history, as :wq does there."
  (when (or (buffer-modified-p (editor-buffer ed)) (plusp (length (exinv-args inv)))
            (history-buffer-p (editor-buffer ed)))
    (write-buffer-or-history ed inv))
  (leave-window-or-quit ed inv))

(defex "xall" (:abbrev "xa" :range :none :bang t) (ed inv)
  "Write every buffer that has unsaved changes, then quit: the same as :wqall."
  (write-all-buffers ed)
  (quit-editor ed))

(defun check-other-buffers (ed inv)
  (let ((other (other-modified-buffer ed)))
    (when (and other (not (exinv-bang inv)))
      (ex-error "No write since last change for ~A (add ! to override)" (buffer-display-name other)))))

(defex "quit" (:abbrev "q" :range :none :bang t) (ed inv)
  "Close the window; from the last window, quit.
A window is not closed if that would hide unsaved changes: the buffer must be
shown in another window, or 'hidden' be set. Quitting is refused while any
buffer has unsaved changes, or files of the argument list have not been
visited. ! discards the changes."
  (when (rest (editor-windows ed))
    ;; Not the last window: closing it loses nothing if the buffer may be hidden.
    (check-can-abandon ed inv)
    (return-from ex (close-window ed)))
  (check-unmodified ed inv)
  (check-other-buffers ed inv)
  (let ((more (- (length (editor-files ed)) (editor-file-index ed) 1)))
    (when (and (plusp more) (not (exinv-bang inv)))
      (setf (editor-file-index ed) (1- (length (editor-files ed))))
      (ex-error "~D more file~:P to edit" more)))
  (quit-editor ed))

(defex "qall" (:abbrev "qa" :range :none :bang t) (ed inv)
  "Quit, whatever windows are open; ! discards unsaved changes in every buffer."
  (check-unmodified ed inv)
  (check-other-buffers ed inv)
  (quit-editor ed))

(defun other-modified-buffer (ed)
  "A modified buffer other than the current one, if any."
  (let ((cur (editor-buffer ed))
        (alt (editor-alternate-buffer ed)))
    (or (find-if (lambda (b) (and (not (eq b cur)) (buffer-modified-p b))) (file-buffers ed))
        (and alt (not (eq alt cur)) (file-buffer-p alt) (buffer-modified-p alt) alt))))

(defex "edit" (:complete :file :abbrev "e" :args "[file | #]" :range :none :bang t) (ed inv)
  "Show a file in this window, loading it if no buffer holds it yet.
A file that is already loaded keeps its cursor and undo history. # is the
alternate file, the one shown before this (^^). :e! reads the current file
again, discarding changes. A file of 8 MB or more is read as it is needed,
not all at once. Leaving a buffer with unsaved changes is refused unless
another window shows it or 'hidden' is set."
  (when (and (string= (trim-blanks (exinv-args inv)) "#") (editor-alternate-buffer ed))
    (unless (eq (buffer-kind (editor-alternate-buffer ed)) :file)
      (return-from ex (switch-to-buffer ed (editor-alternate-buffer ed))))
    (check-can-abandon ed inv)
    (return-from ex (show-file-buffer ed (editor-alternate-buffer ed))))
  (when (not (eq (buffer-kind (editor-buffer ed)) :file))
    ;; Leaving the REPL, help or a list for a file: its buffer is in the buffer list or is loaded.
    (let ((name (file-arg ed (exinv-args inv))))
      (unless name (ex-error "No file name"))
      (return-from ex (edit-file ed name))))
  (let ((name (file-arg ed (exinv-args inv)))
        (b (editor-buffer ed)))
    (cond ((and name (buffer-pathname b) (string= name (namestring (buffer-pathname b))) (not (exinv-bang inv))
                (not (buffer-modified-p b)))
           (file-info-message ed))
          ((or (null name) (buffer-visits-p b name))
           ;; Reloading this buffer's file throws its changes away.
           (check-unmodified ed inv)
           (edit-file ed (or name (and (buffer-pathname b) (namestring (buffer-pathname b)))
                             (ex-error "No file name"))))
          (t
           (check-can-abandon ed inv)
           (edit-file ed name :discard (exinv-bang inv))))))

(defex "file" (:complete :file :abbrev "f" :args "[name]" :range :none) (ed inv)
  "Show the file's name, length and whether it is modified (^G); with a name, rename the buffer."
  (let ((name (file-arg ed (exinv-args inv))))
    (when name
      (setf (editor-alternate-file ed) (buffer-pathname (editor-buffer ed))
            (buffer-pathname (editor-buffer ed)) (pathname name)
            (buffer-saved-text (editor-buffer ed)) nil))
    (file-info-message ed)))

(defun goto-file-index (ed inv index)
  (check-can-abandon ed inv)
  (let ((files (editor-files ed)))
    (unless (< -1 index (length files)) (ex-error "No more files"))
    (setf (editor-file-index ed) index)
    (edit-file ed (nth index files) :discard (exinv-bang inv))))

(defex "next" (:abbrev "n" :range :none :bang t) (ed inv)
  "Edit the next file of those named on the command line."
  (let ((args (trim-blanks (exinv-args inv))))
    (if (plusp (length args))
        (progn (check-can-abandon ed inv)
               (setf (editor-files ed) (split-sequence-blanks args))
               (goto-file-index ed inv 0))
        (goto-file-index ed inv (1+ (editor-file-index ed))))))

(defex "previous" (:abbrev "prev" :range :none :bang t) (ed inv)
  "Edit the previous file of those named on the command line."
  (goto-file-index ed inv (1- (editor-file-index ed))))

(defex "Next" (:abbrev "N" :range :none :bang t) (ed inv)
  "Edit the previous file of those named on the command line: the same as :previous."
  (goto-file-index ed inv (1- (editor-file-index ed))))

(defex "rewind" (:abbrev "rew" :range :none :bang t) (ed inv)
  "Edit the first file of those named on the command line."
  (goto-file-index ed inv 0))

(defex "args" (:abbrev "ar" :range :none) (ed inv)
  "Show the files named on the command line, the current one in brackets."
  (let ((files (editor-files ed)))
    (if (null files)
        (set-message ed "No argument list")
        (set-message ed "~{~A~^ ~}"
                     (loop for f in files for i from 0
                           collect (if (= i (editor-file-index ed)) (format nil "[~A]" f) f))))))

(defun split-sequence-blanks (string)
  (loop with i = 0 with n = (length string)
        do (setf i (skip-blanks string i))
        while (< i n)
        collect (let ((j (or (position-if #'blankp string :start i) n)))
                  (prog1 (subseq string i j) (setf i j)))))

(defex "read" (:complete :file :abbrev "r" :args "file | !cmd" :zero t :bar nil) (ed inv)
  "Insert a file, or the output of a shell command (:r !cmd), below the line.
:0r inserts above the first line."
  (let* ((args (exinv-args inv))
         (b (editor-buffer ed))
         (after (exinv-line2 inv))
         (text (if (and (plusp (length args)) (char= (char args 0) #\!))
                   (join-lines (shell-output-lines
                                (run-shell-capture (expand-shell-command ed (subseq args 1)))))
                   (let ((name (or (file-arg ed args)
                                   (and (buffer-pathname b) (namestring (buffer-pathname b)))
                                   (ex-error "No file name"))))
                     (unless (probe-file name) (ex-error "Can't open file ~A" name))
                     (nth-value 0 (file-text-to-buffer-text
                                   (decode-text (read-file-octets name))))))))
    (if (minusp after)
        (buffer-replace b 0 0 (concatenate 'string text (string #\Newline)))
        (buffer-replace b (line-end b after) (line-end b after)
                        (concatenate 'string (string #\Newline) text)))
    (goto-line-first-nonblank ed (1+ after))))

(defex "cd" (:complete :file :args "[dir]" :range :none) (ed inv)
  "Change the working directory; without a name, to your home directory."
  (let* ((args (trim-blanks (exinv-args inv)))
         (dir (if (string= args "") (namestring (user-homedir-pathname)) (expand-tilde args))))
    (handler-case
        (progn (sb-posix:chdir dir)
               (setf *default-pathname-defaults* (uiop:ensure-directory-pathname (sb-posix:getcwd)))
               (set-message ed "~A" (sb-posix:getcwd)))
      (error () (ex-error "Can't find directory \"~A\"" dir)))))

(defex "pwd" (:range :none) (ed inv)
  "Show the working directory."
  (set-message ed "~A" (sb-posix:getcwd)))

;;; Line editing

(defex "delete" (:abbrev "d" :args "[register] [count]") (ed inv)
  "Delete the lines into a register.
A count deletes that many lines from the last line of the range."
  (multiple-value-bind (reg count) (ex-count-args inv)
    (multiple-value-bind (l1 l2) (ex-count-range ed inv count)
      (let ((b (editor-buffer ed)))
        (register-store ed reg (lines-text b l1 l2) t :kind :delete)
        (delete-lines ed l1 l2)
        (report-lines ed (1+ (- l2 l1)) "fewer")))))

(defex "yank" (:abbrev "y" :args "[register] [count]") (ed inv)
  "Copy the lines into a register, without changing them.
A count copies that many lines from the last line of the range."
  (multiple-value-bind (reg count) (ex-count-args inv)
    (multiple-value-bind (l1 l2) (ex-count-range ed inv count)
      (register-store ed reg (lines-text (editor-buffer ed) l1 l2) t)
      (report-lines ed (1+ (- l2 l1)) "yanked"))))

(defex "put" (:abbrev "pu" :args "[register]" :range :line :zero t :bang t) (ed inv)
  "Put a register's text below the line; ! puts it above.
:0put puts it above the first line."
  (let* ((args (trim-blanks (exinv-args inv)))
         (reg (and (plusp (length args)) (char args 0)))
         (r (or (register-get ed reg) (ex-error "Nothing in register ~A" (or reg "\""))))
         (b (editor-buffer ed))
         (line (if (exinv-bang inv) (1- (exinv-line2 inv)) (exinv-line2 inv))))
    (if (minusp line)
        (buffer-replace b 0 0 (concatenate 'string (reg-text r) (string #\Newline)))
        (buffer-replace b (line-end b line) (line-end b line)
                        (concatenate 'string (string #\Newline) (reg-text r))))
    (goto-line-first-nonblank ed (+ line (count #\Newline (reg-text r)) 1))))

(defun ex-target-line (ed inv)
  "Parse the destination address of :m / :co. Returns a 0-based line, -1 for 0."
  (let ((target (nth-value 0 (parse-address ed (exinv-args inv) 0))))
    (unless target (ex-error "Destination address required"))
    (unless (<= 0 target (line-count (editor-buffer ed))) (ex-error "Invalid address"))
    (1- target)))

(defun insert-lines-after (ed line text)
  (let ((b (editor-buffer ed)))
    (if (minusp line)
        (buffer-replace b 0 0 (concatenate 'string text (string #\Newline)))
        (buffer-replace b (line-end b line) (line-end b line)
                        (concatenate 'string (string #\Newline) text)))))

(defex "move" (:abbrev "m" :args "address") (ed inv)
  "Move the lines to below the line of an address; :m0 moves them to the top."
  (let* ((b (editor-buffer ed))
         (l1 (exinv-line1 inv)) (l2 (exinv-line2 inv))
         (target (ex-target-line ed inv))
         (n (1+ (- l2 l1))))
    (when (and (>= target l1) (< target l2)) (ex-error "Can't move lines into themselves"))
    (if (= target l2)
        (goto-line-first-nonblank ed l2)
        (let ((text (lines-text b l1 l2)))
          (if (> target l2)
              (progn (insert-lines-after ed target text)
                     (delete-lines ed l1 l2)
                     (goto-line-first-nonblank ed target))
              (progn (delete-lines ed l1 l2)
                     (insert-lines-after ed target text)
                     (goto-line-first-nonblank ed (+ target n))))
          (report-lines ed n "moved")))))

(defex "copy" (:abbrev "co" :args "address") (ed inv)
  "Copy the lines to below the line of an address; :co0 copies them to the top."
  (let* ((text (lines-text (editor-buffer ed) (exinv-line1 inv) (exinv-line2 inv)))
         (target (ex-target-line ed inv)))
    (insert-lines-after ed target text)
    (goto-line-first-nonblank ed (+ target 1 (- (exinv-line2 inv) (exinv-line1 inv))))))

(defex "t" (:abbrev "t" :args "address") (ed inv)
  "Copy the lines to below the line of an address: the same as :copy."
  (funcall (excmd-fn (find-ex-command "copy")) ed inv))

(defex "join" (:abbrev "j" :args "[count]" :bang t) (ed inv)
  "Join the lines into one, with one space between; ! adds and removes no spaces.
A count joins that many lines from the last line of the range."
  (multiple-value-bind (reg count) (ex-count-args inv)
    (declare (ignore reg))
    (let* ((l1 (exinv-line1 inv))
           (l2 (if count (+ (exinv-line2 inv) count -1)
                   (if (= (exinv-naddr inv) 2) (exinv-line2 inv) (1+ l1))))
           (l2 (min l2 (last-line (editor-buffer ed)))))
      (when (> l2 l1)
        (join-lines-at ed l1 (1+ (- l2 l1)) :spaces (not (exinv-bang inv)))))))

(defun ex-shift (ed inv amount)
  (let* ((args (exinv-args inv))
         (extra (length (string-right-trim "0123456789 " args)))
         (amount (* amount (1+ (count-if (lambda (c) (find c "<>")) args :end extra))))
         (count (parse-integer args :start extra :junk-allowed t)))
    (multiple-value-bind (l1 l2) (ex-count-range ed inv count)
      (shift-lines ed l1 l2 amount))))

(defex ">" (:args "[count]") (ed inv)
  "Shift the lines right by 'shiftwidth'; :>> shifts twice as far.
A count shifts that many lines from the last line of the range."
  (ex-shift ed inv 1))
(defex "<" (:args "[count]") (ed inv)
  "Shift the lines left by 'shiftwidth'; :<< shifts twice as far."
  (ex-shift ed inv -1))

(defex "mark" (:abbrev "ma" :args "letter" :range :line) (ed inv)
  "Set the mark named by a letter on the line; ' and ` go to it."
  (let ((args (trim-blanks (exinv-args inv))))
    (unless (and (= (length args) 1) (or (alpha-char-p (char args 0)) (find (char args 0) "'`")))
      (ex-error "Argument required"))
    (set-mark (editor-buffer ed) (if (char= (char args 0) #\`) #\' (char args 0))
              (line-start (editor-buffer ed) (exinv-line2 inv)))))

(defex "k" (:args "letter" :range :line) (ed inv)
  "Set the mark named by a letter on the line: the same as :mark, and :ka needs no space."
  (funcall (excmd-fn (find-ex-command "mark")) ed inv))

(defex "undo" (:abbrev "u" :range :none) (ed inv)
  "Undo the last change (u)."
  (undo ed))
(defex "redo" (:abbrev "red" :range :none) (ed inv)
  "Redo the change last undone (^R)."
  (redo ed))

;;; Printing

(defun print-lines (ed inv style)
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (reg count) (ex-count-args inv)
      (declare (ignore reg))
      (multiple-value-bind (l1 l2) (ex-count-range ed inv count)
        (show-lines ed (loop for l from l1 to l2
                             for s = (line-text b l)
                             collect (ecase style
                                       (:print s)
                                       (:number (format nil "~6D  ~A" (1+ l) s))
                                       (:list (concatenate 'string
                                                           (with-output-to-string (out)
                                                             (loop for ch across s
                                                                   do (cond ((char= ch #\Tab) (write-string "^I" out))
                                                                            ((< (char-code ch) 32) (format out "^~C" (code-char (+ 64 (char-code ch)))))
                                                                            ((char= ch #\$) (write-string "\\$" out))
                                                                            (t (write-char ch out)))))
                                                           "$")))))
        (goto-line-first-nonblank ed l2)))))

(defex "print" (:abbrev "p" :args "[count]") (ed inv)
  "Show the lines below the window.
A count shows that many lines from the last line of the range."
  (print-lines ed inv :print))
(defex "number" (:abbrev "nu" :args "[count]") (ed inv)
  "Show the lines with their line numbers."
  (print-lines ed inv :number))
(defex "#" (:args "[count]") (ed inv)
  "Show the lines with their line numbers: the same as :number."
  (print-lines ed inv :number))
(defex "list" (:abbrev "l" :args "[count]") (ed inv)
  "Show the lines with each tab as ^I and a $ at each end."
  (print-lines ed inv :list))

(defex "=" (:default :last) (ed inv)
  "Show the number of the line an address names; without one, of the last line."
  (set-message ed "~D" (1+ (exinv-line2 inv))))

;;; Substitute

(defun parse-delimited-args (args)
  "Split \"/pat/rep/flags\" into (values pattern replacement flags delimiter)."
  (let ((delim (char args 0)))
    (when (or (alphanumericp delim) (find delim "\\\"| "))
      (ex-error "Regular expressions can't be delimited by letters"))
    (let* ((e1 (find-delimited args 1 delim))
           (pat (unescape-delimiter (subseq args 1 (or e1 (length args))) delim)))
      (if (null e1)
          (values pat nil "" delim)
          (let* ((e2 (find-delimited args (1+ e1) delim))
                 (rep (subseq args (1+ e1) (or e2 (length args)))))
            (values pat (unescape-delimiter rep delim)
                    (if e2 (subseq args (1+ e2)) "")
                    delim))))))

(defun expand-replacement (rep string start end rs re)
  "Build the replacement for one match: & \\0-\\9 \\u \\l \\U \\L \\E \\r \\n \\t."
  (let ((out (make-string-output-stream))
        (one-shot nil) (range-case nil)
        (n (length rep)) (i 0))
    (labels ((put-char (ch)
               (let ((ch (cond (one-shot (prog1 (if (eq one-shot :up) (char-upcase ch) (char-downcase ch))
                                           (setf one-shot nil)))
                               ((eq range-case :up) (char-upcase ch))
                               ((eq range-case :down) (char-downcase ch))
                               (t ch))))
                 (write-char ch out)))
             (put-string (s) (loop for ch across s do (put-char ch)))
             (group (k)
               (if (zerop k)
                   (put-string (subseq string start end))
                   (let ((gs (and (< (1- k) (length rs)) (aref rs (1- k)))))
                     (when gs (put-string (subseq string gs (aref re (1- k)))))))))
      (loop while (< i n) do
        (let ((ch (char rep i)))
          (cond
            ((and (char= ch #\\) (< (1+ i) n))
             (let ((c (char rep (1+ i))))
               (incf i 2)
               (case c
                 ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) (group (digit-char-p c)))
                 ((#\n #\r) (write-char #\Newline out))
                 (#\t (put-char #\Tab))
                 (#\u (setf one-shot :up))
                 (#\l (setf one-shot :down))
                 (#\U (setf range-case :up))
                 (#\L (setf range-case :down))
                 ((#\E #\e) (setf range-case nil))
                 (t (put-char c)))))
            ((and (char= ch #\&) (option :magic)) (group 0) (incf i))
            ((char= ch +cr+) (write-char #\Newline out) (incf i))
            (t (put-char ch) (incf i))))))
    (get-output-stream-string out)))

(defun expand-tilde-replacement (ed rep)
  "Replace ~ (magic) or \\~ (nomagic) in REP with the previous replacement."
  (let ((prev (or (editor-last-replacement ed) "")))
    (with-output-to-string (out)
      (loop with i = 0 while (< i (length rep))
            do (let ((ch (char rep i)))
                 (cond ((and (char= ch #\\) (< (1+ i) (length rep)))
                        (if (and (char= (char rep (1+ i)) #\~) (not (option :magic)))
                            (write-string prev out)
                            (progn (write-char ch out) (write-char (char rep (1+ i)) out)))
                        (incf i 2))
                       ((and (char= ch #\~) (option :magic)) (write-string prev out) (incf i))
                       (t (write-char ch out) (incf i))))))))

(defun parse-sub-flags (flags)
  "Returns (values flag-chars count)."
  (let* ((i (or (position-if-not (lambda (c) (find c "&cegiInp#l")) flags) (length flags)))
         (count (parse-integer flags :start i :junk-allowed t)))
    (values (subseq flags 0 i) count)))

(defun confirm-substitution (ed line start end rep-preview)
  "Ask y/n/a/q/l for one match. Returns :yes :no :all :quit :last."
  (setf (editor-confirm-match ed) (list line start end))
  (set-cursor ed line start)
  (set-message ed "replace with ~A (y/n/a/q/l)?" rep-preview)
  (unwind-protect
       (loop
         (let ((k (next-key ed)))
           (case k
             (#\y (return :yes)) (#\n (return :no)) (#\a (return :all))
             (#\l (return :last))
             (t (when (or (eql k #\q) (eql k +esc+)) (return :quit))))))
    (setf (editor-confirm-match ed) nil
          (editor-message ed) nil)))

(defun substitute-lines (ed l1 l2 pattern replacement flags count)
  (let* ((b (editor-buffer ed))
         (l1 (if count (exinv-clamp ed l2) l1))
         (l2 (if count (min (last-line b) (+ l2 count -1)) l2))
         (global (find #\g flags))
         (confirm (find #\c flags))
         (report-only (find #\n flags))
         (quiet-fail (find #\e flags))
         (*last-replacement* (editor-last-replacement ed))
         (scanner (let ((*last-replacement* (editor-last-replacement ed)))
                    (cond ((find #\i flags) (cl-ppcre:create-scanner (vi-regex-to-ppcre pattern) :case-insensitive-mode t))
                          ((find #\I flags) (cl-ppcre:create-scanner (vi-regex-to-ppcre pattern)))
                          (t (compile-pattern pattern)))))
         (subs 0) (lines-changed 0) (last-changed nil) (all nil) (quit nil)
         (line l1) (end-line l2))
    (unless confirm
      (return-from substitute-lines
        (substitute-lines-bulk ed l1 l2 scanner pattern replacement flags)))
    (loop while (and (<= line end-line) (not quit)) do
      (poll-interrupt)
      (let* ((s (line-text b line))
             (matches (line-matches scanner s :first-only (not global)))
             (out (make-string-output-stream))
             (pos 0) (changed nil))
        (dolist (m matches)
          (destructuring-bind (ms me rs re) m
            (when quit (return))
            (let ((rep (expand-replacement replacement s ms me rs re))
                  (do-it t))
              (when (and confirm (not all))
                (case (confirm-substitution ed line ms me rep)
                  (:no (setf do-it nil))
                  (:all (setf all t))
                  (:quit (setf quit t do-it nil))
                  (:last (setf quit t))))
              (when do-it
                (incf subs)
                (write-string s out :start pos :end ms)
                (write-string rep out)
                (setf pos me changed t)))))
        (when (and changed (not report-only))
          (write-string s out :start pos)
          (let ((new (get-output-stream-string out)))
            (buffer-replace b (line-start b line) (line-end b line) new)
            (let ((added (count #\Newline new)))
              (incf line added)
              (incf end-line added))))
        (when changed (incf lines-changed) (setf last-changed line))
        (incf line)))
    (finish-substitute ed pattern subs lines-changed last-changed
                       :quiet (or quiet-fail confirm) :report-only report-only)))

(defun finish-substitute (ed pattern subs lines-changed last-changed &key quiet report-only)
  (cond ((zerop subs)
         (unless quiet (ex-error "Pattern not found: ~A" pattern)))
        (report-only
         (set-message ed "~D match~:[es~;~] on ~D line~:P" subs (= subs 1) lines-changed))
        (t
         (goto-line-first-nonblank ed last-changed)
         (when (> subs (option :report))
           (set-message ed "~D substitution~:P on ~D line~:P" subs lines-changed)))))

(defparameter +substitute-batch-chars+ 262144
  "The non-interactive :s replaces about this much text at a time.")

(defun substitute-lines-bulk (ed l1 l2 scanner pattern replacement flags)
  "Non-interactive :s. Reads L1..L2 in one pass over the text as it was, and
replaces it a batch of lines at a time, so that a substitute over a huge range
never holds the whole of it; marks on the range are put back on their lines."
  (let* ((b (editor-buffer ed))
         (global (find #\g flags))
         (report-only (find #\n flags))
         (range-start (line-start b l1))
         ;; Marks in the range, and the lines they must come back to.
         (saved (unless report-only
                  (loop with range-end = (line-end b l2)
                        for tr in (buffer-trackers b)
                        when (and (tracker-valid tr) (<= range-start (tracker-offset tr) range-end))
                          collect (multiple-value-bind (l c) (offset-pos b (tracker-offset tr))
                                    (list tr l c)))))
         (line-map (make-hash-table))
         (out (make-string-output-stream))
         (batch-start range-start)      ; where the batch begins in the buffer as it is now
         (batch-old 0)                  ; characters of old text in the batch
         (batch-new 0)
         (batch-lines 0)
         (batch-changed nil)
         (first-change nil)
         (subs 0) (lines-changed 0) (last-changed nil) (new-line l1))
    (dolist (entry saved) (setf (gethash (second entry) line-map) t))
    (flet ((flush ()
             (when (plusp batch-lines)
               (let ((new (get-output-stream-string out)))
                 (when (and batch-changed (not report-only))
                   (unless first-change (setf first-change batch-start))
                   (buffer-replace b batch-start (+ batch-start batch-old) new))
                 ;; Past the batch and the newline that follows it.
                 (incf batch-start (1+ (if (and batch-changed (not report-only)) (length new) batch-old))))
               (setf batch-old 0 batch-new 0 batch-lines 0 batch-changed nil))))
      (map-lines b
                 (lambda (line s)
                   (when (gethash line line-map) (setf (gethash line line-map) new-line))
                   (when (plusp batch-lines)
                     (write-char #\Newline out)
                     (incf batch-old)
                     (incf batch-new))
                   (incf batch-lines)
                   (incf batch-old (length s))
                   (let ((matches (line-matches scanner s :first-only (not global)))
                         (pos 0) (added 0))
                     (if (null matches)
                         (progn (write-string s out) (incf batch-new (length s)))
                         (progn
                           (dolist (m matches)
                             (destructuring-bind (ms me rs re) m
                               (let ((rep (expand-replacement replacement s ms me rs re)))
                                 (incf subs)
                                 (incf added (count #\Newline rep))
                                 (write-string s out :start pos :end ms)
                                 (write-string rep out)
                                 (incf batch-new (+ (- ms pos) (length rep)))
                                 (setf pos me))))
                           (write-string s out :start pos)
                           (incf batch-new (- (length s) pos))
                           (incf lines-changed)
                           (setf batch-changed t
                                 last-changed (+ new-line added))))
                     (incf new-line (1+ added)))
                   (when (>= (max batch-old batch-new) +substitute-batch-chars+) (flush))
                   nil)
                 l1 l2)
      (flush))
    (when first-change
      ;; As after one edit of the whole range.
      (set-mark b #\. range-start)
      (set-mark b #\[ range-start)
      (loop for (tr l c) in saved
            for nl = (gethash l line-map)
            do (setf (tracker-valid tr) t
                     (tracker-offset tr) (+ (line-start b nl) (min c (line-length b nl))))))
    (finish-substitute ed pattern subs lines-changed last-changed
                       :quiet (find #\e flags) :report-only report-only)))

(defun exinv-clamp (ed line)
  (max 0 (min line (last-line (editor-buffer ed)))))

(defun run-substitute (ed inv &key use-search keep-flags)
  (let* ((args (exinv-args inv))
         (last (editor-last-substitute ed)))
    (multiple-value-bind (pattern replacement flags)
        (if (and (plusp (length args))
                 (not (alphanumericp (char args 0)))
                 (not (find (char args 0) "&\"| ")))
            (parse-delimited-args args)
            (progn
              (unless last (ex-error "No previous substitute regular expression"))
              (values (first last) (second last)
                      (concatenate 'string (if (or keep-flags (string-prefix-p "&" args)) (third last) "")
                                   (string-left-trim "&" args)))))
      (when (and (plusp (length args)) (not replacement) (not (alphanumericp (char args 0))))
        (setf replacement ""))
      (when (string= pattern "")
        (setf pattern (or (editor-last-search ed) (ex-error "No previous regular expression"))))
      (when use-search
        (setf pattern (or (editor-last-search ed) (ex-error "No previous regular expression"))))
      (let ((replacement (if (string= replacement "%")
                             (or (editor-last-replacement ed) "")
                             (expand-tilde-replacement ed (or replacement "")))))
        (multiple-value-bind (fl count) (parse-sub-flags flags)
          (let ((fl (if (find #\& fl) (concatenate 'string (remove #\& fl) (if last (third last) "")) fl)))
            (setf (editor-last-substitute ed) (list pattern replacement (remove #\c fl))
                  (editor-last-replacement ed) replacement)
            (set-last-search ed pattern (editor-last-search-dir ed))
            (substitute-lines ed (exinv-line1 inv) (exinv-line2 inv) pattern replacement fl count)))))))

(defex "substitute" (:abbrev "s" :args "/pattern/replacement/[flags] [count]") (ed inv)
  "Replace what matches a pattern in the lines with other text.
In the replacement & is what matched, \\1 to \\9 its groups, \\u and \\l change
the case of the next character, \\U and \\L of everything up to \\E, \\r is a
line break and ~ the last replacement. Flags: g every match on a line, not
only the first; c ask about each; i and I ignore or respect case; n count the
matches and change nothing; e no error when nothing matches; & the flags of
the last :s as well. A count takes that many lines from the last line of the
range. :s alone repeats the last substitute. With 'inccommand' the window
shows the result as the command is typed. It is one undo step."
  (run-substitute ed inv))
(defex "&" (:args "[flags] [count]") (ed inv)
  "Repeat the last :s on the lines, with new flags if any are given; && keeps its flags."
  (run-substitute ed (progn (setf (exinv-args inv) (concatenate 'string "&" (exinv-args inv))) inv)))
(defex "~" (:args "[flags] [count]") (ed inv)
  "Repeat the last :s with the pattern last searched for in place of its own."
  (run-substitute ed inv :use-search t :keep-flags t))

;;; Global

(defun run-global (ed l1 l2 pattern command invert)
  (let* ((b (editor-buffer ed))
         (scanner (editor-scanner ed pattern))
         (lines '())
         (command (if (string= (trim-blanks command) "") "p" command)))
    (map-lines b (lambda (l text)
                   (when (if (first-match-after scanner text -1) (not invert) invert)
                     (push l lines))
                   nil)
               l1 l2)
    (when (null lines)
      (if invert
          (progn (set-message ed "Pattern found in every line: ~A" pattern)
                 (return-from run-global))
          (ex-error "Pattern not found: ~A" pattern)))
    (let ((ts (add-tracker-set b (mapcar (lambda (l) (line-start b l)) (nreverse lines))))
          (commands (split-global-commands command)))
      (unwind-protect
           (dotimes (k (ts-size ts))
             (check-interrupt)
             (when (and (ts-valid-p ts k) (eq b (editor-buffer ed)))
               (setf (cursor-line ed) (offset-line b (min (ts-offset ts k) (buffer-length b)))
                     (cursor-col ed) 0)
               (dolist (cmd commands)
                 (execute-ex-line ed cmd :record nil))))
        (remove-tracker-set b ts)))))

(defun split-global-commands (command)
  "Commands of :g are separated by | (a normal command takes the rest)."
  (let ((s (string-left-trim " 	:" command)))
    (if (or (string-prefix-p "norm" s) (string-prefix-p "g" s) (string-prefix-p "v" s))
        (list s)
        (loop with rest = s
              while rest
              collect (multiple-value-bind (a r) (split-bar rest) (setf rest r) a)))))

(defun global-command (ed inv invert)
  (let ((args (exinv-args inv)))
    (when (zerop (length args)) (ex-error "Regular expression missing from :g"))
    (let* ((delim (char args 0))
           (e (find-delimited args 1 delim))
           (pat (unescape-delimiter (subseq args 1 (or e (length args))) delim))
           (pat (if (string= pat "") (or (editor-last-search ed) (ex-error "No previous regular expression")) pat))
           (cmd (if e (subseq args (1+ e)) "")))
      (set-last-search ed pat :forward)
      (run-global ed (exinv-line1 inv) (exinv-line2 inv) pat cmd
                  (if (exinv-bang inv) (not invert) invert)))))

(defex "global" (:abbrev "g" :args "/pattern/ command" :bang t :bar nil :default :all) (ed inv)
  "Run an ex command on every line that matches a pattern; ! on every line that does not.
The lines are found first and then the command is run on each, so :g/x/d
and :g/x/m0 do what they say. Without a command the lines are shown. Commands
are separated by |. Without a range it is the whole buffer, and all of it is
one undo step."
  (global-command ed inv nil))

(defex "vglobal" (:abbrev "v" :args "/pattern/ command" :bar nil :default :all) (ed inv)
  "Run an ex command on every line that does not match a pattern: the same as :g!."
  (global-command ed inv t))

;;; :normal

(defun run-keys-to-completion (ed keys &key noremap)
  (let ((src (push-keys ed keys :noremap noremap :barrier t)))
    (unwind-protect
         (loop while (and (member src (editor-sources ed)) (source-has-keys src))
               do (execute-next-command ed))
      (pop-source ed src))))

(defex "normal" (:abbrev "norm" :args "keys" :bang t :bar nil) (ed inv)
  "Type keys as in normal mode; with a range, on each of its lines.
The cursor begins at the start of each line. Keys are written as in :map:
<Esc> <CR> <C-w>. A command left unfinished is abandoned at the end of the
keys. ! types them without your mappings."
  (let ((keys (parse-key-notation (exinv-args inv))))
    (when keys
      (if (zerop (exinv-naddr inv))
          (run-keys-to-completion ed keys :noremap (exinv-bang inv))
          (let* ((b (editor-buffer ed))
                 (ts (add-tracker-set b (loop for l from (exinv-line1 inv) to (exinv-line2 inv)
                                              collect (line-start b l)))))
            (unwind-protect
                 (dotimes (k (ts-size ts))
                   (check-interrupt)
                   (when (ts-valid-p ts k)
                     (set-cursor ed (offset-line b (min (ts-offset ts k) (buffer-length b))) 0)
                     (run-keys-to-completion ed keys :noremap (exinv-bang inv))))
              (remove-tracker-set b ts)))))))

;;; Options

(defun format-option (o)
  (let ((v (opt-value o)))
    (cond ((boolean-option-p o) (format nil "~:[no~;  ~]~A" v (opt-name o)))
          (t (format nil "  ~A=~A" (opt-name o) v)))))

(defun describe-option (o)
  "An option's value and, beside it, what the option is for."
  (format nil "~A~24T~A" (format-option o) (doc-summary (opt-doc o))))

(defun set-one-option (ed arg)
  (let* ((eq-pos (position-if (lambda (c) (find c "=:")) arg))
         (op (and eq-pos (> eq-pos 0) (find (char arg (1- eq-pos)) "+-^") (char arg (1- eq-pos))))
         (name (subseq arg 0 (if eq-pos (if op (1- eq-pos) eq-pos) (length arg))))
         (value (and eq-pos (subseq arg (1+ eq-pos))))
         (suffix (and (null eq-pos) (plusp (length name)) (find (char name (1- (length name))) "!?&")
                      (char name (1- (length name)))))
         (name (if suffix (subseq name 0 (1- (length name))) name))
         (no (and (string-prefix-p "no" name) (not (find-option name)) (find-option (subseq name 2))))
         (inv (and (string-prefix-p "inv" name) (not (find-option name)) (find-option (subseq name 3))))
         (o (or (find-option name) no inv (ex-error "Unknown option: ~A" name))))
    (cond (value
           (when (boolean-option-p o) (ex-error "Invalid argument: ~A" arg))
           (let ((v (if (subtypep (opt-type o) 'integer)
                        (or (parse-integer value :junk-allowed t) (ex-error "Number required after =: ~A" arg))
                        value)))
             (setf (option (opt-name o))
                   (case op
                     (#\+ (if (integerp v) (+ (opt-value o) v) (concatenate 'string (opt-value o) v)))
                     (#\- (if (integerp v) (- (opt-value o) v) (opt-value o)))
                     (#\^ (if (integerp v) (* (opt-value o) v) (concatenate 'string v (opt-value o))))
                     (t v)))))
          ((eql suffix #\?) (show-lines ed (list (describe-option o))))
          ((eql suffix #\&) (setf (option (opt-name o)) (opt-default o)))
          ((or (eql suffix #\!) inv)
           (unless (boolean-option-p o) (ex-error "Invalid argument: ~A" arg))
           (setf (opt-value o) (not (opt-value o))))
          (no
           (unless (boolean-option-p o) (ex-error "Invalid argument: ~A" arg))
           (setf (opt-value o) nil))
          ((boolean-option-p o) (setf (opt-value o) t))
          (t (show-lines ed (list (describe-option o)))))
    (when (member (opt-name o) '("number" "list" "wrap" "tabstop" "hlsearch") :test #'string=)
      (setf (editor-redraw-full ed) t))))

(defun split-set-arguments (string)
  "Split :set arguments at blanks; a backslash keeps the next character (\\ is a space)."
  (let ((out '()) (cur (make-string-output-stream)) (any nil) (i 0) (n (length string)))
    (loop while (< i n) do
      (let ((ch (char string i)))
        (cond ((and (char= ch #\\) (< (1+ i) n))
               (write-char (char string (1+ i)) cur) (setf any t) (incf i 2))
              ((blankp ch)
               (when any (push (get-output-stream-string cur) out) (setf any nil))
               (incf i))
              (t (write-char ch cur) (setf any t) (incf i)))))
    (when any (push (get-output-stream-string cur) out))
    (nreverse out)))

(defex "set" (:complete :option :abbrev "se" :args "[all | option ...]" :range :none) (ed inv)
  "Show or change options.
:set alone shows those that differ from their defaults, :set all every one.
opt turns an option on and noopt off; invopt or opt! turns it over; opt? shows
it and what it is for; opt& gives it its default; opt=value sets it, and opt+=value and
opt-=value add to and take from a number or add to text. Short names work:
:set ts=4 noic."
  (let ((args (split-set-arguments (exinv-args inv))))
    (cond ((null args)
           (show-lines ed (loop for o in *option-list*
                                unless (equal (opt-value o) (opt-default o))
                                  collect (format-option o))))
          ((equal args '("all"))
           (show-lines ed (mapcar #'format-option *option-list*)))
          (t (dolist (a args) (set-one-option ed a))))))

;;; Mappings

(defun map-command (ed inv table noremap)
  (let* ((args (exinv-args inv))
         (split (position-if #'blankp args))
         (lhs (and (plusp (length args)) (subseq args 0 (or split (length args)))))
         (rhs (and split (string-left-trim " 	" (subseq args split)))))
    (cond ((null lhs)
           (show-lines ed (or (loop for m being the hash-values of table
                                    collect (format nil "~A~20T~:[~;* ~]~A"
                                                    (keys-string (mapping-lhs m))
                                                    (mapping-noremap m)
                                                    (keys-string (mapping-rhs m))))
                              (list "No mapping found"))))
          ((null rhs)
           (let ((m (gethash (parse-key-notation lhs) table)))
             (show-lines ed (list (if m (format nil "~A~20T~A" lhs (keys-string (mapping-rhs m)))
                                      "No mapping found")))))
          (t (let ((keys (parse-key-notation lhs)))
               (setf (gethash keys table)
                     (make-mapping :lhs keys :rhs (parse-key-notation rhs) :noremap noremap)))))))

(defun mapping-table (ed inv)
  (if (exinv-bang inv) (editor-insert-maps ed) (editor-normal-maps ed)))

(defex "map" (:args "[lhs [rhs]]" :range :none :bang t :bar nil) (ed inv)
  "Show or define a mapping: keys that are typed as other keys in normal mode.
:map alone lists the mappings, :map LHS shows one, :map LHS RHS defines it.
Keys are written <Esc> <CR> <C-x> <Space> <lt> <Bar>. The keys of RHS are
mapped in turn; :noremap prevents that. ! is for insert mode."
  (map-command ed inv (mapping-table ed inv) nil))

(defex "noremap" (:abbrev "no" :args "[lhs [rhs]]" :range :none :bang t :bar nil) (ed inv)
  "Define a mapping whose result is typed as it is, not mapped again; ! for insert mode."
  (map-command ed inv (mapping-table ed inv) t))

(defex "nnoremap" (:abbrev "nn" :args "[lhs [rhs]]" :range :none :bar nil) (ed inv)
  "Define a normal-mode mapping whose result is not mapped again: the same as :noremap."
  (map-command ed inv (editor-normal-maps ed) t))

(defex "inoremap" (:abbrev "ino" :args "[lhs [rhs]]" :range :none :bar nil) (ed inv)
  "Define an insert-mode mapping whose result is not mapped again: the same as :noremap!."
  (map-command ed inv (editor-insert-maps ed) t))

(defex "imap" (:abbrev "im" :args "[lhs [rhs]]" :range :none :bar nil) (ed inv)
  "Show or define a mapping for insert mode: the same as :map!."
  (map-command ed inv (editor-insert-maps ed) nil))

(defex "unmap" (:abbrev "unm" :args "lhs" :range :none :bang t :bar nil) (ed inv)
  "Remove a mapping; ! removes one of insert mode."
  (let ((keys (parse-key-notation (trim-blanks (exinv-args inv))))
        (table (mapping-table ed inv)))
    (unless (remhash keys table) (ex-error "No such mapping"))))

;;; Recovery

(defex "recover" (:complete :file :abbrev "rec" :args "[file]" :range :none :bang t) (ed inv)
  "Restore the buffer from the swap file an earlier session left for its file.
A swap file is written after 200 changes or 4 seconds without a key, and
when the editor is killed. With a file name, that file is edited first.
lvi -r lists the swap files there are."
  (let ((name (file-arg ed (exinv-args inv))))
    (when name
      (check-can-abandon ed inv)
      (edit-file ed name :discard (exinv-bang inv)))
    (recover-buffer ed)))

(defex "discard" (:abbrev "disc" :range :none) (ed inv)
  "Delete the swap files earlier sessions left for this file.
The private copies of a large file that they need go too. A swap file that
belongs to an lvi still running is left alone."
  (let ((n (discard-stale-swaps ed)))
    (if (zerop n)
        (ex-error "No swap file from an earlier session for ~A" (buffer-display-name (editor-buffer ed)))
        (set-message ed "~D swap file~:P deleted" n))))

(defex "preserve" (:abbrev "pre" :range :none) (ed inv)
  "Write the swap file now, without waiting for 200 changes or an idle moment."
  (let ((path (or (write-swap ed) (ex-error "Cannot write a swap file for this buffer"))))
    (set-message ed "File preserved in ~A" path)))

;;; Abbreviations

(defex "abbreviate" (:abbrev "ab" :args "[word [expansion]]" :range :none :bar nil) (ed inv)
  "Show or define an abbreviation: a word that insert mode replaces as it is typed.
The word is replaced when a character that is not part of a word follows it.
:ab alone lists the abbreviations."
  (let* ((args (trim-blanks (exinv-args inv)))
         (split (position-if #'blankp args))
         (table (editor-abbrevs ed)))
    (cond ((string= args "")
           (show-lines ed (or (loop for k being the hash-keys of table using (hash-value v)
                                    collect (format nil "i  ~A~16T~A" k v))
                              (list "No abbreviation found"))))
          ((null split)
           (let ((v (gethash args table)))
             (show-lines ed (list (if v (format nil "i  ~A~16T~A" args v) "No abbreviation found")))))
          (t (let ((lhs (subseq args 0 split)))
               (unless (every #'word-char-p lhs)
                 (ex-error "Abbreviation must be a keyword: ~A" lhs))
               (setf (gethash lhs table) (string-left-trim " 	" (subseq args split))))))))

(defex "unabbreviate" (:abbrev "una" :args "word" :range :none) (ed inv)
  "Remove an abbreviation."
  (unless (remhash (trim-blanks (exinv-args inv)) (editor-abbrevs ed))
    (ex-error "No such abbreviation")))

;;; Shell, sourcing, misc

(defex "!" (:complete :file :args "command" :bar nil :zero nil) (ed inv)
  "Run a shell command; with a range, replace the lines with what it makes of them.
In the command % is the file's name, # the alternate file's, and ! the last
command run; a backslash before one of them keeps it as it is."
  (let ((command (expand-shell-command ed (exinv-args inv))))
    (if (zerop (exinv-naddr inv))
        (run-shell-command ed command)
        (filter-lines ed (exinv-line1 inv) (exinv-line2 inv) command))))

(defex "shell" (:abbrev "sh" :range :none) (ed inv)
  "Start a shell; leaving it comes back to the editor."
  (run-shell-command ed (or (uiop:getenv "SHELL") (option :shell))))

(defex "suspend" (:abbrev "sus" :range :none :bang t) (ed inv)
  "Suspend the editor and return to the shell (^Z); fg there comes back."
  (if (editor-suspend-fn ed) (funcall (editor-suspend-fn ed)) (ex-error "Cannot suspend")))

(defex "stop" (:abbrev "st" :range :none :bang t) (ed inv)
  "Suspend the editor and return to the shell: the same as :suspend."
  (if (editor-suspend-fn ed) (funcall (editor-suspend-fn ed)) (ex-error "Cannot suspend")))

(defun source-file (ed path)
  (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
    (loop for line = (read-line in nil)
          while line
          do (let ((s (string-left-trim " 	:" line)))
               (unless (or (string= s "") (char= (char s 0) #\"))
                 (execute-ex-line ed s :record nil))))))

(defex "source" (:complete :file :abbrev "so" :args "file" :range :none) (ed inv)
  "Run the ex commands in a file, one to a line.
A line that begins with a double quote is a comment."
  (let ((path (file-arg ed (exinv-args inv))))
    (unless (and path (probe-file path)) (ex-error "Can't open file ~A" path))
    (source-file ed path)))

(defex "nohlsearch" (:abbrev "noh" :range :none) (ed inv)
  "Stop marking the matches of the last search, until the next search."
  (setf (editor-hl-suppressed ed) t))

(defex "version" (:abbrev "ve" :range :none) (ed inv)
  "Show the version of lvi and of the Lisp it runs in."
  (set-message ed "lvi ~A — a vi clone in Common Lisp (~A ~A)"
               (asdf:component-version (asdf:find-system "lvi" nil))
               (lisp-implementation-type) (lisp-implementation-version)))

(defex "lisp" (:args "form" :range :none :bar nil) (ed inv)
  "Evaluate a Lisp form in the editor itself and show its values.
The form is read in package LVI-USER, where *editor* is the editor:
:lisp (option :tabstop). :eval is for the Lisp you are connected to."
  (let ((*package* (find-package '#:lvi-user))
        (*editor* ed))
    (handler-case
        (let ((values (multiple-value-list (eval (read-from-string (exinv-args inv))))))
          (show-lines ed (split-lines (format nil "~{~S~^ ; ~}" values))))
      (error (e) (ex-error "~A" e)))))

(defex "registers" (:abbrev "reg" :range :none) (ed inv)
  "Show the contents of the registers that hold something."
  (show-lines ed (loop for ch across "\"0123456789abcdefghijklmnopqrstuvwxyz-.:/%+"
                       for r = (register-get ed ch)
                       when (and r (plusp (length (reg-text r))))
                         collect (format nil "\"~C   ~A" ch
                                         (let ((t1 (keys-string (map 'list #'decode-key
                                                                     (substitute #\| #\Newline (reg-text r))))))
                                           (subseq t1 0 (min 70 (length t1))))))))

(defex "marks" (:range :none) (ed inv)
  "Show the marks that are set, with their lines."
  (let ((b (editor-buffer ed)))
    (show-lines ed (cons "mark line  col text"
                         (loop for ch across "'abcdefghijklmnopqrstuvwxyz.^[]<>"
                               for off = (get-mark b ch)
                               when off collect
                                 (multiple-value-bind (l c) (offset-pos b off)
                                   (format nil " ~C ~6D ~4D ~A" ch (1+ l) c (line-text b l))))))))
