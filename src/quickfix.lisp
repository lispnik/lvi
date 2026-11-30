;;;; quickfix.lisp — :grep and :make, with their results in the match list
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :grep runs 'grepprg' and :make runs 'makeprg'. Lines of their output that
;;;; name a place in a file (file:line:text or file:line:column:text) become
;;;; the match list that ^] and :xref also fill (tags.lisp), so the same
;;;; commands step through them: :cnext and :cprevious (or :tnext and
;;;; :tprevious), and :clist shows them all in a window where Enter jumps.
;;;;
;;;; The program runs with the editor waiting, and ^C stops it.

(in-package #:lvi)

(defoption grepprg :type string :default "grep -nH" :abbrev "gp"
  :doc "Program for :grep. Its output is read as file:line:text or file:line:column:text.")
(defoption makeprg :type string :default "make" :abbrev "mp"
  :doc "Program for :make.")

;;; Running a program that ^C can stop

(defun run-shell-watched (command)
  "Run COMMAND with the shell and return its output (stdout and stderr) as a
string, and its exit code. The editor waits; ^C ends the program."
  (let* ((process (sb-ext:run-program (option :shell) (list "-c" command)
                                      :search t :wait nil :input nil
                                      :output :stream :error :output))
         (fd (sb-sys:fd-stream-fd (sb-ext:process-output process)))
         (buf (make-array 65536 :element-type '(unsigned-byte 8)))
         (chunks '())
         (done nil))
    (unwind-protect
         (progn
           (loop
             (check-interrupt)
             (when (sb-sys:wait-until-fd-usable fd :input 0.05)
               (let ((n (sb-sys:with-pinned-objects (buf)
                          (sb-unix:unix-read fd (sb-sys:vector-sap buf) (length buf)))))
                 (if (and n (plusp n))
                     (push (subseq buf 0 n) chunks)
                     (return)))))
           (sb-ext:process-wait process)
           (setf done t)
           (values (decode-text (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
                                       (nreverse chunks)))
                   (sb-ext:process-exit-code process)))
      (unless done
        (ignore-errors (sb-ext:process-kill process sb-unix:sigterm)))
      (ignore-errors (sb-ext:process-close process)))))

;;; Reading places out of the output

(defparameter *location-scanner*
  (cl-ppcre:create-scanner "^([^:\\s][^:]*):(\\d+):(?:(\\d+):)?\\s?(.*)$"))

(defun parse-location-line (line known)
  "A LOC if LINE names a line of a file that exists. KNOWN caches which files do."
  (multiple-value-bind (match regs) (cl-ppcre:scan-to-strings *location-scanner* line)
    (when match
      (let* ((file (aref regs 0))
             (path (absolute-namestring file)))
        (when (multiple-value-bind (exists seen) (gethash path known)
                (if seen
                    exists
                    (setf (gethash path known)
                          (and (ignore-errors (probe-file path))
                               (not (uiop:directory-exists-p path))))))
          (let ((text (trim-blanks (aref regs 3))))
            (make-loc :label (if (> (length text) 200) (subseq text 0 200) text)
                      :path path
                      :line (max 0 (1- (parse-integer (aref regs 1))))
                      :col (if (aref regs 2) (max 0 (1- (parse-integer (aref regs 2)))) 0))))))))

(defun output-locations (output)
  (let ((known (make-hash-table :test 'equal)))
    (loop for line in (shell-output-lines output)
          for loc = (parse-location-line (remove #\Return line) known)
          when loc collect loc)))

(defun expand-file-words (ed args)
  "ARGS with a % or # that stands alone replaced by the current or alternate file name."
  (cl-ppcre:regex-replace-all "(?<![^\\s])[%#](?![^\\s])" args
                              (lambda (match &rest ignore)
                                (declare (ignore ignore))
                                (ex-pathname ed match))
                              :simple-calls t))

(defun show-locations (ed locs title list)
  "Make LOCS the match list. Go to the first, or with LIST show them all."
  (set-matches ed locs title)
  (if list
      (show-match-list ed)
      (progn
        (jump-to-match ed 0 :push t)
        (unless (rest locs) (set-message ed "~A (the only one)" (loc-label (first locs)))))))

(defex "grep" (:complete :file :abbrev "gr" :args "pattern [file ...]" :range :none :bang t :bar nil) (ed inv)
  "Run 'grepprg' with the arguments and go to the first place it finds; ! lists the places.
Lines of its output that read file:line:text or file:line:column:text become
the match list. A % alone in the arguments is the current file. ^C stops the
program."
  (let ((args (trim-blanks (exinv-args inv))))
    (when (string= args "") (ex-error "Usage: grep[!] PATTERN [FILE ...]"))
    (let ((command (format nil "~A ~A" (option :grepprg) (expand-file-words ed args))))
      (multiple-value-bind (output code) (run-shell-watched command)
        (let ((locs (output-locations output)))
          (cond (locs
                 (show-locations ed locs (format nil "~A  (~D match~:[es~;~])" command
                                                 (length locs) (= 1 (length locs)))
                                 (exinv-bang inv)))
                ;; grep exits with 1 for no match and more for trouble, which it explains.
                ((and (> code 1) (string/= (trim-blanks output) ""))
                 (ex-error "~A" (first (shell-output-lines output))))
                (t (ex-error "No match: ~A" args))))))))

(defex "make" (:complete :file :abbrev "mak" :args "[arguments]" :range :none :bang t :bar nil) (ed inv)
  "Run 'makeprg' with the arguments and go to the first place its output names; ! lists them.
Lines of its output that read file:line:text become the match list, as for
:grep. ^C stops the program."
  (let* ((args (trim-blanks (exinv-args inv)))
         (command (if (string= args "")
                      (option :makeprg)
                      (format nil "~A ~A" (option :makeprg) (expand-file-words ed args)))))
    (multiple-value-bind (output code) (run-shell-watched command)
      (let ((locs (output-locations output))
            (lines (shell-output-lines output)))
        (cond (locs
               (show-locations ed locs (format nil "~A  (exit ~D, ~D place~:P)" command code (length locs))
                               (exinv-bang inv)))
              ((and (zerop code) (null lines))
               (set-message ed "~A: done" command))
              (t
               ;; Nothing to jump to: show the end of what it said.
               (show-lines ed (append (last lines 20)
                                      (list (format nil "[~A: exit ~D]" command code))))))))))

(defun load-error-file (ed name &key list)
  "Make the places the file NAME names the match list and go to the first, or with LIST show them."
  (let* ((path (expand-tilde name))
         (text (handler-case (decode-text (read-file-octets path))
                 (error () (vi-error "~A: cannot be read" name))))
         (locs (output-locations text)))
    (unless locs (vi-error "~A names no place in a file that exists" name))
    (show-locations ed locs (format nil "~A  (~D place~:P)" name (length locs)) list)))

(defex "cfile" (:complete :file :abbrev "cf" :args "file" :range :none :bang t) (ed inv)
  "Read compiler or grep output from a file and go to the first place it names; ! lists the places.
Lines that read file:line:text or file:line:column:text become the match
list, as for :grep and :make. lvi -q file does this at startup."
  (load-error-file ed (or (file-arg ed (exinv-args inv)) (ex-error "Usage: cfile[!] FILE"))
                   :list (exinv-bang inv)))

;;; The names vi users know for stepping through such a list

(defex "cnext" (:abbrev "cn" :range :none) (ed inv)
  "Go to the next match of the match list.
The list is what :grep, :make, :compile, :sgrep, :xref or a jump to a
definition last found."
  (step-match ed 1))
(defex "cprevious" (:abbrev "cp" :range :none) (ed inv)
  "Go to the previous match of the match list."
  (step-match ed -1))
(defex "cNext" (:abbrev "cN" :range :none) (ed inv)
  "Go to the previous match of the match list: the same as :cprevious."
  (step-match ed -1))

(defun require-matches (ed)
  (or (editor-matches ed) (vi-error "No matches: use :grep, :make, ^], :tag or :xref first")))

(defex "cfirst" (:abbrev "cfir" :range :none) (ed inv)
  "Go to the first match of the match list."
  (require-matches ed)
  (jump-to-match ed 0))

(defex "clast" (:abbrev "cla" :range :none) (ed inv)
  "Go to the last match of the match list."
  (jump-to-match ed (1- (length (require-matches ed)))))

(defex "cc" (:args "[number]" :range :none) (ed inv)
  "Go to a match by its number; without a number, back to the current match."
  (let* ((arg (trim-blanks (exinv-args inv)))
         (n (if (string= arg "")
                (1+ (editor-match-index ed))
                (or (parse-integer arg :junk-allowed t) (ex-error "Usage: cc [number]")))))
    (unless (<= 1 n (length (require-matches ed))) (ex-error "No match ~D" n))
    (jump-to-match ed (1- n))))

(defex "clist" (:abbrev "cl" :range :none) (ed inv)
  "Show the match list in a buffer: Enter on a line goes to that match, ^T comes back."
  (show-match-list ed))
(defex "copen" (:abbrev "cope" :range :none) (ed inv)
  "Show the match list in a buffer: the same as :clist."
  (show-match-list ed))
