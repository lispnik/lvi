;;;; cmdcomplete.lisp — completing what is typed on the : line
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Tab on the : line completes the word before the cursor: the name of an ex
;;;; command, or one of its arguments. What a command's arguments are is said in
;;;; its definition, with DEFEX's :complete: a kind (:file :option :theme :face
;;;; :buffer :help :event), a list of the words there are, or a function of the
;;;; editor, the word so far and the words before it that returns candidates.
;;;; Tab again goes on to the next candidate, ^P back; after the last comes what
;;;; was typed. The candidates still to come are shown after the line.

(in-package #:lvi)

(defstruct (cmdline-completion (:conc-name cc-))
  start          ; where the word begins in the line
  typed          ; what was typed of it
  candidates
  (index -1))

;;; Candidates

(defun starting-with (prefix names)
  "Those of NAMES that begin with PREFIX, in order, without repeats."
  (remove-duplicates (remove-if-not (lambda (n) (string-prefix-p prefix n)) names)
                     :test #'string= :from-end t))

(defun directory-entries (dir)
  "The names in directory DIR, or NIL if it cannot be read."
  (ignore-errors
   (let ((d (sb-posix:opendir dir)) (names '()))
     (unwind-protect
          (loop for e = (sb-posix:readdir d)
                until (sb-alien:null-alien e)
                do (push (sb-posix:dirent-name e) names))
       (sb-posix:closedir d))
     (sort (remove-if (lambda (n) (member n '("." "..") :test #'string=)) names) #'string<))))

(defun directory-name-p (path)
  (ignore-errors (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:stat path)))))

(defun complete-file (word)
  "File names that begin with WORD; a directory ends in a slash, so that Tab goes on into it."
  (let* ((slash (position #\/ word :from-end t))
         (typed-dir (if slash (subseq word 0 (1+ slash)) ""))
         (base (if slash (subseq word (1+ slash)) word))
         (dir (cond ((string= typed-dir "") ".")
                    ((string-prefix-p "~/" typed-dir)
                     (concatenate 'string (namestring (user-homedir-pathname)) (subseq typed-dir 2)))
                    (t typed-dir))))
    (loop for name in (directory-entries dir)
          when (and (string-prefix-p base name)
                    ;; Hidden files only when a dot is typed.
                    (or (string-prefix-p "." base) (not (string-prefix-p "." name))))
            collect (format nil "~A~A~:[~;/~]" typed-dir name
                            (directory-name-p (format nil "~A/~A" dir name))))))

(defun complete-option (word)
  "Option names for :set; after no or inv, the options that are on or off."
  (flet ((names (test) (mapcar #'opt-name (remove-if-not test *option-list*))))
    (cond ((find #\= word) '())
          ((starting-with word (names #'identity)))
          (t (loop for prefix in '("no" "inv")
                   when (string-prefix-p prefix word)
                     return (mapcar (lambda (n) (concatenate 'string prefix n))
                                    (starting-with (subseq word (length prefix))
                                                   (names #'boolean-option-p))))))))

(defun complete-buffer (ed word)
  (starting-with word (loop for b in (file-buffers ed)
                            when (buffer-pathname b)
                              collect (enough-namestring (absolute-namestring (buffer-pathname b))
                                                         (absolute-namestring "")))))

(defparameter *help-sections*
  '("ex" "motions" "operators" "commands" "objects" "visual" "insert" "cmdline" "hexview"
    "structure" "registers" "options" "events" "faces" "themes" "hooks" "startup" "more"))

(defun complete-help (word)
  (starting-with word (append *help-sections*
                              (mapcar (lambda (c) (concatenate 'string ":" (excmd-name c)))
                                      (sort (copy-list *ex-commands*) #'string< :key #'excmd-name))
                              (mapcar #'opt-name *option-list*))))

(defun complete-event (word)
  (starting-with word (mapcar #'second *hook-events*)))

(defun complete-command-name (word)
  "Ex commands whose names begin with WORD: first the one WORD stands for now, then the rest by name."
  (let ((now (and (plusp (length word)) (alpha-char-p (char word 0)) (find-ex-command word)))
        (names (sort (mapcar #'excmd-name
                             (remove-if-not (lambda (c) (alpha-char-p (char (excmd-name c) 0))) *ex-commands*))
                     #'string<)))
    (starting-with word (if (and now (string-prefix-p word (excmd-name now)))
                            (cons (excmd-name now) names)
                            names))))

(defun complete-highlight (ed word before)
  "For :highlight: a face, then what a face can be given."
  (declare (ignore ed))
  (cond ((null before) (starting-with word (mapcar #'face-name *faces*)))
        ((or (string-prefix-p "fg=" word) (string-prefix-p "bg=" word))
         (mapcar (lambda (c) (concatenate 'string (subseq word 0 3) c))
                 (starting-with (subseq word 3) (mapcar #'first *ansi-colours*))))
        (t (starting-with word '("fg=" "bg=" "bold" "italic" "underline" "reverse" "NONE")))))

(defun argument-candidates (ed kind word before)
  "Candidates for WORD, an argument of a command whose :complete is KIND; BEFORE are the words before it."
  (cond ((null kind) '())
        ((consp kind) (starting-with word kind))
        ((keywordp kind)
         (ecase kind
           (:file (complete-file word))
           (:option (complete-option word))
           (:theme (starting-with word (mapcar #'theme-name *themes*)))
           (:face (starting-with word (mapcar #'face-name *faces*)))
           (:buffer (complete-buffer ed word))
           (:help (complete-help word))
           (:event (and (null before) (complete-event word)))))
        (t (funcall kind ed word before))))

(defun skip-ex-range (text)
  "The index in ex line TEXT where the command's name begins, after any range."
  (let ((i 0) (n (length text)))
    (loop while (< i n)
          do (let ((ch (char text i)))
               (cond ((find ch " 	:%,;.$+-0123456789") (incf i))
                     ((and (char= ch #\') (< (1+ i) n)) (incf i 2))
                     (t (return)))))
    i))

(defun cmdline-candidates (ed text)
  "(values start candidates) for the end of ex line TEXT: where the word being
typed begins, and what it could be. No candidates if there is nothing to complete."
  (let* ((n (length text))
         (name-start (skip-ex-range text))
         (name-end (or (position-if-not #'alpha-char-p text :start name-start) n)))
    (cond
      ;; Still in the command's name.
      ((= name-end n)
       (values name-start (complete-command-name (subseq text name-start))))
      (t
       (let* ((def (and (> name-end name-start) (find-ex-command (subseq text name-start name-end))))
              (args-start (if (and (< name-end n) (char= (char text name-end) #\!)) (1+ name-end) name-end))
              (word-start (let ((blank (position-if #'blankp text :from-end t)))
                            (max args-start (if blank (1+ blank) 0))))
              (before (split-sequence-blanks (subseq text args-start word-start))))
         (values word-start
                 (and def (argument-candidates ed (excmd-complete def) (subseq text word-start) before))))))))

;;; The keys

(defun cmdline-complete-step (ed state direction)
  (unless (string= (cl-prompt state) ":") (return-from cmdline-complete-step nil))
  (let ((text (cl-text state))
        (c (cl-completion state)))
    (unless c
      (multiple-value-bind (start candidates) (cmdline-candidates ed (coerce text 'simple-string))
        (unless candidates
          (ring-bell ed)
          (return-from cmdline-complete-step nil))
        (setf c (make-cmdline-completion :start start :typed (subseq text start)
                                         :candidates candidates
                                         :index (if (plusp direction) -1 (length candidates)))
              (cl-completion state) c)))
    (let* ((candidates (cc-candidates c))
           (n (length candidates))
           (index (mod (+ (cc-index c) direction) (1+ n)))
           (word (if (= index n) (cc-typed c) (nth index candidates))))
      (setf (cc-index c) index
            (fill-pointer text) (cc-start c))
      (loop for ch across word do (vector-push-extend ch text))
      (setf (editor-cmdline-hint ed)
            (cond ((= n 1) nil)
                  ((= index n) (format nil "(~D)" n))
                  (t (format nil "(~D of ~D)~{ ~A~}" (1+ index) n
                             (loop for k from 1 to (min 8 (1- n))
                                   collect (nth (mod (+ index k) n) candidates))))))
      ;; A lone candidate is taken: Tab again completes what follows it.
      (when (= n 1) (setf (cl-completion state) nil)))))

(defun cancel-completion (ed state)
  (setf (cl-completion state) nil
        (editor-cmdline-hint ed) nil))

(defcmdline cmdline-complete ("<Tab>") (ed state)
  "Complete the word being typed on the : line; again goes on to the next candidate.
The word is the name of an ex command, or an argument of one: a file name for
:e :w :r and the like, an option for :set, a theme for :colorscheme, a face
for :highlight, a buffer for :b, a topic for :help. A directory is completed
with its slash, so Tab goes on into it. The candidates to come are shown
after the line, and after the last comes what was typed. On the / and ?
lines there is nothing to complete, and Tab is a tab; ^V<Tab> is one on the
: line."
  (if (string= (cl-prompt state) ":")
      (cmdline-complete-step ed state 1)
      (vector-push-extend +tab+ (cl-text state))))

(defcmdline cmdline-complete-next ("<C-n>") (ed state)
  "Complete the word being typed on the : line, as Tab does."
  (cmdline-complete-step ed state 1))

(defcmdline cmdline-complete-previous ("<C-p>") (ed state)
  "Complete the word being typed on the : line with the candidate before; first, with the last."
  (cmdline-complete-step ed state -1))
