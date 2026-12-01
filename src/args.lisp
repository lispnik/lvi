;;;; args.lisp — the options lvi takes on its command line
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; An option is defined with DEFARG, which takes a documentation string as
;;;; every other definition form does and refuses one without it. lvi --help
;;;; and the STARTUP section of :help are written from those strings, so an
;;;; option cannot exist without being listed.
;;;;
;;;; Reading the command line only fills in a STARTUP, a description of what
;;;; is to be done; main.lisp does it.

(in-package #:lvi)

(defstruct startup
  "What the command line asked for."
  (files '())          ; in the order given
  (commands '())       ; ex commands to run once the first file is loaded
  (readonly nil)
  (init :default)      ; :default, a file name, or "NONE"
  (recover nil)
  (swank nil)          ; a port
  (hex nil)
  (stdin nil)          ; the text is on standard input
  (tag nil)
  (errors nil)         ; a file of compiler or grep output
  (windows nil)        ; :stacked or :side: a window for each file
  (noswap nil)
  (follow nil)
  (theme nil)
  (tutor nil)
  (ex nil)
  (list-themes nil))

(defstruct arg
  names                ; the spellings, e.g. ("-h" "--help")
  kind                 ; :flag :value :optional :prefix :rest
  value                ; what --help shows for the value, e.g. "file"
  test                 ; for :optional, true of an argument that is the value
  show                 ; what --help shows instead of the names and value
  doc
  fn)                  ; of the startup and the value

(defvar *args* '() "Every command line option, in the order defined.")

(define-condition arg-error (error)
  ((message :initarg :message :reader arg-error-message))
  (:report (lambda (c stream) (write-string (arg-error-message c) stream))))

(defun arg-error (control &rest args)
  (error 'arg-error :message (apply #'format nil control args)))

(defun register-arg (arg)
  (let ((old (position-if (lambda (a) (and (equal (arg-names a) (arg-names arg))
                                           (eq (arg-kind a) (arg-kind arg))))
                          *args*)))
    (if old
        (setf (nth old *args*) arg)
        (setf *args* (append *args* (list arg))))
    arg))

(defmacro defarg (names (&key value optional prefix rest test show) (startup &optional (val (gensym "VALUE")))
                  &body body)
  "Define a command line option. NAMES is a spelling or a list of them. With
VALUE (a word for --help) the option takes the next argument, or what follows
= in --name=value; with OPTIONAL it takes the next argument only if TEST is
true of it; with PREFIX it is any argument that begins with the name, and the
value is what follows; with REST the value is every argument after it. SHOW
replaces what --help prints for the names. BODY begins with a documentation
string; it is given the STARTUP to fill in and the value."
  (let ((names (if (listp names) names (list names))))
    (multiple-value-bind (doc body)
        (take-docstring (format nil "The command line option ~A" (first names)) body)
      `(register-arg (make-arg :names ',names
                               :kind ,(cond (value :value) (optional :optional) (prefix :prefix)
                                            (rest :rest) (t :flag))
                               :value ,(or value optional prefix rest)
                               :test ,test :show ,show :doc ,doc
                               :fn (lambda (,startup ,val)
                                     (declare (ignorable ,startup ,val))
                                     ,@body))))))

(defun arg-label (arg)
  "How --help names ARG: its spellings and its value."
  (or (arg-show arg)
      (format nil "~{~A~^, ~}~@[ ~A~]" (arg-names arg)
              (case (arg-kind arg)
                (:optional (format nil "[~A]" (arg-value arg)))
                (t (arg-value arg))))))

(defun usage-lines ()
  (cons "usage: lvi [options] [file ...]"
        (loop for arg in *args*
              for label = (arg-label arg)
              collect (if (> (length label) 16)
                          (format nil "  ~A~%~20T~A" label (doc-summary (arg-doc arg)))
                          (format nil "  ~A~20T~A" label (doc-summary (arg-doc arg)))))))

(defun usage ()
  (format t "~{~A~%~}" (usage-lines)))

(defun lvi-version ()
  (or (ignore-errors (asdf:component-version (asdf:find-system "lvi" nil))) "0.1.0"))

;;; Reading the command line

(defun find-arg (word)
  "The option WORD is, and the value written in WORD itself if there is one."
  (flet ((named (name kinds)
           (find-if (lambda (arg)
                      (and (member (arg-kind arg) kinds)
                           (member name (arg-names arg) :test #'string=)))
                    *args*)))
    (let ((exact (named word '(:flag :value :optional :rest)))
          (equals (and (string-prefix-p "--" word) (position #\= word))))
      (cond (exact exact)
            ((and equals (named (subseq word 0 equals) '(:value :optional)))
             (values (named (subseq word 0 equals) '(:value :optional)) (subseq word (1+ equals))))
            (t (dolist (arg *args*)
                 (when (eq (arg-kind arg) :prefix)
                   (let ((name (find-if (lambda (name) (string-prefix-p name word)) (arg-names arg))))
                     (when name (return (values arg (subseq word (length name)))))))))))))

(defun parse-arguments (args)
  "The STARTUP that the words of the command line ARGS describe."
  (let ((st (make-startup)))
    (loop while args do
      (let ((word (pop args)))
        (multiple-value-bind (arg inline) (find-arg word)
          (cond
            ((null arg)
             (when (and (> (length word) 1) (char= (char word 0) #\-))
               (arg-error "unknown option ~A" word))
             (push word (startup-files st)))
            (t
             (funcall (arg-fn arg) st
                      (ecase (arg-kind arg)
                        (:flag nil)
                        (:value (or inline
                                    (if args (pop args) (arg-error "~A needs a value: ~A" word (arg-value arg)))))
                        (:optional (or inline
                                       (and args (funcall (arg-test arg) (first args)) (pop args))))
                        (:prefix inline)
                        (:rest (prog1 args (setf args nil))))))))))
    (setf (startup-files st) (nreverse (startup-files st))
          (startup-commands st) (nreverse (startup-commands st)))
    (when (and (startup-stdin st) (startup-files st))
      (arg-error "- reads the text from standard input: give no file names with it"))
    (when (and (startup-ex st) (startup-stdin st))
      (arg-error "-e reads commands from standard input and - reads the text from it: give one"))
    (when (and (startup-follow st) (startup-stdin st))
      (arg-error "--follow needs a file, not standard input"))
    st))

;;; The options

(defarg "+" () (st)
  "Start at the last line."
  (push "$" (startup-commands st)))

(defarg "+" (:prefix "command" :show "+N, +/pattern, +cmd") (st command)
  "Start at a line, at a match, or with an ex command.
What follows the + is an ex command, run once the first file is loaded: a
number goes to that line and /pattern to the first line that matches."
  (push command (startup-commands st)))

(defarg "-c" (:value "cmd") (st command)
  "Run an ex command once the first file is loaded.
It can be given more than once; the commands run in the order given, along
with those written with +."
  (push command (startup-commands st)))

(defarg "-t" (:value "tag") (st tag)
  "Start at the definition of a name, as :tag does.
No file name is needed: the tags file says where the definition is."
  (setf (startup-tag st) tag))

(defarg "-q" (:value "file") (st file)
  "Start at the first place a file of compiler output names.
The file holds what a compiler or grep printed. Lines that read file:line:text become the match list, as for :make and
:grep, so :cnext and :cprevious step through them. This is :cfile."
  (setf (startup-errors st) file))

(defarg "-o" () (st)
  "Open a window for each file, one above the other."
  (setf (startup-windows st) :stacked))

(defarg "-O" () (st)
  "Open a window for each file, side by side."
  (setf (startup-windows st) :side))

(defarg "-e" () (st)
  "Start in ex mode: a : prompt and no screen of text.
:visual goes to the screen. With standard input that is not a terminal the
commands are read from it and no screen is ever drawn, so an edit can be
scripted: printf '%%s/a/b/g\\nwq\\n' | lvi -e file. Such a run ends when the
input does, without writing, and its exit status is 1 if a command failed."
  (setf (startup-ex st) t))

(defarg "-R" () (st)
  "Read only: refuse to write a file without !."
  (setf (startup-readonly st) t))

(defarg "-b" () (st)
  "Open the first file in the hex view."
  (setf (startup-hex st) t))

(defarg "-n" () (st)
  "Keep no swap file.
Nothing can then be recovered after a crash. This is :set noswapfile, in effect before the first file is read."
  (setf (startup-noswap st) t))

(defarg "-r" () (st)
  "List the swap files; with a file, recover it.
The file comes back as it was when lvi last saved its swap file."
  (setf (startup-recover st) t))

(defarg "-u" (:value "file") (st file)
  "Read ex commands from a file instead of ~/.exrc.
NONE reads no startup file at all, as --clean does."
  (setf (startup-init st) file))

(defarg "--clean" () (st)
  "Start as if you had no settings: read no startup file.
$EXINIT, ~/.exrc and ~/.config/lvi/init.lisp are skipped, and so are the
mappings and abbreviations kept in a program written by :saveimage. What
such a program has had defined in Lisp is part of it and stays."
  (setf (startup-init st) "NONE"))

(defarg "--follow" () (st)
  "Follow the first file as it grows, like tail -f.
Lines another program adds are shown as they are written. This is :follow, with the cursor on the last line so that the window stays
at the end of the file."
  (setf (startup-follow st) t))

(defarg "--theme" (:value "name") (st name)
  "Use a colour theme for this run.
It wins over one the startup files chose. The names are those :colorscheme lists."
  (setf (startup-theme st) name))

(defarg "--themes" () (st)
  "List the colour themes and exit.
Those lvi has and those your init.lisp defines, each with what it says of
itself; the one your startup files choose is marked. --theme NAME uses one
for a run and :colorscheme NAME changes to one."
  (setf (startup-list-themes st) t))

(defarg "--tutor" () (st)
  "Start with the tutorial, as :tutor does."
  (setf (startup-tutor st) t))

(defarg "--swank" (:optional "port" :test (lambda (word) (and (plusp (length word)) (every #'digit-char-p word))))
    (st port)
  "Start a Swank server for SLIME or another lvi.
The port is 4005 unless one is given."
  (setf (startup-swank st) (if port (parse-integer port) 4005)))

(defarg "-" () (st)
  "Read the text from standard input: git diff | lvi -
The buffer has no file name and counts as changed, so leaving it needs :w
with a name or :q!."
  (setf (startup-stdin st) t))

(defarg "--" (:rest "file ...") (st files)
  "What follows is file names only.
Needed for a file whose name begins with - or +."
  (setf (startup-files st) (append (reverse files) (startup-files st))))

(defarg "--version" () (st)
  "Print the version and exit."
  (format t "lvi ~A~%" (lvi-version))
  (uiop:quit 0))

(defarg ("-h" "--help") () (st)
  "Print this list and exit."
  (usage)
  (uiop:quit 0))
