;;;; ex-parse.lisp — ex command lines: addresses, ranges, command table
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;;   line    := [range] [command ["!"] [args]] { "|" line }
;;;;   range   := address { ("," | ";") address } | "%"
;;;;   address := base { ("+" | "-") [number] }
;;;;   base    := number | "." | "$" | "'" mark | "/" re "/" | "?" re "?"

(in-package #:lvi)

(defstruct excmd
  name abbrev fn
  (args "")          ; what follows the name, for :help: "[file]"
  complete           ; what Tab completes its arguments as (cmdcomplete.lisp)
  doc
  (range :lines)     ; :none :line :lines
  bang               ; accepts !
  (bar t)            ; | ends the arguments
  zero               ; address 0 allowed
  (default :current)) ; :current :all :last

(defstruct exinv
  "One parsed ex command. LINE1 and LINE2 are 0-based; -1 is address 0."
  name line1 line2 naddr bang args)

(defvar *ex-commands* '())

(defun register-ex (def)
  (setf *ex-commands*
        (append (remove (excmd-name def) *ex-commands* :key #'excmd-name :test #'string=)
                (list def)))
  (excmd-name def))

(defmacro defex (name (&key abbrev (args "") complete (range :lines) bang (bar t) zero (default :current))
                 (ed inv) &body body)
  "Define ex command NAME (a string). ABBREV is the shortest accepted prefix
and ARGS what :help shows after the name. COMPLETE says what Tab completes its
arguments as: :file :option :theme :face :buffer :help :event, a list of
words, or a function of the editor, the word and the words before it. BODY
begins with a documentation string and can leave early with (return-from ex ...)."
  (multiple-value-bind (doc body) (take-docstring (format nil "The ex command ~A" name) body)
    `(register-ex (make-excmd :name ,name :abbrev ,(or abbrev name) :args ,args :complete ,complete :doc ,doc
                              :range ,range :bang ,bang :bar ,bar :zero ,zero :default ,default
                              :fn (lambda (,ed ,inv) (declare (ignorable ,ed ,inv)) (block ex ,@body))))))

(defun find-ex-command (name)
  (or (find name *ex-commands* :key #'excmd-name :test #'string=)
      (find-if (lambda (c)
                 (and (>= (length name) (length (excmd-abbrev c)))
                      (string-prefix-p name (excmd-name c))))
               *ex-commands*)))

;;; Addresses

(defun find-delimited (s i delim)
  "Index of the first DELIM at or after I not escaped by a backslash, or NIL."
  (loop while (< i (length s)) do
    (let ((ch (char s i)))
      (cond ((char= ch #\\) (incf i 2))
            ((char= ch delim) (return i))
            (t (incf i))))))

(defun parse-address (ed s i)
  "Parse one address at I. Returns (values line new-i), LINE 1-based or NIL."
  (let* ((b (editor-buffer ed))
         (n (length s))
         (base nil))
    (setf i (skip-blanks s i))
    (when (< i n)
      (let ((ch (char s i)))
        (cond ((digit-char-p ch)
               (multiple-value-bind (num j) (parse-integer s :start i :junk-allowed t)
                 (setf base num i j)))
              ((char= ch #\.) (setf base (1+ (cursor-line ed))) (incf i))
              ((char= ch #\$) (setf base (line-count b)) (incf i))
              ((char= ch #\')
               (when (>= (1+ i) n) (ex-error "Missing mark name"))
               (let* ((m (char s (1+ i)))
                      (off (get-mark b (if (eql m #\`) #\' m))))
                 (unless off (ex-error "Mark not set"))
                 (setf base (1+ (offset-line b off)) i (+ i 2))))
              ((or (char= ch #\/) (char= ch #\?))
               (let* ((end (find-delimited s (1+ i) ch))
                      (pat (unescape-delimiter (subseq s (1+ i) (or end n)) ch))
                      (pat (if (string= pat "") (editor-last-search ed) pat))
                      (dir (if (char= ch #\/) :forward :backward)))
                 (setf i (if end (1+ end) n))
                 (set-last-search ed pat dir)
                 (let ((cur (cursor-line ed)))
                   (setf base (1+ (search-pattern ed pat dir cur
                                                  (if (eq dir :forward)
                                                      (line-length b cur)
                                                      0)))))))
              ((and (char= ch #\\) (< (1+ i) n) (find (char s (1+ i)) "/?&"))
               (let ((dir (if (char= (char s (1+ i)) #\?) :backward :forward)))
                 (setf base (1+ (search-pattern ed (editor-last-search ed) dir (cursor-line ed)
                                                (if (eq dir :forward) (line-length b (cursor-line ed)) 0)))
                       i (+ i 2))))
              ((find ch "+-") (setf base (1+ (cursor-line ed)))))))
    ;; Offsets
    (loop
      (let ((j (skip-blanks s i)))
        (if (and base (< j n) (find (char s j) "+-"))
            (let ((sign (if (char= (char s j) #\+) 1 -1)))
              (setf i (1+ j))
              (if (and (< i n) (digit-char-p (char s i)))
                  (multiple-value-bind (num k) (parse-integer s :start i :junk-allowed t)
                    (setf base (+ base (* sign num)) i k))
                  (setf base (+ base sign))))
            (return))))
    (values base i)))

(defun parse-range (ed s i)
  "Returns (values line1 line2 naddr new-i), lines 1-based."
  (let ((n (length s)) (addrs '()))
    (setf i (skip-blanks s i))
    (if (and (< i n) (char= (char s i) #\%))
        (values 1 (line-count (editor-buffer ed)) 2 (1+ i))
        (let ((after-sep nil))
          (loop
            (multiple-value-bind (a j) (parse-address ed s i)
              (setf i (skip-blanks s j))
              ;; A missing address next to a separator is the current line: "5," = "5,."
              (when (and (null a) after-sep) (setf a (1+ (cursor-line ed))))
              (cond ((and (< i n) (find (char s i) ",;"))
                     (let ((a (or a (1+ (cursor-line ed)))))
                       (when (char= (char s i) #\;)
                         (setf (cursor-line ed)
                               (max 0 (min (1- a) (last-line (editor-buffer ed))))))
                       (push a addrs))
                     (incf i)
                     (setf after-sep t))
                    (t (when a (push a addrs)) (return)))))
          (let ((naddr (length addrs)))
            (case naddr
              (0 (values nil nil 0 i))
              (1 (values (first addrs) (first addrs) 1 i))
              (t (values (second addrs) (first addrs) 2 i))))))))

(defun parse-ex-name (s i)
  (let ((n (length s)))
    (cond ((>= i n) (values nil i))
          ((alpha-char-p (char s i))
           (let ((j i))
             (loop while (and (< j n) (alpha-char-p (char s j))) do (incf j))
             (let ((name (subseq s i j)))
               ;; :ka sets mark a; :s is followed by its delimiter.
               (if (and (> (length name) 1) (char= (char name 0) #\k)
                        (not (find-ex-command name)))
                   (values "k" (1+ i))
                   (values name j)))))
          (t (values (string (char s i)) (1+ i))))))

(defun split-bar (s)
  "Split S at the first unescaped |. Returns (values args rest-or-nil); \\| becomes |."
  (let ((out (make-string-output-stream)) (n (length s)) (i 0))
    (loop while (< i n) do
      (let ((ch (char s i)))
        (cond ((and (char= ch #\\) (< (1+ i) n) (char= (char s (1+ i)) #\|))
               (write-char #\| out) (incf i 2))
              ((and (char= ch (ctrl #\v)) (< (1+ i) n))
               (write-char (char s (1+ i)) out) (incf i 2))
              ((char= ch #\|)
               (return-from split-bar (values (get-output-stream-string out) (subseq s (1+ i)))))
              (t (write-char ch out) (incf i)))))
    (values (get-output-stream-string out) nil)))

(defun execute-ex-1 (ed s)
  (let* ((b (editor-buffer ed))
         (n (length s)))
    (multiple-value-bind (line1 line2 naddr i) (parse-range ed s 0)
      (setf i (skip-blanks s i))
      (multiple-value-bind (name j) (parse-ex-name s i)
        (when (and name (string= name "|"))
          (setf name nil))
        (cond
          ((null name)
           (when (> naddr 0)
             (set-jump-mark ed)
             (goto-line-first-nonblank ed (max 0 (min (1- line2) (last-line b)))))
           (when (and (< j n) (char= (char s (1- j)) #\|))
             (execute-ex-1 ed (subseq s j))))
          (t
           (let* ((def (or (find-ex-command name)
                           (ex-error "Not an editor command: ~A" (subseq s i))))
                  (bang nil))
             (when (and (excmd-bang def) (< j n) (char= (char s j) #\!)
                        (not (string= (excmd-name def) "!")))
               (setf bang t j (1+ j)))
             (multiple-value-bind (args rest)
                 (if (excmd-bar def) (split-bar (subseq s j)) (values (subseq s j) nil))
               (let ((args (string-left-trim '(#\Space #\Tab) args))
                     (count (line-count b)))
                 (when (and (eq (excmd-range def) :none) (> naddr 0))
                   (ex-error "No range allowed"))
                 (when (zerop naddr)
                   (ecase (excmd-default def)
                     (:current (setf line1 (1+ (cursor-line ed)) line2 line1))
                     (:all (setf line1 1 line2 count))
                     (:last (setf line1 count line2 count))))
                 (unless (excmd-zero def)
                   (setf line1 (max 1 line1) line2 (max 1 line2)))
                 (when (or (> line1 count) (> line2 count) (< line1 0) (< line2 0))
                   (ex-error "Invalid range"))
                 (when (> line1 line2) (rotatef line1 line2))
                 (when (eq (excmd-range def) :line) (setf line1 line2))
                 (funcall (excmd-fn def) ed
                          (make-exinv :name (excmd-name def) :line1 (1- line1) :line2 (1- line2)
                                      :naddr naddr :bang bang :args args))
                 (when rest (execute-ex-1 ed rest)))))))))))

(defun execute-ex-line (ed line &key (record t))
  "Execute one ex command line, as typed after :."
  (let ((s (string-left-trim '(#\: #\Space #\Tab) line)))
    ;; In a hex view a bare number is an offset, not a line.
    (when (and (buffer-hex (editor-buffer ed)) (hex-ex-goto ed s))
      (return-from execute-ex-line nil))
    (unless (string= s "")
      (when record (setf (editor-last-ex ed) s))
      (with-change-group (ed)
        (execute-ex-1 ed s)))))

(defun ex-prompt (ed initial)
  "The : command: read a command line and execute it."
  (let ((line (read-cmdline ed ":" :initial initial)))
    (push-history ed #\: line)
    (execute-ex-line ed line)))

(defun ex-count-args (inv)
  "Split ARGS like \"a 3\" into a register and a count."
  (let* ((args (exinv-args inv))
         (reg (and (plusp (length args)) (not (digit-char-p (char args 0)))
                   (valid-register-p (char args 0)) (char args 0)))
         (rest (trim-blanks (if reg (subseq args 1) args)))
         (count (and (plusp (length rest)) (parse-integer rest :junk-allowed t))))
    (values reg count)))

(defun ex-count-range (ed inv count)
  "With a count, the range becomes COUNT lines starting at LINE2."
  (let ((last (last-line (editor-buffer ed))))
    (if count
        (values (exinv-line2 inv) (min last (+ (exinv-line2 inv) count -1)))
        (values (exinv-line1 inv) (exinv-line2 inv)))))
