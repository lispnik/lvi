;;;; help.lisp — :help, generated from the live tables
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The help buffer lists every ex command, key binding, option and hook that
;;;; is registered when :help runs, each with the documentation its definition
;;;; carries (see "Documentation" in util.lisp), so what init.lisp adds appears
;;;; too. Nothing here describes a command or key by hand.

(in-package #:lvi)

;;; Building the text

(defstruct helpdoc
  (lines (make-array 256 :adjustable t :fill-pointer 0))
  (topics (make-hash-table :test 'equal)))   ; topic string -> line number

(defun help-line (doc text &rest topics)
  "Add a line; TOPICS are the :help arguments that lead to it (the first one added wins)."
  (let ((n (fill-pointer (helpdoc-lines doc))))
    (dolist (topic topics)
      (when (and topic (not (nth-value 1 (gethash topic (helpdoc-topics doc)))))
        (setf (gethash topic (helpdoc-topics doc)) n)))
    (vector-push-extend text (helpdoc-lines doc))
    n))

(defun help-section (doc title &rest topics)
  (help-line doc "")
  (apply #'help-line doc title topics)
  (help-line doc (make-string (length title) :initial-element #\-)))

(defun binding-doc (binding)
  "The documentation string of whatever a key is bound to."
  (etypecase binding
    (motion (motion-doc binding))
    (operator (operator-doc binding))
    (command (command-doc binding))
    (textobj (textobj-doc binding))
    (visual-command (visual-command-doc binding))
    (insert-command (insert-command-doc binding))
    (cmdline-command (cmdline-command-doc binding))
    ;; A hex view command is a function, and its documentation the function's.
    (symbol (or (documentation binding 'function) ""))))

(defun binding-notes (binding)
  "What the definition itself says of a binding: its kind, what it reads, whether . repeats it."
  (append (and (motion-p binding)
               (list (string-downcase (string (motion-kind binding)))))
          (and (typecase binding
                 (motion (motion-char-arg binding))
                 (command (command-char-arg binding))
                 (visual-command (visual-command-char-arg binding)))
               (list "takes a character"))
          (and (command-p binding) (command-repeat binding) (list "repeats with ."))))

(defun binding-description (binding)
  "One line for BINDING: the summary of its documentation, and what its definition says of it."
  (format nil "~A~@[  (~{~A~^, ~})~]" (doc-summary (binding-doc binding)) (binding-notes binding)))

(defun keymap-entries (map)
  "((key-strings binding) ...) with one entry per binding, sorted by key."
  (let ((by-binding (make-hash-table :test 'eq)) (order '()))
    (loop for keys being the hash-keys of (keymap-table map) using (hash-value binding)
          do (unless (gethash binding by-binding) (push binding order))
             (push (keys-string keys) (gethash binding by-binding)))
    (sort (loop for binding in order
                collect (list (sort (gethash binding by-binding)
                                    (lambda (a b) (or (< (length a) (length b))
                                                      (and (= (length a) (length b)) (string< a b)))))
                              binding))
          (lambda (a b)
            (let ((ka (first (first a))) (kb (first (first b))))
              (or (string-lessp ka kb) (and (string-equal ka kb) (string> ka kb))))))))

(defparameter +help-width+ 78 "The column the lines under an entry are filled to.")

(defun fill-words (text width)
  "TEXT, a paragraph, as lines of at most WIDTH characters, broken at spaces."
  (let ((lines '()) (line ""))
    (dolist (word (uiop:split-string text :separator " "))
      (cond ((string= line "") (setf line word))
            ((<= (+ (length line) 1 (length word)) width)
             (setf line (concatenate 'string line " " word)))
            (t (push (string-right-trim " " line) lines)
               (setf line word))))
    (unless (string= line "") (push line lines))
    (nreverse lines)))

(defun help-details (doc text column)
  "Add what documentation string TEXT says after its first line, indented to
COLUMN and filled to the width of the help. A blank line in it begins a new paragraph."
  (let ((paragraph '()))
    (flet ((flush ()
             (when paragraph
               (dolist (line (fill-words (format nil "~{~A~^ ~}" (nreverse paragraph))
                                         (- +help-width+ column)))
                 (help-line doc (format nil "~vT~A" column line)))
               (setf paragraph '()))))
      (dolist (line (doc-details text))
        (if (string= line "")
            (progn (flush) (help-line doc ""))
            (push line paragraph)))
      (flush))))

(defun help-keymap (doc title map prefix &rest topics)
  "PREFIX distinguishes the topics of maps that share keys (\"v_\" for visual mode)."
  (apply #'help-section doc title topics)
  (loop for (keys binding) in (keymap-entries map)
        do (apply #'help-line doc
                  (format nil "  ~A~18T~A" (format nil "~{~A~^ ~}" keys) (binding-description binding))
                  (mapcar (lambda (k) (concatenate 'string prefix k)) keys))
           (help-details doc (binding-doc binding) 20)))

(defun short-value (value)
  (let ((s (if (stringp value) (format nil "~S" value) (princ-to-string value))))
    (if (> (length s) 22) (concatenate 'string (subseq s 0 19) "...") s)))

(defun build-help ()
  (let ((doc (make-helpdoc)))
    (help-line doc "lvi help" "help")
    (help-line doc "")
    (help-line doc "  :help TOPIC jumps to an ex command (:help :s), a key (:help dd, :help ^]),")
    (help-line doc "  an option (:help tabstop) or a section. ^^ returns to your file, / searches.")
    (help-line doc "  ^] on a name here goes to what is said of it, and ^T comes back. :tutor teaches.")
    (help-line doc "  Everything below is read from the running editor: each command, key, option")
    (help-line doc "  and hook is described by the documentation its definition carries, so it")
    (help-line doc "  includes whatever init.lisp added. g? then a key says what the key does.")
    (help-line doc "")
    (help-line doc "  Sections:  ex  motions  operators  commands  objects  visual  insert")
    (help-line doc "             cmdline  hexview  structure  registers  options  events  faces  themes")
    (help-line doc "             hooks  startup  more")

    (help-section doc "EX COMMANDS" "ex" ":")
    (help-line doc "  Addresses: N . $ 'x /re/ ?re? +N -N, joined by , or ; and % for the whole buffer.")
    (help-line doc "  The second column is the shortest abbreviation.")
    (help-line doc "")
    (dolist (c (sort (copy-list *ex-commands*) #'string-lessp :key #'excmd-name))
      (let* ((name (excmd-name c))
             (abbrev (excmd-abbrev c)))
        (help-line doc
                   (format nil "  :~A~:[~;!~]~16T~:[~*~;:~A~]~22T~@[~A  ~]~A"
                           name (excmd-bang c) (string/= abbrev name) abbrev
                           (and (plusp (length (excmd-args c))) (excmd-args c))
                           (doc-summary (excmd-doc c)))
                   (concatenate 'string ":" name)
                   (and (string/= abbrev name) (concatenate 'string ":" abbrev)))
        (help-details doc (excmd-doc c) 24)))

    (help-keymap doc "NORMAL MODE: MOTIONS" *motion-map* "" "motions" "keys" "normal")
    (help-line doc "")
    (help-line doc "  A count before a motion repeats it. After an operator a motion gives the")
    (help-line doc "  text to act on: exclusive stops before the target, inclusive takes it,")
    (help-line doc "  linewise takes whole lines.")
    (help-keymap doc "NORMAL MODE: OPERATORS" *operator-map* "" "operators")
    (help-line doc "")
    (help-line doc "  [\"register] [count] operator [count] motion-or-object; doubled (dd) acts on lines.")
    (help-keymap doc "NORMAL MODE: COMMANDS" *command-map* "" "commands")
    (help-keymap doc "TEXT OBJECTS (after an operator or in visual mode)" *textobj-map* ""
                 "objects" "textobjects" "text-objects")
    (help-keymap doc "VISUAL MODE" *visual-map* "v_" "visual")
    (help-line doc "")
    (help-line doc "  Motions and text objects extend the selection; o O move to its other end.")

    (help-keymap doc "INSERT MODE" *insert-map* "i_" "insert")
    (help-line doc "")
    (help-line doc "  Any other key is text. A space after (name in Lisp shows the function's")
    (help-line doc "  arguments ('arglist'); an abbreviation is expanded when the word ends (:ab).")

    (help-keymap doc "COMMAND LINE (: / ? !)" *cmdline-map* "c_" "cmdline" "command-line")
    (let ((cedit (ignore-errors (parse-key-notation (option :cedit)))))
      (when cedit
        (help-line doc (format nil "  ~A~18TOpen the history window with the line typed so far (the 'cedit' option)."
                               (keys-string cedit))
                   (concatenate 'string "c_" (keys-string cedit)) "cedit-key")))
    (help-line doc "  q: q/ q?        From normal mode: the history window for ex commands or searches."
               "q:" "q/" "q?" "history-window")
    (help-line doc "")
    (help-line doc "  While :s, :g or :v is typed the window shows its matches, and for :s the lines" "preview")
    (help-line doc "  as they will be ('inccommand'); / and ? show theirs ('incsearch'). Nothing")
    (help-line doc "  changes until Enter.")
    (help-line doc "")
    (help-line doc "  The history window is an ordinary buffer holding every earlier line, oldest")
    (help-line doc "  first. Edit it with any command; Enter in normal mode runs the line under")
    (help-line doc "  the cursor, :q closes the window without running anything.")

    (help-section doc "HEX VIEW (:hex, :nohex, lvi -b file)" "hexview" "hex-view" "hexkeys")
    (help-line doc "  Rows of bytes: offset, hex pane, text pane; under them the inspector reads the")
    (help-line doc "  bytes at the cursor as integers, floats, dates and more. Counts are decimal.")
    (help-line doc "")
    (loop for (keys binding) in (keymap-entries *hex-map*)
          do (apply #'help-line doc
                    (format nil "  ~A~18T~A" (format nil "~{~A~^ ~}" keys) (binding-description binding))
                    (mapcar (lambda (k) (concatenate 'string "hex_" k)) keys))
             (help-details doc (binding-doc binding) 20))
    (help-line doc "")
    (help-line doc (format nil "  As in normal mode: ~{~A~^ ~} and the keys that begin with them."
                           (mapcar #'key-name *hex-delegated-keys*)))
    (help-line doc "")
    (help-line doc "  From a selection, : commands act on the selected bytes (:w file, :sum, :fill,")
    (help-line doc "  :strings, :yankas, :xor :and :or :not :add :shl :shr :swap :reverse :encode")
    (help-line doc "  :decode :entropy :histogram). Changed bytes are red until saved; the status")
    (help-line doc "  line shows by how many bytes the size changed. Layout: 'hexcols' 'hexgroup'")
    (help-line doc "  'hexpara' 'hexdecimal' 'hexinspect' 'bigendian', and :hexorigin.")
    (help-line doc "  Undo history is kept when the view changes between :hex and :nohex.")
    (help-line doc "")
    (help-line doc "  :struct fields are TYPE NAME, separated by commas:" "struct-fields" "templates")
    (dolist (row '(("u32le magic" "a number: u8..u64 i8..i64 f16 f32 f64, then le or be")
                   ("u16[4] xs" "an array; char[8] is text, bytes[8] raw bytes, pad[8] is skipped")
                   ("cstr title" "text up to a NUL byte")
                   ("u8 n, char[n] s" "a count may name an earlier integer field")
                   ("u8 kind:3, u8 on:1" "bit fields: fields of one type in a row share its bytes")
                   ("point p, point[n] ps" "a template named by :structdef or read by :structload")
                   ("bytes[size-8] body" "a count can be a field and a number (+ - * /)")
                   ("chunk[*] chunks" "as many as reach the end of the file")
                   ("u8 kind = 1:file 2:dir" "names for a field's values")
                   ("time32 made" "a date: time32 time64 filetime dostime")
                   ("u32 off -> entry[n]" "a pointer: what is at that offset in the file (~> from the record's start)")
                   ("cstr name if has_name" "there only if what follows if is not zero")
                   ("pad[1] if size & 1" "a count or condition: + - * / % & | == != < > <= >= ! ( )")
                   ("let t = u64[off + 24]" "a name for a number; TYPE[n] is the number at offset n")
                   ("u32 name @ t" "an offset into a table of text at t: the text is shown")))
      (help-line doc (format nil "    ~A~26T~A" (first row) (second row))))
    (help-line doc "  A template file holds  struct NAME { TYPE NAME, ... }  with # comments;")
    (help-line doc "  ~/.lvi-structs and ./.lvi-structs are read the first time one is needed.")
    (help-line doc "  :struct auto (or :struct alone, the first time) recognises ELF, Mach-O, PE,")
    (help-line doc "  PNG, BMP, WAV and other RIFF, ZIP, gzip, tar, SQLite and Java class files and")
    (help-line doc "  reads them in their own byte order;  magic NAME HEXBYTES  in a template file")
    (help-line doc "  adds a format. In the list, :field VALUE gives the field on the cursor's line")
    (help-line doc "  a new value (a number, a value's name, text, hex digits). In the hex view,")
    (help-line doc "  :field NAME VALUE does it by name, with no list, and :field NAME shows it.")

    (help-section doc "LISP STRUCTURE (with 'lisp' set)" "structure" "paredit")
    (help-line doc "  ( ) { } [( ]) ]( move by element, form and list;  ie ae iF aF are the element")
    (help-line doc "  and the top-level form;  >) <) <( >( >e <e gr gs gw change the structure.")
    (help-line doc "  Each is described with the motions, text objects and commands above.")
    (help-line doc "")
    (help-line doc "  :sgrep and :sreplace take a pattern of Lisp code: ?x is any one element (the" "patterns")
    (help-line doc "  same name again, the same text), ?x... any number of elements, ?_ either")
    (help-line doc "  without being remembered.  :sreplace (if ?c ?x nil) => (when ?c ?x)")

    (help-section doc "REGISTERS AND MARKS" "registers" "marks")
    (dolist (row '(("\"a - \"z" "named registers; \"A - \"Z append")
                   ("\"0" "the last yank")
                   ("\"1 - \"9" "the last deletes of a line or more, newest first")
                   ("\"-" "the last delete within a line")
                   ("\"_" "the black hole: nothing is kept")
                   ("\"+" "the system clipboard (written with OSC 52)")
                   ("\". \": \"/ \"%" "last inserted text, last ex command, last search, file name")
                   ("ma - mz" "set a mark; 'a goes to its line, `a to its exact position")
                   ("'' ``" "the position before the last jump")
                   ("'. '[ ']" "the last change, and the start and end of the last changed text")))
      (help-line doc (format nil "  ~A~18T~A" (first row) (second row))))

    (help-section doc "OPTIONS (:set)" "options")
    (help-line doc "  name            short   value now               description")
    (dolist (o *option-list*)
      (help-line doc
                 (format nil "  ~A~18T~@[~A~]~26T~A~50T~@[~A~]"
                         (opt-name o) (opt-abbrev o)
                         (if (boolean-option-p o) (if (opt-value o) "on" "off") (short-value (opt-value o)))
                         (doc-summary (opt-doc o)))
                 (opt-name o) (opt-abbrev o)
                 (format nil "'~A'" (opt-name o)))
      (help-details doc (opt-doc o) 50))

    (help-section doc "AUTOCMD EVENTS (:autocmd Event pattern command)" "events")
    (loop for (event . names) in *hook-events*
          do (help-line doc (format nil "  ~{~A~^ ~}~34T~(~S~) for defhook and add-hook" names event)
                        (first names)))

    (help-section doc "FACES (:highlight)" "faces" "colors" "colours")
    (help-line doc "  A face is a kind of text. The theme says how each is drawn; :highlight")
    (help-line doc "  changes one on top of the theme. Shown here as the theme in use draws them.")
    (help-line doc "")
    (dolist (f *faces*)
      (help-line doc (format nil "  ~A~20T~A" (face-name f) (doc-summary (face-doc f)))
                 (format nil "face-~A" (face-name f)))
      (help-details doc (face-doc f) 20)
      (help-line doc (format nil "~20T~A" (spec-text (current-face-spec (face-name f))))))

    (help-section doc "THEMES (:colorscheme)" "themes")
    (help-line doc (format nil "  The theme in use is marked *. It is drawn with ~D colours ('termcolors')." (colour-depth)))
    (help-line doc "")
    (dolist (theme *themes*)
      (help-line doc (format nil "~:[ ~;*~] ~A~20T~A" (string= (theme-name theme) *theme*)
                             (theme-name theme) (doc-summary (theme-doc theme)))
                 (format nil "theme-~A" (theme-name theme)))
      (help-details doc (theme-doc theme) 20))

    (help-section doc "HOOKS IN EFFECT (defhook, add-hook, :autocmd)" "hooks")
    (if *hooks*
        (dolist (h *hooks*)
          (help-line doc (format nil "  ~(~A~)~22T~A~@[  (files like ~A)~]"
                                 (hook-event h) (doc-summary (hook-doc h)) (hook-pattern h)))
          (help-details doc (hook-doc h) 24))
        (help-line doc "  None."))

    (help-section doc "STARTUP" "startup" "usage")
    (help-line doc "  lvi [options] [file ...]")
    (help-line doc "")
    (dolist (arg *args*)
      (let ((label (arg-label arg)))
        (when (> (length label) 18)
          (help-line doc (format nil "  ~A" label))
          (setf label ""))
        (apply #'help-line doc (format nil "  ~A~22T~A" label (doc-summary (arg-doc arg)))
               (arg-names arg)))
      (help-details doc (arg-doc arg) 24))
    (help-line doc "")
    (help-line doc "  Read at startup: $EXINIT or ~/.exrc (ex commands), then ~/.config/lvi/init.lisp (Lisp).")
    (help-line doc (format nil "  The command lines and searches typed are kept in ~A," (history-file-path))
               "history-file")
    (help-line doc "  a text file that can be edited: a line is : / or ? and what was typed after it,")
    (help-line doc "  oldest first. 'history' is how many of each are kept. --clean reads and writes none.")

    (help-section doc "MORE" "more" "lists")
    (dolist (row '((":set" "options changed from their defaults (:set all for all of them)")
                   (":map  :map!" "normal-mode and insert-mode mappings")
                   (":ab" "abbreviations")
                   (":registers  :marks" "register contents and marks")
                   (":args" "the files given on the command line")
                   (":autocmd" "the autocommands in effect")
                   (":clist" "the matches of the last :grep, :make, :compile, :sgrep, ^], :tag or :xref")
                   (":undolist" "every text of the buffer that g- g+ :earlier and :later can go to")
                   (":colorscheme" "the colour themes, and which is in use")
                   (":highlight" "every kind of text and how it is drawn now")
                   ("g?  :key" "what the keys typed next are bound to")
                   (":whence" "the Lisp source that defines a key, command or option")
                   (":tutor" "the tutorial: eight lessons to do")
                   ("K  :describe" "documentation for a Lisp symbol (needs :repl)")
                   (":lisp form" "evaluate anything in the editor, e.g. :lisp (lvi:option :tabstop)")))
      (help-line doc (format nil "  ~A~22T~A" (first row) (second row))))
    doc))

;;; Showing it

(defvar *help-buffer* nil "The buffer :help reuses.")

(defun help-buffer-p (b) (eq (buffer-kind b) :help))

(defun help-topic-exact (doc topic)
  "Line of what DOC says of TOPIC, a name it knows, or NIL."
  (let ((topics (helpdoc-topics doc)))
    (flet ((look (key) (gethash key topics)))
      (or (look topic)
          (look (string-downcase topic))
          ;; A key written with a caret or angle brackets: ^W, <C-w>.
          (let ((keys (ignore-errors (parse-key-notation topic))))
            (and keys (look (keys-string keys))))
          (let ((c (and (plusp (length topic)) (char/= (char topic 0) #\:)
                        (find-ex-command topic))))
            (and c (look (concatenate 'string ":" (excmd-name c)))))
          (let ((c (and (> (length topic) 1) (char= (char topic 0) #\:)
                        (find-ex-command (subseq topic 1)))))
            (and c (look (concatenate 'string ":" (excmd-name c)))))))))

(defun help-topic-line (doc topic)
  "Line of TOPIC in DOC, or NIL: what it says of that name, or else the first line that holds it."
  (or (help-topic-exact doc topic)
      (position-if (lambda (line) (search topic line :test #'char-equal))
                   (helpdoc-lines doc))))

;;; Going from one part of the help to another
;;;
;;; In the help, ^] on the name of a command, key, option or section goes to
;;; what is said of it, and ^T comes back, as they do for definitions in a file.

(defun help-word-at-cursor (ed)
  "The run of characters without a blank that the cursor is in, or NIL."
  (let* ((line (line-text (editor-buffer ed) (cursor-line ed)))
         (col (cursor-col ed)))
    (when (and (< col (length line)) (not (blankp (char line col))))
      (subseq line
              (let ((p (position-if #'blankp line :end col :from-end t))) (if p (1+ p) 0))
              (or (position-if #'blankp line :start col) (length line))))))

(defun help-link-names (word)
  "The names WORD may stand for: itself, and itself without the punctuation of the sentence it is in."
  (let ((bare (string-right-trim ").,;:'\"" (string-left-trim "('\"" word))))
    (remove "" (remove-duplicates (list word bare) :test #'string= :from-end t) :test #'string=)))

(defun help-go (ed line)
  "Go to LINE of the help, remembering the place left for ^T."
  (let ((b (editor-buffer ed)))
    (push (list (cursor-line ed) (cursor-col ed) (window-top ed)) (buffer-property b :help-back))
    (setf (window-top ed) line
          (editor-redraw-full ed) t)
    (set-cursor ed line 0)))

(defun help-back (ed)
  (let* ((b (editor-buffer ed))
         (place (or (pop (buffer-property b :help-back)) (vi-error "Nowhere to go back to"))))
    (destructuring-bind (line col top) place
      (setf (window-top ed) (min top (last-line b))
            (editor-redraw-full ed) t)
      (set-cursor ed (min line (last-line b)) col))))

(defun follow-help-link (ed)
  "Go to what the help says of the name under the cursor."
  (let* ((word (or (help-word-at-cursor ed) (vi-error "No name under the cursor")))
         (doc (build-help))
         (line (some (lambda (name) (help-topic-exact doc name)) (help-link-names word))))
    (unless line (vi-error "The help has nothing under the name ~A" word))
    (when (= line (cursor-line ed)) (vi-error "This is what the help says of ~A" word))
    (help-go ed line)
    (set-message ed "Help for ~A: ^T goes back" (first (last (help-link-names word))))))

(defun show-help (ed topic)
  (let* ((doc (build-help))
         (line (if (string= topic "")
                   0
                   (or (help-topic-line doc topic) (vi-error "No help for ~A" topic))))
         (b (or *help-buffer*
                (let ((nb (make-buffer)))
                  (setf (buffer-kind nb) :help)
                  (setf *help-buffer* nb))))
         (alt (editor-alternate-buffer ed)))
    ;; Keep the file buffer reachable: from a REPL or list, go through the file behind it.
    (when (and (not (file-buffer-p (editor-buffer ed))) (not (eq (editor-buffer ed) b))
               alt (file-buffer-p alt))
      (switch-to-buffer ed alt))
    (set-buffer-string b (format nil "~{~A~^~%~}" (coerce (helpdoc-lines doc) 'list)))
    (setf (buffer-property b :help-back) '()
          (buffer-property b :back-fn) #'help-back)
    (switch-to-buffer ed b)
    (setf (editor-mode ed) :normal
          (editor-redraw-full ed) t
          (window-top ed) line)
    (set-cursor ed line 0)
    (set-message ed "~:[Help for ~A~;lvi help~*~]: ^^ returns to your file" (string= topic "") topic)))

(defex "help" (:complete :help :abbrev "h" :args "[topic]" :range :none :bar nil) (ed inv)
  "Open the help; a topic is an ex command, a key, an option or a section.
:help :s, :help dd, :help ^], :help tabstop, :help options. The keys of other
modes take a prefix: v_o (visual), i_^N (insert), c_^W (command line), hex_ge
(hex view). A topic that names nothing goes to the first line that holds it.
In the help, ^] on a name goes to what is said of it and ^T comes back; ^^
returns to your file."
  (show-help ed (trim-blanks (exinv-args inv))))

;;; What a key does
;;;
;;; g? (or :key) reads keys as normal mode would and says on the message line
;;; what they are bound to, without doing it. :key KEYS describes keys written
;;; in <...> notation.

(defun key-binding-text (binding)
  "(values kind description) of what a key sequence is bound to."
  (etypecase binding
    (mapping (values "mapping" (format nil "types ~A~:[~; (not mapped again)~]"
                                       (keys-string (mapping-rhs binding)) (mapping-noremap binding))))
    (symbol (values "hex view command" (binding-description binding)))
    (motion (values "motion" (binding-description binding)))
    (operator (values "operator" (binding-description binding)))
    (command (values "command" (binding-description binding)))
    (textobj (values "text object" (binding-description binding)))
    (visual-command (values "visual mode" (binding-description binding)))
    (insert-command (values "insert mode" (binding-description binding)))
    (cmdline-command (values "command line" (binding-description binding)))))

(defparameter *key-topic-maps*
  '(("i_" *insert-map*) ("c_" *cmdline-map*) ("v_" *visual-map*) ("hex_" *hex-map*) ("o_" *textobj-map*))
  "The prefixes :key and :help take for the keys of other modes, and the keymaps they name.")

(defun find-key-binding (ed next)
  "Read keys with NEXT, a function that returns the next key or NIL when there
are no more, until they name a binding. Returns (values keys binding): BINDING
is NIL if KEYS, all that were read, are bound to nothing."
  (let* ((hex (buffer-hex (editor-buffer ed)))
         (maps (editor-normal-maps ed))
         (first (or (funcall next) (return-from find-key-binding (values '() nil))))
         (keymaps (cond ((not hex) (list *command-map* *operator-map* *motion-map*))
                        ;; A hex view has its own keys and passes a few on.
                        ((member first *hex-delegated-keys*)
                         (list *hex-map* *command-map* *operator-map* *motion-map*))
                        (t (list *hex-map*))))
         (seq (list first))
         (best nil) (best-keys nil))
    (loop
      (let ((exact (or (gethash seq maps)
                       (some (lambda (m) (keymap-lookup m seq)) keymaps)))
            (prefix (or (mapping-prefix-p maps seq)
                        (some (lambda (m) (keymap-prefix-p m seq)) keymaps))))
        (when exact (setf best exact best-keys seq))
        (cond ((and exact (not prefix)) (return (values seq exact)))
              ((and prefix
                    (let ((k (funcall next)))
                      (and k (setf seq (append seq (list k)))))))
              (best (return (values best-keys best)))
              (t
               ;; Not a key of normal mode: perhaps one that follows an operator, or of visual mode.
               (let ((other (and (not hex)
                                 (or (keymap-lookup *textobj-map* seq)
                                     (keymap-lookup *visual-map* seq)))))
                 (return (values seq other)))))))))

(defun describe-key (ed next)
  (multiple-value-bind (keys binding) (find-key-binding ed next)
    (let ((name (keys-string keys))
          (first (first keys)))
      (cond
        ((null keys) (vi-error "No key given"))
        (binding
         (multiple-value-bind (kind description) (key-binding-text binding)
           (set-message ed "~A   ~A: ~A" name kind description)))
        ((and (null (rest keys)) (eql first #\"))
         (set-message ed "\"   names a register for the command that follows: \"ayy"))
        ((and (null (rest keys)) (characterp first) (digit-char-p first) (char/= first #\0))
         (set-message ed "~A   begins a count for the command that follows" name))
        (t (set-message ed "~A is not bound to anything" name))))))

(defun describe-typed-key (ed)
  (set-message ed "Describe key:")
  (describe-key ed (lambda ()
                     (let ((k (next-key ed)))
                       (when (eql k +esc+)
                         (setf (editor-message ed) nil)
                         (cancel-silently))
                       k))))

(defcommand describe-key-command ("g?") (:undo nil) (ed cmd)
  "Say what the keys typed next are bound to, without doing it.
Reads keys as normal mode would, so g?d answers at d and g?>) reads both.
:key KEYS describes keys written out, as in :key <C-w>j."
  (describe-typed-key ed))

(defhex hex-describe-key ("g?") (ed count)
  "Say what the keys typed next are bound to in the hex view, without doing it."
  (describe-typed-key ed))

(defun describe-mode-key (ed map-name keys)
  "Describe KEYS as a key of the mode whose keymap is the value of MAP-NAME."
  (let ((binding (keymap-lookup (symbol-value map-name) keys)))
    (if binding
        (multiple-value-bind (kind description) (key-binding-text binding)
          (set-message ed "~A   ~A: ~A" (keys-string keys) kind description))
        (set-message ed "~A is not bound to anything there" (keys-string keys)))))

(defex "key" (:abbrev "key" :args "[keys]" :range :none :bar nil) (ed inv)
  "Say what the keys typed next, or given, are bound to, without doing it (g?).
Keys are written as in :map: :key <C-w>j. A prefix names another mode's keys:
i_ insert mode, c_ the command line, v_ visual mode, o_ text objects, hex_ the
hex view, as in :key i_<C-n>. :help KEY shows the whole description."
  (let* ((arg (trim-blanks (exinv-args inv)))
         (mode (find-if (lambda (entry) (and (string-prefix-p (first entry) arg)
                                             (> (length arg) (length (first entry)))))
                        *key-topic-maps*)))
    (cond ((string= arg "") (describe-typed-key ed))
          (mode (describe-mode-key ed (second mode)
                                   (parse-key-notation (subseq arg (length (first mode))))))
          (t (let ((keys (parse-key-notation arg)))
               (describe-key ed (lambda () (pop keys))))))))
