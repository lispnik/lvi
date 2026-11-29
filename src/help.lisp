;;;; help.lisp — :help, generated from the live tables
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; The help buffer lists every ex command, key binding and option that is
;;;; registered when :help runs, so commands, keys and options added in
;;;; init.lisp appear too. Ex commands have no documentation of their own;
;;;; their one-line descriptions live in *EX-DOCS* (add yours with EX-DOC).

(in-package #:lvi)

(defvar *ex-docs* (make-hash-table :test 'equal)
  "Ex command name -> (arguments . description).")

(defun ex-doc (name arguments description)
  "Describe ex command NAME for :help."
  (setf (gethash name *ex-docs*) (cons arguments description))
  name)

(loop for (name arguments description) in
      '(;; files
        ("write" "[file] | >>file | !cmd" "Write the lines (default all) to the file; ! overrides checks")
        ("wq" "[file]" "Write, then quit")
        ("xit" "[file]" "Write if modified, then close the window or quit (ZZ)")
        ("wall" "" "Write every modified buffer")
        ("wqall" "" "Write every modified buffer, then quit")
        ("xall" "" "Write every modified buffer, then quit")
        ("quit" "" "Close the window, or quit from the last one; ! discards unsaved changes")
        ("qall" "" "Quit; ! discards unsaved changes in every buffer")
        ("edit" "[file | #]" "Show a file in this window, loading it if needed; # is the alternate (^^); :e! reloads")
        ("file" "[name]" "Show file information, or rename the buffer")
        ("read" "file | !cmd" "Insert a file or a command's output below the line")
        ("next" "" "Edit the next file of the argument list")
        ("previous" "" "Edit the previous file of the argument list")
        ("Next" "" "Edit the previous file of the argument list")
        ("rewind" "" "Edit the first file of the argument list")
        ("args" "" "Show the argument list")
        ("cd" "[dir]" "Change the working directory")
        ("pwd" "" "Show the working directory")
        ("recover" "[file]" "Restore the buffer from its swap file")
        ("preserve" "" "Write the swap file now")
        ("source" "file" "Run the ex commands in a file")
        ;; buffers and windows
        ("history" "[: / ?]" "Open the history window on ex commands (or searches): edit, Enter runs the line")
        ("ls" "" "List the buffers: % current, # alternate, a shown, h hidden, + modified")
        ("buffers" "" "List the buffers")
        ("files" "" "List the buffers")
        ("buffer" "[number | name]" "Show a buffer in this window, by number or part of its name")
        ("bnext" "" "Show the next buffer in this window")
        ("bprevious" "" "Show the previous buffer in this window")
        ("bNext" "" "Show the previous buffer in this window")
        ("bdelete" "[number | name]" "Remove a buffer from the list; ! discards its changes")
        ("sbuffer" "number | name" "Split the window and show a buffer in the new one")
        ("split" "[file]" "Split the window in two, one above the other (^W s)")
        ("vsplit" "[file]" "Split the window in two, side by side (^W v)")
        ("new" "[file]" "Split the window and start an empty buffer in the new one")
        ("vnew" "[file]" "Split side by side and start an empty buffer in the new window")
        ("close" "" "Close this window; the buffer stays in the list (^W c)")
        ("only" "" "Close every other window (^W o)")
        ;; editing lines
        ("delete" "[register] [count]" "Delete lines")
        ("yank" "[register] [count]" "Yank lines")
        ("put" "[register]" "Put a register below the line; ! puts above")
        ("move" "address" "Move lines below the address")
        ("copy" "address" "Copy lines below the address")
        ("t" "address" "Copy lines below the address")
        ("join" "[count]" "Join lines; ! joins without adding spaces")
        (">" "[count]" "Shift lines right by shiftwidth")
        ("<" "[count]" "Shift lines left by shiftwidth")
        ("mark" "letter" "Set a mark on the line")
        ("k" "letter" "Set a mark on the line")
        ("undo" "" "Undo the last change")
        ("redo" "" "Redo the last undone change")
        ("normal" "keys" "Run normal-mode keys, on each line of a range; ! ignores mappings")
        ;; printing
        ("print" "[count]" "Show lines")
        ("number" "[count]" "Show lines with line numbers")
        ("#" "[count]" "Show lines with line numbers")
        ("list" "[count]" "Show lines with tabs as ^I and ends as $")
        ("=" "" "Show the line number of the address (default: last line)")
        ;; search and replace
        ("substitute" "/pattern/replacement/[flags] [count]" "Replace matches; flags g c i I n e &")
        ("&" "[flags] [count]" "Repeat the last substitute")
        ("~" "[flags] [count]" "Repeat the last substitute with the last search pattern")
        ("global" "/pattern/ command" "Run an ex command on every matching line")
        ("vglobal" "/pattern/ command" "Run an ex command on every line that does not match")
        ("nohlsearch" "" "Hide search highlighting until the next search")
        ;; settings
        ("set" "[all | option ...]" "Show or change options: opt noopt invopt opt! opt? opt& opt=val opt+=val")
        ("map" "[lhs [rhs]]" "Show or define a normal-mode mapping; ! for insert mode")
        ("noremap" "[lhs [rhs]]" "Like :map, but the result is not mapped again")
        ("nnoremap" "[lhs [rhs]]" "Normal-mode mapping that is not mapped again")
        ("imap" "[lhs [rhs]]" "Show or define an insert-mode mapping")
        ("inoremap" "[lhs [rhs]]" "Insert-mode mapping that is not mapped again")
        ("unmap" "lhs" "Remove a mapping; ! for insert mode")
        ("abbreviate" "[word [expansion]]" "Show or define an insert-mode abbreviation")
        ("unabbreviate" "word" "Remove an abbreviation")
        ("autocmd" "[Event [pattern command]]" "Show or add a command run on an event; ! removes")
        ("execute" "expression ..." "Run the ex command built from strings and Lisp forms")
        ;; shell
        ("!" "command" "Run a shell command, or filter a range of lines through it")
        ("shell" "" "Start a shell")
        ("suspend" "" "Suspend the editor (^Z)")
        ("stop" "" "Suspend the editor (^Z)")
        ;; information
        ("help" "[topic]" "Open this help; a topic is a command, key, option or section")
        ("version" "" "Show the lvi and Lisp versions")
        ("registers" "" "Show the contents of the registers")
        ("marks" "" "Show the marks")
        ;; lisp
        ("lisp" "form" "Evaluate a form in the editor's own Lisp (package LVI-USER)")
        ("swank" "[port]" "Start a Swank server in the editor (default port 4005)")
        ("repl" "[[host:]port]" "Connect to a Swank server and open the REPL buffer")
        ("disconnect" "" "Close the connection to the Lisp")
        ("eval" "" "Evaluate the top-level form at the cursor, or a range, in the connected Lisp")
        ("load" "[file]" "Load the file in the connected Lisp")
        ("compile" "" "Compile the file in the connected Lisp and show the notes")
        ("describe" "symbol" "Describe a symbol in the connected Lisp (K)")
        ("interrupt" "" "Interrupt the evaluation running in the connected Lisp")
        ;; navigation
        ("tag" "[name]" "Jump to a definition (^]); the Lisp is asked first, then the buffer and tags file")
        ("pop" "" "Return to where the last tag jump came from (^T)")
        ("tnext" "" "Go to the next match of the last :tag or :xref")
        ("tprevious" "" "Go to the previous match")
        ("tNext" "" "Go to the previous match")
        ("tselect" "[number]" "Jump to a match by number, or list the matches in a buffer")
        ("xref" "[kind] [name]" "List cross references: calls callees references binds sets macroexpands specializes"))
      do (ex-doc name arguments description))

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

(defun binding-description (binding)
  (let* ((name (etypecase binding
                 (motion (motion-name binding))
                 (operator (operator-name binding))
                 (command (command-name binding))
                 (textobj (textobj-name binding))
                 (visual-command (visual-command-name binding))))
         (text (substitute #\Space #\- (string-downcase (string name))))
         (notes (append (and (motion-p binding)
                             (list (string-downcase (string (motion-kind binding)))))
                        (and (typecase binding
                               (motion (motion-char-arg binding))
                               (command (command-char-arg binding))
                               (visual-command (visual-command-char-arg binding)))
                             (list "takes a character"))
                        (and (command-p binding) (command-repeat binding) (list "repeats with .")))))
    (format nil "~A~@[  (~{~A~^, ~})~]" text notes)))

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

(defun help-keymap (doc title map prefix &rest topics)
  "PREFIX distinguishes the topics of maps that share keys (\"v_\" for visual mode)."
  (apply #'help-section doc title topics)
  (loop for (keys binding) in (keymap-entries map)
        do (apply #'help-line doc
                  (format nil "  ~A~18T~A" (format nil "~{~A~^ ~}" keys) (binding-description binding))
                  (mapcar (lambda (k) (concatenate 'string prefix k)) keys))))

(defun short-value (value)
  (let ((s (if (stringp value) (format nil "~S" value) (princ-to-string value))))
    (if (> (length s) 22) (concatenate 'string (subseq s 0 19) "...") s)))

(defun build-help ()
  (let ((doc (make-helpdoc)))
    (help-line doc "lvi help" "help")
    (help-line doc "")
    (help-line doc "  :help TOPIC jumps to an ex command (:help :s), a key (:help dd, :help ^]),")
    (help-line doc "  an option (:help tabstop) or a section. ^^ returns to your file, / searches.")
    (help-line doc "  Everything below is read from the running editor, so it includes whatever")
    (help-line doc "  init.lisp added. README.md has the longer explanations.")
    (help-line doc "")
    (help-line doc "  Sections:  ex  motions  operators  commands  objects  visual  insert")
    (help-line doc "             cmdline  registers  options  events  startup  more")

    (help-section doc "EX COMMANDS" "ex" ":")
    (help-line doc "  Addresses: N . $ 'x /re/ ?re? +N -N, joined by , or ; and % for the whole buffer.")
    (help-line doc "  The second column is the shortest abbreviation.")
    (help-line doc "")
    (dolist (c (sort (copy-list *ex-commands*) #'string-lessp :key #'excmd-name))
      (let* ((name (excmd-name c))
             (abbrev (excmd-abbrev c))
             (entry (gethash name *ex-docs*)))
        (help-line doc
                   (format nil "  :~A~:[~;!~]~16T~:[~*~;:~A~]~22T~@[~A  ~]~@[~A~]"
                           name (excmd-bang c) (string/= abbrev name) abbrev
                           (and entry (plusp (length (car entry))) (car entry))
                           (cdr entry))
                   (concatenate 'string ":" name)
                   (and (string/= abbrev name) (concatenate 'string ":" abbrev)))))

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

    (help-section doc "INSERT MODE" "insert")
    (dolist (row '(("<Esc>" "leave insert mode")
                   ("^H <BS>" "delete the character before the cursor")
                   ("^W" "delete the word before the cursor")
                   ("^U" "delete back to the start of the insertion")
                   ("^V" "insert the next key literally")
                   ("^R{register}" "insert the contents of a register")
                   ("^T ^D" "shift the line right or left by shiftwidth")
                   ("^P ^N" "in the REPL buffer: previous or next history entry")
                   ("<CR>" "new line; in the REPL buffer, submit a complete form")))
      (help-line doc (format nil "  ~A~18T~A" (first row) (second row))
                 (concatenate 'string "i_" (first row))))

    (help-section doc "COMMAND LINE (: / ?)" "cmdline" "command-line")
    (dolist (row '(("<CR>" "run the line" "c_<CR>")
                   ("<Esc>" "cancel (so does <BS> on an empty line)" "c_<Esc>")
                   ("<Up> <Down>" "earlier or later line from the history" "c_<Up>" "c_<Down>")
                   ("^U ^W" "delete the line, or the word before the cursor" "c_^U" "c_^W")
                   ("^V" "insert the next key literally" "c_^V")
                   ("^R{register}" "insert the contents of a register" "c_^R")
                   ("^F" "open the history window with the line typed so far ('cedit')"
                    "c_^F" "cedit-key")
                   ("q: q/ q?" "from normal mode: the history window for ex commands or searches"
                    "q:" "q/" "q?" "history-window")))
      (apply #'help-line doc (format nil "  ~A~18T~A" (first row) (second row)) (cddr row)))
    (help-line doc "")
    (help-line doc "  The history window is an ordinary buffer holding every earlier line, oldest")
    (help-line doc "  first. Edit it with any command; Enter in normal mode runs the line under")
    (help-line doc "  the cursor, :q closes the window without running anything.")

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
                         (opt-doc o))
                 (opt-name o) (opt-abbrev o)
                 (format nil "'~A'" (opt-name o))))

    (help-section doc "AUTOCMD EVENTS (:autocmd Event pattern command)" "events")
    (loop for (event . names) in *hook-events*
          do (help-line doc (format nil "  ~{~A~^ ~}~34T~(~S~) for defhook and add-hook" names event)
                        (first names)))

    (help-section doc "STARTUP" "startup" "usage")
    (dolist (line (split-lines (string-right-trim '(#\Newline)
                                                  (with-output-to-string (*standard-output*) (usage)))))
      (help-line doc (concatenate 'string "  " line)))
    (help-line doc "")
    (help-line doc "  Read at startup: $EXINIT or ~/.exrc (ex commands), then ~/.config/lvi/init.lisp (Lisp).")

    (help-section doc "MORE" "more" "lists")
    (dolist (row '((":set" "options changed from their defaults (:set all for all of them)")
                   (":map  :map!" "normal-mode and insert-mode mappings")
                   (":ab" "abbreviations")
                   (":registers  :marks" "register contents and marks")
                   (":args" "the files given on the command line")
                   (":autocmd" "the autocommands in effect")
                   (":tselect" "the matches of the last ^], :tag or :xref")
                   ("K  :describe" "documentation for a Lisp symbol (needs :repl)")
                   (":lisp form" "evaluate anything in the editor, e.g. :lisp (lvi:option :tabstop)")))
      (help-line doc (format nil "  ~A~22T~A" (first row) (second row))))
    doc))

;;; Showing it

(defvar *help-buffer* nil "The buffer :help reuses.")

(defun help-buffer-p (b) (eq (buffer-kind b) :help))

(defun help-topic-line (doc topic)
  "Line of TOPIC in DOC, or NIL."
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
            (and c (look (concatenate 'string ":" (excmd-name c)))))
          (position-if (lambda (line) (search topic line :test #'char-equal))
                       (helpdoc-lines doc))))))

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
    (switch-to-buffer ed b)
    (setf (editor-mode ed) :normal
          (editor-redraw-full ed) t
          (window-top ed) line)
    (set-cursor ed line 0)
    (set-message ed "~:[Help for ~A~;lvi help~*~]: ^^ returns to your file" (string= topic "") topic)))

(defex "help" (:abbrev "h" :range :none :bar nil) (ed inv)
  (show-help ed (trim-blanks (exinv-args inv))))
