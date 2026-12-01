;;;; tags.lisp — go to definition (^] ^T :tag) and cross references (:xref)
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; ^] asks the connected Lisp where the symbol under the cursor is defined.
;;;; Without a connection, or when the Lisp knows nothing, it looks for a
;;;; definition form in the current buffer and then in a ctags "tags" file.
;;;; The place jumped from goes on the tag stack; ^T returns to it.
;;;;
;;;; Every lookup leaves its results in the editor's match list: :tnext and
;;;; :tprevious step through it, :tselect shows it in a list buffer where Enter
;;;; jumps to the entry under the cursor. :xref fills the same list from the
;;;; Lisp's cross-reference database.

(in-package #:lvi)

(defstruct loc
  label      ; what is shown in the list
  buffer     ; a buffer, for places with no file
  path       ; absolute file name
  line col   ; 0-based, when known
  position   ; 1-based character position in the file (Swank)
  snippet    ; text expected at POSITION (Swank)
  pattern)   ; text the target line starts with (ctags)

;;; Moving between buffers and files

(defun absolute-namestring (path)
  (namestring (merge-pathnames path)))

(defun same-file-p (a b)
  "True if A and B name the same file, by name or through symbolic links."
  (or (string= (absolute-namestring a) (absolute-namestring b))
      (let ((ta (ignore-errors (probe-file a)))
            (tb (ignore-errors (probe-file b))))
        (and ta tb (equal ta tb)))))

(defun buffer-visits-p (b path)
  (and b (buffer-pathname b) (same-file-p (buffer-pathname b) path)))

(defun visit-place (ed buffer path)
  "Make BUFFER, or else the file PATH, current without losing unsaved changes."
  (let ((cur (editor-buffer ed))
        (alt (editor-alternate-buffer ed)))
    (flet ((check-leaving ()
             (when (and (file-buffer-p cur) (not (can-abandon-p ed)))
               (vi-error "No write since last change for ~A" (buffer-display-name cur)))))
      (cond ((and buffer (eq buffer cur)))
            ((and buffer (member buffer (file-buffers ed)))
             (check-leaving)
             (show-file-buffer ed buffer))
            ((and buffer (or (eq buffer alt) (eq buffer (editor-list-buffer ed))))
             (switch-to-buffer ed buffer))
            ((null path) (vi-error "That buffer is no longer open"))
            ((buffer-visits-p cur path))
            (t
             (check-leaving)
             (unless (or (find-file-buffer ed path) (probe-file path))
               (vi-error "~A: no such file" path))
             (edit-file ed path))))))

(defun nearest-occurrence (text string near)
  "Start of the occurrence of TEXT in STRING closest to offset NEAR, or NIL."
  (let ((best nil))
    (loop for start = 0 then (1+ pos)
          for pos = (search text string :start2 start)
          while pos
          do (when (or (null best) (< (abs (- pos near)) (abs (- best near))))
               (setf best pos))
             (when (> pos near) (return)))
    best))

(defun loc-target (b loc)
  "Line and column of LOC in buffer B, which holds its file."
  (cond ((loc-line loc)
         (values (min (loc-line loc) (last-line b)) (or (loc-col loc) 0)))
        ((loc-position loc)
         (let* ((off (max 0 (min (1- (loc-position loc)) (buffer-length b))))
                (snippet (first (split-lines (or (loc-snippet loc) "")))))
           ;; The file may have changed since it was compiled: trust the snippet.
           (when (and snippet (plusp (length snippet))
                      (string/= snippet (buffer-substring b off (min (buffer-length b)
                                                                     (+ off (length snippet))))))
             (setf off (or (nearest-occurrence snippet (buffer-string b) off) off)))
           (offset-pos b off)))
        ((loc-pattern loc)
         (let ((line (or (map-lines b (lambda (l text)
                                        (and (string-prefix-p (loc-pattern loc) text) l))
                                    0 (last-line b))
                         (vi-error "Tag pattern not found: ~A" (loc-pattern loc)))))
           (values line (first-nonblank-col (line-text b line)))))
        (t (values 0 0))))

;;; The match list

(defun current-place (ed)
  (let ((b (editor-buffer ed)))
    (list b (and (buffer-pathname b) (absolute-namestring (buffer-pathname b)))
          (cursor-line ed) (cursor-col ed))))

(defun jump-to-match (ed index &key push)
  "Go to match INDEX. With PUSH, put the place left on the tag stack."
  (let* ((matches (editor-matches ed))
         (loc (or (nth index matches) (vi-error "No such match")))
         (origin (current-place ed)))
    (when (file-buffer-p (editor-buffer ed)) (set-jump-mark ed))
    (visit-place ed (loc-buffer loc) (loc-path loc))
    (multiple-value-bind (line col) (loc-target (editor-buffer ed) loc)
      (set-cursor ed line col))
    (when push (push origin (editor-tag-stack ed)))
    (setf (editor-match-index ed) index)
    (when (rest matches)
      (set-message ed "~A (~D of ~D; :cnext :cprevious :clist)"
                   (loc-label loc) (1+ index) (length matches)))))

(defun set-matches (ed locs title)
  (setf (editor-matches ed) locs
        (editor-match-index ed) 0
        (editor-match-title ed) title))

(defun pop-tag (ed)
  (let ((origin (or (first (editor-tag-stack ed)) (vi-error "Tag stack is empty"))))
    (destructuring-bind (buffer path line col) origin
      (visit-place ed buffer path)
      (pop (editor-tag-stack ed))
      (set-cursor ed line col))))

;;; The list buffer

(defun loc-display-line (loc texts)
  "1-based line of LOC for the list, reading its file if need be. TEXTS caches file contents."
  (cond ((loc-line loc) (1+ (loc-line loc)))
        ((and (loc-position loc) (loc-path loc))
         (let ((text (or (gethash (loc-path loc) texts)
                         (setf (gethash (loc-path loc) texts)
                               (or (ignore-errors (decode-text (read-file-octets (loc-path loc))))
                                   "")))))
           (and (plusp (length text))
                (1+ (count #\Newline text :end (max 0 (min (length text) (1- (loc-position loc)))))))))))

(defun loc-display-path (loc)
  (cond ((loc-path loc) (enough-namestring (loc-path loc) (absolute-namestring "")))
        ((loc-buffer loc) (buffer-display-name (loc-buffer loc)))
        (t "?")))

(defun match-list-text (ed)
  (let ((texts (make-hash-table :test 'equal)))
    (format nil "~A~{~%~A~}"
            (editor-match-title ed)
            (loop for loc in (editor-matches ed) for i from 1
                  collect (format nil "~3D  ~A~@[:~D~]  ~A" i (loc-display-path loc)
                                  (loc-display-line loc texts)
                                  (substitute #\Space #\Newline (or (loc-label loc) "")))))))

(defun show-match-list (ed)
  "Show the matches in the list buffer."
  (unless (editor-matches ed) (vi-error "No matches: use :grep, :make, ^], :tag or :xref first"))
  (let ((b (or (editor-list-buffer ed)
               (let ((nb (make-buffer)))
                 (setf (buffer-kind nb) :list
                       (editor-list-buffer ed) nb)
                 nb)))
        (alt (editor-alternate-buffer ed)))
    ;; Keep the file buffer reachable: from a REPL, go through the file behind it.
    (when (and (not (file-buffer-p (editor-buffer ed))) (not (eq (editor-buffer ed) b))
               alt (file-buffer-p alt))
      (switch-to-buffer ed alt))
    (set-buffer-string b (match-list-text ed))
    (switch-to-buffer ed b)
    (setf (editor-mode ed) :normal
          (editor-redraw-full ed) t)
    (set-cursor ed (1+ (editor-match-index ed)) 0)
    (set-message ed "Enter jumps to the entry under the cursor, ^T comes back")))

(defun list-buffer-p (ed)
  (eq (buffer-kind (editor-buffer ed)) :list))

(defun select-list-entry (ed)
  "Enter in the list buffer."
  (let ((index (1- (cursor-line ed))))
    (unless (< -1 index (length (editor-matches ed))) (vi-error "No entry on this line"))
    (jump-to-match ed index :push t)))

;;; Finding definitions

(defun live-connection (ed)
  (let ((repl (current-repl ed)))
    (and repl (not (conn-closed (repl-connection repl))) (repl-connection repl))))

(defun buffer-package (ed)
  "Name of the package of the nearest IN-PACKAGE form at or above the cursor, or NIL."
  (let ((b (editor-buffer ed)))
    (when (file-buffer-p b)
      (map-lines-backward
       b (lambda (l text)
           (declare (ignore l))
           (multiple-value-bind (match regs)
               (cl-ppcre:scan-to-strings
                "(?i)^\\s*\\(\\s*(?:cl:|common-lisp:)?in-package\\s+[#:'\"]*([^\\s)\"]+)" text)
             (and match (string-upcase (aref regs 0)))))
       (cursor-line ed) 0))))

(defun swank-location (label location)
  "A LOC for Swank's (:location buffer position hints), or NIL if it names no file."
  (when (and (consp location) (eq (first location) :location))
    (destructuring-bind (&optional buffer position hints &rest more) (rest location)
      (declare (ignore more))
      (let ((path (case (and (consp buffer) (first buffer))
                    (:file (second buffer))
                    (:buffer-and-file (third buffer))))
            (snippet (and (consp hints) (getf hints :snippet))))
        (when (and (stringp path) (consp position))
          (let ((loc (make-loc :label (if (stringp label) label (princ-to-string label))
                               :path (absolute-namestring path)
                               :snippet (and (stringp snippet) snippet))))
            (case (first position)
              (:position (setf (loc-position loc) (second position)))
              (:offset (setf (loc-position loc) (+ (second position) (third position))))
              (:line (setf (loc-line loc) (max 0 (1- (second position)))
                           (loc-col loc) (or (third position) 0)))
              (t (setf (loc-line loc) 0)))
            loc))))))

(defun swank-locations (list)
  "LOCs for a list of (label location) pairs from Swank."
  (and (listp list)
       (loop for entry in list
             for loc = (and (consp entry) (swank-location (first entry) (second entry)))
             when loc collect loc)))

(defun definition-scanner (name)
  (cl-ppcre:create-scanner
   (format nil "^\\s*\\(\\s*(?:[^\\s()]*:)?def[^\\s()]*\\s+\\(?\\s*(?:setf\\s+)?(?:[^\\s()]*:)?~A(?=[\\s()]|$)"
           (cl-ppcre:quote-meta-chars (strip-package-prefix name)))
   :case-insensitive-mode t))

(defun buffer-definitions (ed name)
  "Definition forms for NAME in the current buffer."
  (let ((b (editor-buffer ed))
        (scanner (definition-scanner name))
        (locs '()))
    (when (file-buffer-p b)
      (map-lines b (lambda (l text)
                     (when (cl-ppcre:scan scanner text)
                       (push (make-loc :label (trim-blanks text) :buffer b
                                       :path (and (buffer-pathname b)
                                                  (absolute-namestring (buffer-pathname b)))
                                       :line l :col (first-nonblank-col text))
                             locs))
                     nil)
                 0 (last-line b)))
    (nreverse locs)))

(defun tags-files (ed)
  "Existing tags files: beside the current file, then in the working directory."
  (let* ((p (buffer-pathname (editor-buffer ed)))
         (candidates (list (and p (merge-pathnames "tags" (uiop:pathname-directory-pathname
                                                               (merge-pathnames p))))
                           (merge-pathnames "tags"))))
    (remove-duplicates (loop for c in candidates
                             when (and c (probe-file c)) collect (namestring c))
                       :test #'same-file-p :from-end t)))

(defun unescape-tag-pattern (s)
  (with-output-to-string (out)
    (loop with i = 0 while (< i (length s))
          do (when (and (char= (char s i) #\\) (< (1+ i) (length s))) (incf i))
             (write-char (char s i) out)
             (incf i))))

(defun parse-tag-line (line directory)
  "A LOC for one line of a ctags file (name TAB file TAB address), or NIL."
  (let* ((tab1 (position #\Tab line))
         (tab2 (and tab1 (position #\Tab line :start (1+ tab1)))))
    (when (and tab2 (not (string-prefix-p "!_" line)))
      (let* ((file (subseq line (1+ tab1) tab2))
             (address (subseq line (1+ tab2)))
             (address (subseq address 0 (or (search ";\"" address) (length address))))
             (loc (make-loc :label (subseq line 0 tab1)
                            :path (namestring (merge-pathnames file directory)))))
        (cond ((and (plusp (length address)) (every #'digit-char-p address))
               (setf (loc-line loc) (max 0 (1- (parse-integer address)))))
              ((and (> (length address) 2) (find (char address 0) "/?"))
               (let* ((body (subseq address 1 (1- (length address))))
                      (body (if (string-prefix-p "^" body) (subseq body 1) body))
                      (body (if (and (plusp (length body)) (char= (char body (1- (length body))) #\$))
                                (subseq body 0 (1- (length body)))
                                body)))
                 (setf (loc-pattern loc) (unescape-tag-pattern body))))
              (t (setf (loc-line loc) 0)))
        loc))))

(defun tags-file-definitions (ed name)
  (let ((name (strip-package-prefix name)))
    (loop for file in (tags-files ed)
          append (with-open-file (in file :external-format '(:utf-8 :replacement #\?))
                   (loop for line = (read-line in nil)
                         while line
                         when (let ((tab (position #\Tab line)))
                                (and tab (string-equal name line :end2 tab)))
                           collect (parse-tag-line line (directory-namestring file)) into locs
                         finally (return (remove nil locs)))))))

(defun local-definitions (ed name)
  (or (buffer-definitions ed name) (tags-file-definitions ed name)))

(defun find-tag (ed name)
  "Jump to the definition of NAME, pushing the current place on the tag stack."
  (let ((conn (live-connection ed)))
    (flet ((finish (locs)
             (let ((locs (or locs (local-definitions ed name)
                             (vi-error "No definition found for ~A" name))))
               (set-matches ed locs (format nil "Definitions of ~A" name))
               (jump-to-match ed 0 :push t))))
      (if conn
          (swank-rex conn (format nil "(swank:find-definitions-for-emacs ~A)" (lisp-string name))
                     (lambda (result)
                       (finish (and (eq (first result) :ok) (swank-locations (second result)))))
                     :package (buffer-package ed))
          (finish nil)))))

(defun symbol-at-cursor-or-lose (ed)
  (or (symbol-under-cursor ed) (vi-error "No identifier under cursor")))

(defcommand tag-jump ("<C-]>") (:undo nil) (ed cmd)
  "Go to the definition of the symbol under the cursor; ^T comes back.
A connected Lisp is asked first, then the buffer is searched for a definition
form, then a tags file. With several definitions it goes to the first: :cnext
and :clist reach the others. In the help it goes to what the help says of
the name under the cursor."
  (if (help-buffer-p (editor-buffer ed))
      (follow-help-link ed)
      (find-tag ed (symbol-at-cursor-or-lose ed))))

(defcommand tag-pop ("<C-t>") (:undo nil) (ed cmd)
  "Go back to where the last ^] or jump from a list came from.
In the inspector, back to the object inspected before; in the help, to the
part of it read before."
  (let ((back (buffer-property (editor-buffer ed) :back-fn)))
    (if back (funcall back ed) (pop-tag ed))))

(defex "tag" (:abbrev "ta" :args "[name]" :range :none) (ed inv)
  "Go to the definition of a name: the one given, or the symbol under the cursor (^]).
A connected Lisp is asked first, then the buffer is searched for a definition
form, then a tags file beside the file or in the working directory. ^T or
:pop comes back."
  (let ((name (trim-blanks (exinv-args inv))))
    (find-tag ed (if (string= name "") (symbol-at-cursor-or-lose ed) name))))

(defex "pop" (:abbrev "po" :range :none) (ed inv)
  "Go back to where the last jump to a definition or a match came from (^T)."
  (pop-tag ed))

(defun step-match (ed delta)
  (let ((n (length (editor-matches ed))))
    (when (zerop n) (vi-error "No matches: use :grep, :make, ^], :tag or :xref first"))
    (let ((index (+ (editor-match-index ed) delta)))
      (unless (< -1 index n) (vi-error "No more matches"))
      (jump-to-match ed index)
      (unless (rest (editor-matches ed)) (set-message ed "Only one match")))))

(defex "tnext" (:abbrev "tn" :range :none) (ed inv)
  "Go to the next match of the match list: the same as :cnext."
  (step-match ed 1))

(defex "tprevious" (:abbrev "tp" :range :none) (ed inv)
  "Go to the previous match of the match list: the same as :cprevious."
  (step-match ed -1))

(defex "tNext" (:abbrev "tN" :range :none) (ed inv)
  "Go to the previous match of the match list: the same as :cprevious."
  (step-match ed -1))

(defex "tselect" (:abbrev "ts" :args "[number]" :range :none) (ed inv)
  "Go to a match by its number; without a number, show the match list."
  (let ((arg (trim-blanks (exinv-args inv))))
    (if (string= arg "")
        (show-match-list ed)
        (let ((n (or (parse-integer arg :junk-allowed t) (ex-error "Usage: tselect [number]"))))
          (unless (<= 1 n (length (editor-matches ed))) (ex-error "No match ~D" n))
          (jump-to-match ed (1- n) :push t)))))

;;; Cross references

(defparameter *xref-kinds*
  '(("calls" ":calls" "Callers of")
    ("callers" ":calls" "Callers of")
    ("callees" ":calls-who" "Functions called by")
    ("references" ":references" "References to")
    ("refs" ":references" "References to")
    ("binds" ":binds" "Bindings of")
    ("sets" ":sets" "Assignments to")
    ("macroexpands" ":macroexpands" "Expansions of")
    ("specializes" ":specializes" "Methods specialized on"))
  "(:xref keyword, Swank xref type, title prefix).")

(defun xref-remote (ed kind name)
  (let ((conn (require-connection ed))
        (entry (or (assoc kind *xref-kinds* :test #'string-equal)
                   (vi-error "Unknown xref kind ~A: use ~{~A~^, ~}" kind
                             (remove "callers" (remove "refs" (mapcar #'first *xref-kinds*)
                                                       :test #'string=)
                                     :test #'string=)))))
    (swank-rex conn (format nil "(swank:xref '~A '~A)" (second entry) (lisp-string name))
               (lambda (result)
                 (let ((value (and (eq (first result) :ok) (second result))))
                   (cond ((not (eq (first result) :ok))
                          (vi-error "Xref aborted: ~A" (second result)))
                         ((eq value :not-implemented)
                          (vi-error "This Lisp does not implement xref ~A" kind))
                         (t
                          (let ((locs (or (swank-locations value)
                                          (vi-error "~A ~A: nothing found" (third entry) name))))
                            (set-matches ed locs (format nil "~A ~A" (third entry) name))
                            (show-match-list ed))))))
               :package (buffer-package ed))))

(defex "xref" (:complete '("calls" "callees" "references" "binds" "sets" "macroexpands" "specializes") :abbrev "xr" :args "[kind] [name]" :range :none) (ed inv)
  "List where a Lisp name is used, as the connected Lisp knows it.
A kind, then a name (else the symbol under the cursor): calls (the default:
who calls it), callees, references, binds, sets, macroexpands, specializes.
The places become the match list."
  (let* ((words (split-sequence-blanks (exinv-args inv)))
         (known (and words (assoc (first words) *xref-kinds* :test #'string-equal))))
    (cond ((null words) (xref-remote ed "calls" (symbol-at-cursor-or-lose ed)))
          ((and known (rest words)) (xref-remote ed (first words) (second words)))
          (known (xref-remote ed (first words) (symbol-at-cursor-or-lose ed)))
          ((rest words) (xref-remote ed (first words) (second words)))
          (t (xref-remote ed "calls" (first words))))))
