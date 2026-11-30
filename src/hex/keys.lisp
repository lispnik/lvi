;;;; hex/keys.lisp — the hex view: its key commands
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defvar *hex-map* (make-keymap))

(defparameter *hex-delegated-keys*
  (list #\u (ctrl #\r) (ctrl #\w) #\Z (ctrl #\^) (ctrl #\l) (ctrl #\g) (ctrl #\z) #\q #\@)
  "First keys of commands a hex view passes to normal mode unchanged.")

(defvar *hex-register* nil "The register named before the hex view command that is running, or NIL.")

(defmacro defhex (name keys (ed count) &body body)
  "Define a hex view command. BODY begins with a documentation string, which is
the function's. COUNT is the number typed before it, or NIL."
  (multiple-value-bind (doc body) (take-docstring (format nil "The hex view command ~(~A~)" name) body)
    `(progn
       (defun ,name (,ed ,count) ,doc (declare (ignorable ,ed ,count)) ,@body)
       (dolist (k ',keys) (keymap-bind *hex-map* k ',name))
       ',name)))

(defun hex-read-command (ed)
  "Read a register, a count and a command: (values function count register), or :DELEGATE."
  (let ((count nil) (register nil) (prefix '()) (k (next-key ed)))
    (loop
      (cond ((and (eql k #\") (null register))
             (let ((name (next-char ed)))
               (setf register (check-register name))
               (setf prefix (append prefix (list k name)))))
            ((and (characterp k) (digit-char-p k) (or count (char/= k #\0)))
             (setf count (+ (* 10 (or count 0)) (digit-char-p k))
                   prefix (append prefix (list k))))
            (t (return)))
      (setf k (next-key ed)))
    (let ((keys (list k)))
      (loop
        (let ((fn (keymap-lookup *hex-map* keys)))
          (cond (fn (return (values fn count register)))
                ((keymap-prefix-p *hex-map* keys)
                 (setf keys (append keys (list (next-key ed)))))
                ((member (first keys) *hex-delegated-keys*)
                 (push-keys ed (append prefix keys) :noremap t)
                 (return :delegate))
                (t (vi-error))))))))

(defun hex-execute-next (ed)
  (multiple-value-bind (fn count register) (hex-read-command ed)
    (let* ((b (editor-buffer ed))
           (before (buffer-text b))
           (selected (multiple-value-bind (s e) (hex-selection-range ed) (and s (- e s))))
           (log (make-array 8 :adjustable t :fill-pointer 0)))
      (setf (buffer-hex-highlight b) nil)
      ;; The window follows the cursor when it is drawn; commands that scroll need it now.
      (hex-scroll-to-cursor ed (hex-geometry ed))
      (if (eq fn :delegate)
          (let ((cmd (read-normal-command ed)))
            (when cmd (execute-cmd ed cmd)))
          (unwind-protect
               (let ((*hex-register* register)
                     (*key-log* log))
                 (funcall fn ed count))
            ;; A command that changed bytes is what . repeats, with the keys it read.
            (when (and (eq b (editor-buffer ed)) (hex-buffer-p b)
                       (not (eq before (buffer-text b)))
                       (not (eq fn 'hex-repeat)))
              (setf (editor-hex-last-change ed)
                    (list fn count register (coerce log 'list) selected)))))
      (when (hex-buffer-p (editor-buffer ed))
        (clamp-cursor ed)
        (hex-sync-peer ed)))))

(defhex hex-repeat (".") (ed count)
  "Repeat the last change to the bytes.
A change that was made to a selection is made to as many bytes from the cursor."
  (destructuring-bind (&optional fn old-count register keys selected) (editor-hex-last-change ed)
    (unless fn (vi-error "No change to repeat"))
    (let ((b (editor-buffer ed)) (off (cursor-offset ed)))
      ;; A command that acted on a selection acts on as many bytes from the cursor.
      (when (and selected (not (buffer-hex-anchor b)))
        (when (>= off (buffer-length b)) (vi-error "No bytes here"))
        (setf (buffer-hex-anchor b) off)
        (hex-goto ed (min (hex-last-offset b) (+ off selected -1))))
      (let ((source (push-keys ed keys :noremap t :barrier t)))
        (unwind-protect
             (let ((*hex-register* register) (*key-log* nil))
               (funcall fn ed (or count old-count)))
          (pop-source ed source)
          (setf (buffer-hex-anchor b) nil))))))

;;; Movement

(defun hex-move (ed delta)
  (hex-goto ed (+ (cursor-offset ed) delta)))

(defhex hex-left ("h" "<Left>" "<BS>") (ed count)
  "Left one byte."
  (hex-move ed (- (or count 1))))
(defhex hex-right ("l" "<Right>" "<Space>") (ed count)
  "Right one byte."
  (hex-move ed (or count 1)))
(defhex hex-down ("j" "<Down>" "<C-n>" "<CR>") (ed count)
  "Down one row."
  (hex-move ed (* (or count 1) (hexgeo-cols (hex-geometry ed)))))
(defhex hex-up ("k" "<Up>" "<C-p>") (ed count)
  "Up one row."
  (let ((step (hexgeo-cols (hex-geometry ed))) (off (cursor-offset ed)))
    (hex-goto ed (- off (* step (min (or count 1) (floor off step)))))))

(defun hex-word-size (ed)
  (let ((group (hexgeo-group (hex-geometry ed))))
    (if (> group 1) group 4)))

(defhex hex-word-forward ("w") (ed count)
  "Forward to the start of the next group of bytes: 'hexgroup' bytes, or 4."
  (let ((size (hex-word-size ed)) (off (cursor-offset ed)))
    (hex-goto ed (* size (+ (floor off size) (or count 1))))))
(defhex hex-word-backward ("b") (ed count)
  "Back to the start of the group of bytes, or of the group before."
  (let ((size (hex-word-size ed)) (off (cursor-offset ed)))
    (hex-goto ed (* size (max 0 (- (ceiling off size) (or count 1)))))))

(defhex hex-row-first ("0" "^" "<Home>") (ed count)
  "To the first byte of the row."
  (let ((geo (hex-geometry ed)))
    (hex-goto ed (hex-row-start geo (hex-row-of geo (cursor-offset ed))))))
(defhex hex-row-last ("$" "<End>") (ed count)
  "To the last byte of the row."
  (let* ((geo (hex-geometry ed)) (size (buffer-length (editor-buffer ed))))
    (hex-goto ed (max 0 (1- (hex-row-end geo (hex-row-of geo (cursor-offset ed)) size))))))

(defhex hex-first ("gg") (ed count)
  "To the first byte; with a count, to that offset."
  (set-jump-mark ed)
  (hex-goto ed (or count 0)))
(defhex hex-last ("G") (ed count)
  "To the last byte; with a count, to that offset."
  (set-jump-mark ed)
  (hex-goto ed (or count (hex-last-offset (editor-buffer ed)))))

(defun hex-scroll (ed rows)
  "Move the cursor and the window ROWS rows."
  (let ((step (hexgeo-cols (hex-geometry ed))))
    (setf (window-top ed) (max 0 (+ (window-top ed) rows)))
    (hex-move ed (* rows step))))

(defhex hex-page-down ("<C-f>" "<PageDown>") (ed count)
  "Scroll forward a window of rows."
  (hex-scroll ed (* (or count 1) (max 1 (- (hex-data-rows ed) 2)))))
(defhex hex-page-up ("<C-b>" "<PageUp>") (ed count)
  "Scroll back a window of rows."
  (hex-scroll ed (- (* (or count 1) (max 1 (- (hex-data-rows ed) 2))))))
(defhex hex-half-down ("<C-d>") (ed count)
  "Scroll forward half a window of rows."
  (hex-scroll ed (or count (max 1 (floor (hex-data-rows ed) 2)))))
(defhex hex-half-up ("<C-u>") (ed count)
  "Scroll back half a window of rows."
  (hex-scroll ed (- (or count (max 1 (floor (hex-data-rows ed) 2))))))

(defhex hex-line-down ("<C-e>") (ed count)
  "Scroll the rows up by one."
  (let* ((geo (hex-geometry ed)) (n (or count 1)))
    (setf (window-top ed) (min (hex-row-of geo (buffer-length (editor-buffer ed))) (+ (window-top ed) n)))
    (when (< (hex-row-of geo (cursor-offset ed)) (window-top ed))
      (hex-move ed (* (hexgeo-cols geo) (- (window-top ed) (hex-row-of geo (cursor-offset ed))))))))
(defhex hex-line-up ("<C-y>") (ed count)
  "Scroll the rows down by one."
  (let* ((geo (hex-geometry ed)))
    (setf (window-top ed) (max 0 (- (window-top ed) (or count 1))))
    (let ((bottom (+ (window-top ed) (hex-visible-rows geo (window-top ed) (hex-data-rows ed)) -1))
          (row (hex-row-of geo (cursor-offset ed))))
      (when (> row bottom)
        (hex-move ed (- (* (hexgeo-cols geo) (- row bottom))))))))

(defun hex-paragraph-rows (ed)
  (let ((para (hexgeo-para (hex-geometry ed)))) (if (plusp para) para 16)))

(defhex hex-paragraph-forward ("}") (ed count)
  "Forward a paragraph of rows: 'hexpara' rows, or 16."
  (let* ((geo (hex-geometry ed)) (para (hex-paragraph-rows ed))
         (row (hex-row-of geo (cursor-offset ed))))
    (set-jump-mark ed)
    (hex-goto ed (hex-row-start geo (* para (+ (floor row para) (or count 1)))))))
(defhex hex-paragraph-backward ("{") (ed count)
  "Back a paragraph of rows: 'hexpara' rows, or 16."
  (let* ((geo (hex-geometry ed)) (para (hex-paragraph-rows ed))
         (off (cursor-offset ed))
         (row (hex-row-of geo off))
         ;; From inside a paragraph, its start; from its start, the one before.
         (at-start (= off (hex-row-start geo (* para (floor row para)))))
         (target (- (floor row para) (if at-start (or count 1) (1- (or count 1))))))
    (set-jump-mark ed)
    (hex-goto ed (hex-row-start geo (* para (max 0 target))))))

(defhex hex-switch-pane ("<Tab>") (ed count)
  "Move between the hex pane and the text pane; what is typed is read as that pane shows bytes."
  (let ((b (editor-buffer ed)))
    (setf (buffer-hex-pane b) (if (eq (buffer-hex-pane b) :hex) :text :hex)
          (buffer-hex-nibble b) 0)))

(defhex hex-set-mark ("m") (ed count)
  "Set the mark named by the letter typed next on the byte under the cursor."
  (let ((ch (next-char ed)))
    (unless (alpha-char-p ch) (vi-error))
    (set-mark (editor-buffer ed) ch (cursor-offset ed))))

(defun hex-goto-mark (ed)
  (let* ((ch (next-char ed))
         (name (if (find ch "'`") #\' ch))
         (off (or (get-mark (editor-buffer ed) name) (vi-error "Mark not set"))))
    (set-jump-mark ed)
    (hex-goto ed off)))
(defhex hex-mark-jump ("'" "`") (ed count)
  "To the byte of the mark named by the letter typed next."
  (hex-goto-mark ed))

;;; Selecting

(defhex hex-select ("v") (ed count)
  "Start selecting bytes, or stop; moving extends the selection, a command or : acts on it."
  (let ((b (editor-buffer ed)))
    (setf (buffer-hex-anchor b) (if (buffer-hex-anchor b) nil (cursor-offset ed)))))

(defhex hex-select-swap ("o") (ed count)
  "Move the cursor to the other end of the selection."
  (let* ((b (editor-buffer ed)) (anchor (buffer-hex-anchor b)))
    (when anchor
      (setf (buffer-hex-anchor b) (cursor-offset ed))
      (hex-goto ed anchor))))

(defhex hex-escape ("<Esc>") (ed count)
  "Cancel the selection."
  (let ((b (editor-buffer ed)))
    (setf (buffer-hex-anchor b) nil (buffer-hex-nibble b) 0)))

(defun hex-end-selection (ed)
  (setf (buffer-hex-anchor (editor-buffer ed)) nil))

;;; Changing bytes

(defun hex-replace-bytes (ed start end chars)
  "Replace bytes [START,END) with the byte characters CHARS."
  (buffer-replace (editor-buffer ed) start end chars))

(defun hex-overwrite (ed offset chars)
  "Write CHARS over the bytes at OFFSET, extending the buffer at its end."
  (let ((size (buffer-length (editor-buffer ed))))
    (hex-replace-bytes ed offset (min size (+ offset (length chars))) chars)))

(defun hex-yank-range (ed start end kind)
  (register-store ed *hex-register* (buffer-substring (editor-buffer ed) start end) nil :kind kind))

(defhex hex-yank ("y") (ed count)
  "Copy the selected bytes, or count bytes from the cursor, into a register."
  (multiple-value-bind (s e) (hex-range ed count)
    (hex-yank-range ed s e :yank)
    (hex-end-selection ed)
    (hex-goto ed s)
    (set-message ed "~D byte~:P yanked" (- e s))))

(defun hex-delete-range (ed start end)
  (when (< start end)
    (hex-yank-range ed start end :delete)
    (with-change-group (ed)
      (hex-replace-bytes ed start end "")
      (hex-goto ed start))
    (when (> (- end start) 1) (set-message ed "~D bytes deleted" (- end start)))))

(defhex hex-delete ("x" "d" "<Del>") (ed count)
  "Delete the selected bytes, or count bytes from the cursor, into a register."
  (multiple-value-bind (s e) (hex-range ed count)
    (hex-end-selection ed)
    (hex-delete-range ed s e)))

(defhex hex-delete-before ("X") (ed count)
  "Delete the byte before the cursor, or count bytes."
  (let ((off (cursor-offset ed)))
    (hex-end-selection ed)
    (hex-delete-range ed (max 0 (- off (or count 1))) off)))

(defun hex-read-byte (ed)
  "Read one byte from the keyboard for the pane the cursor is in: two hex
digits, or a character (the first byte of its UTF-8 form). Returns byte characters."
  (let ((b (editor-buffer ed)))
    (if (eq (buffer-hex-pane b) :text)
        (let ((k (next-key ed)))
          (cond ((key-enter-p k) (string (byte-char 10)))
                ((and (characterp k) (not (eql k +esc+))) (text-to-byte-chars (string k)))
                (t (cancel-silently))))
        (let* ((hi (digit-char-p (next-char ed) 16))
               (lo (and hi (digit-char-p (next-char ed) 16))))
          (unless lo (vi-error "Two hex digits are needed (Tab changes to the text pane)"))
          (string (byte-char (+ (* 16 hi) lo)))))))

(defhex hex-replace-one ("r") (ed count)
  "Replace the byte under the cursor: two hex digits, or a character in the text pane.
With a selection, every selected byte becomes that byte."
  (let* ((b (editor-buffer ed)) (chars (hex-read-byte ed)))
    (multiple-value-bind (s e) (hex-selection-range ed)
      (with-change-group (ed)
        (cond (s
               ;; Fill the selection with the byte.
               (hex-replace-bytes ed s e (make-string (- e s) :initial-element (char chars 0)))
               (hex-end-selection ed)
               (hex-goto ed s))
              (t
               (let* ((off (cursor-offset ed))
                      (fill (if count (make-string count :initial-element (char chars 0)) chars)))
                 (when (>= off (buffer-length b)) (vi-error "No byte here to replace"))
                 (hex-overwrite ed off fill)
                 (hex-goto ed (+ off (length fill) -1)))))))))

(defun hex-type-nibble (ed digit mode)
  "A hex digit typed in the hex pane."
  (let* ((b (editor-buffer ed)) (off (cursor-offset ed)) (size (buffer-length b)))
    (cond ((zerop (buffer-hex-nibble b))
           (if (and (eq mode :replace) (< off size))
               (let ((old (char-byte (buffer-char b off))))
                 (hex-replace-bytes ed off (1+ off) (string (byte-char (logior (ash digit 4) (logand old 15))))))
               (hex-replace-bytes ed off off (string (byte-char (ash digit 4)))))
           (hex-goto ed off)
           (setf (buffer-hex-nibble b) 1))
          (t
           (let ((old (char-byte (buffer-char b off))))
             (hex-replace-bytes ed off (1+ off) (string (byte-char (logior (logand old #xF0) digit)))))
           (hex-goto ed (1+ off))))))

(defun hex-type-chars (ed chars mode)
  (let ((off (cursor-offset ed)))
    (if (eq mode :replace)
        (hex-overwrite ed off chars)
        (hex-replace-bytes ed off off chars))
    (hex-goto ed (+ off (length chars)))))

(defun hex-input (ed mode)
  "Type bytes until ESC: MODE :INSERT adds them, :REPLACE writes over what is there."
  (let ((b (editor-buffer ed)))
    (hex-end-selection ed)
    (setf (buffer-hex-state b) mode (buffer-hex-nibble b) 0)
    (unwind-protect
         (with-change-group (ed)
           (loop
             (let ((k (next-key ed)))
               (cond ((eql k +esc+) (return))
                     ((eql k #\Tab)
                      (setf (buffer-hex-pane b) (if (eq (buffer-hex-pane b) :hex) :text :hex)
                            (buffer-hex-nibble b) 0))
                     ((key-backspace-p k)
                      (let ((off (cursor-offset ed)))
                        (cond ((plusp (buffer-hex-nibble b)) (setf (buffer-hex-nibble b) 0))
                              ((zerop off))
                              ((eq mode :insert)
                               (hex-replace-bytes ed (1- off) off "")
                               (hex-goto ed (1- off)))
                              (t (hex-goto ed (1- off))))))
                     ((eq (buffer-hex-pane b) :text)
                      (cond ((key-enter-p k) (hex-type-chars ed (string (byte-char 10)) mode))
                            ((characterp k) (hex-type-chars ed (text-to-byte-chars (string k)) mode))))
                     ((and (characterp k) (digit-char-p k 16))
                      (hex-type-nibble ed (digit-char-p k 16) mode))
                     ((and (characterp k) (char= k #\Space)))
                     (t (ring-bell ed))))))
      (setf (buffer-hex-state b) nil
            (buffer-hex-nibble b) 0))))

(defhex hex-replace-mode ("R") (ed count)
  "Type over bytes until <Esc>: hex digits, or characters in the text pane."
  (hex-input ed :replace))
(defhex hex-insert ("i") (ed count)
  "Insert bytes before the cursor until <Esc>: hex digits, or characters in the text pane."
  (hex-input ed :insert))
(defhex hex-append ("a") (ed count)
  "Insert bytes after the cursor until <Esc>."
  (let ((off (cursor-offset ed)))
    (when (< off (buffer-length (editor-buffer ed))) (hex-goto ed (1+ off)))
    (hex-input ed :insert)))
(defhex hex-append-end ("A") (ed count)
  "Insert bytes at the end of the file until <Esc>."
  (hex-goto ed (buffer-length (editor-buffer ed)))
  (hex-input ed :insert))

(defun hex-register-chars (ed)
  (let ((r (register-get ed *hex-register*)))
    (unless r (vi-error "Nothing to put"))
    (text-to-byte-chars (reg-text r))))

(defun hex-put (ed count after)
  (let* ((chars (hex-register-chars ed))
         (b (editor-buffer ed))
         (off (cursor-offset ed))
         (at (if (and after (< off (buffer-length b))) (1+ off) off))
         (all (if (and count (> count 1))
                  (apply #'concatenate 'string (make-list count :initial-element chars))
                  chars)))
    (hex-end-selection ed)
    (with-change-group (ed)
      (hex-replace-bytes ed at at all)
      (hex-goto ed (+ at (max 0 (1- (length all))))))
    (set-message ed "~D byte~:P inserted" (length all))))

(defhex hex-put-after ("p") (ed count)
  "Put a register's bytes after the cursor."
  (hex-put ed count t))
(defhex hex-put-before ("P") (ed count)
  "Put a register's bytes before the cursor."
  (hex-put ed count nil))

;;; Searching, from the keyboard

(defun hex-search-prompt (ed forward)
  (let* ((b (editor-buffer ed))
         (input (read-cmdline ed (if forward "/" "?")))
         (pattern (cond ((string= input "")
                         (or (car (buffer-hex-search b)) (vi-error "No previous search")))
                        ((eq (buffer-hex-pane b) :text) (parse-text-pattern input))
                        (t (or (parse-hex-digits input)
                               (vi-error "Hex pane: type pairs of hex digits (Tab changes to the text pane to search for text)"))))))
    (push-history ed (if forward #\/ #\?) input)
    (setf (buffer-hex-search b) (cons pattern forward))
    (hex-find ed pattern forward)))

(defhex hex-search-forward-command ("/") (ed count)
  "Search forward for bytes: hex digits in the hex pane, text in the text pane.
In the text pane \\xNN stands for a byte."
  (hex-search-prompt ed t))
(defhex hex-search-backward-command ("?") (ed count)
  "Search backward for bytes: hex digits in the hex pane, text in the text pane."
  (hex-search-prompt ed nil))

(defun hex-search-again (ed count reverse)
  (let ((last (buffer-hex-search (editor-buffer ed))))
    (unless last (vi-error "No previous search"))
    (hex-find ed (car last) (if reverse (not (cdr last)) (cdr last)) :count count)))
(defhex hex-search-next ("n") (ed count)
  "Repeat the last search for bytes, in the direction it was made."
  (hex-search-again ed count nil))
(defhex hex-search-previous ("N") (ed count)
  "Repeat the last search for bytes, in the opposite direction."
  (hex-search-again ed count t))

;;; Display toggles

(defhex hex-toggle-endian ("ge") (ed count)
  "Read the bytes at the cursor as little endian or big endian: the 'bigendian' option."
  (setf (option :bigendian) (not (option :bigendian)))
  (set-message ed "~:[little~;big~]-endian" (option :bigendian)))

(defhex hex-toggle-inspector ("gi") (ed count)
  "Show or hide the inspector under the rows: the 'hexinspect' option."
  (setf (option :hexinspect) (not (option :hexinspect))))

;;; Ex commands from a hex view

(defhex hex-ex (":") (ed count)
  "Read an ex command on the command line; from a selection it acts on the selected bytes.
A number alone goes to that offset: :1024, :0x400, :+16."
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (s e) (hex-selection-range ed)
      (let ((*hex-selection* (and s (cons s e))))
        (unwind-protect (ex-prompt ed "")
          (when s (setf (buffer-hex-anchor b) nil)))))))

(defun parse-offset (text &optional current)
  "The offset TEXT names: decimal, 0x hex, or with CURRENT a +N or -N relative to it. NIL if it is none."
  (let* ((s (trim-blanks text))
         (relative (and current (plusp (length s)) (find (char s 0) "+-")))
         (body (if relative (subseq s 1) s))
         (hex (string-prefix-p "0x" (string-downcase body)))
         (digits (if hex (subseq body 2) body))
         (radix (if hex 16 10)))
    (when (and (plusp (length digits)) (every (lambda (ch) (digit-char-p ch radix)) digits))
      (let ((n (parse-integer digits :radix radix)))
        (cond ((null relative) n)
              ((char= relative #\+) (+ current n))
              (t (- current n)))))))

(defun hex-ex-goto (ed line)
  "In a hex view an ex line that is just a number is an offset to go to. Returns true if LINE was one."
  (let ((off (parse-offset line (cursor-offset ed))))
    (when off
      (set-jump-mark ed)
      (hex-goto ed off)
      t)))
