;;;; theme.lisp — faces, colour themes, :colorscheme and :highlight
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Every cell of the screen carries a number that says what kind of text it
;;;; is. A FACE gives such a number a name and says what it is for. A THEME
;;;; says how each face looks: a foreground and background colour and whether
;;;; it is bold, italic, underlined or reversed. The display knows none of
;;;; this: it writes the string *ATTR-SGR* holds for a cell's number, and
;;;; applying a theme fills that vector for the colours the terminal has.
;;;;
;;;; A colour is one of the sixteen ANSI names, a number from 0 to 255 of the
;;;; 256-colour palette, or "#rrggbb". On a terminal with fewer colours than a
;;;; theme asks for, the nearest one it has is used.
;;;;
;;;; The solarized themes use the Solarized palette, Copyright (c) 2011 Ethan
;;;; Schoonover, and the gruvbox themes the Gruvbox palette, Copyright (c) 2012
;;;; Pavel Pertsev; both are under the MIT licence.

(in-package #:lvi)

;;; Faces

(defstruct face name index doc)

(defvar *faces* '() "The faces, in the order of their numbers.")

(defvar *attr-sgr* (vector "0")
  "For each face's number, the SGR parameters that draw it with the current theme.")

(defun find-face (name)
  (find (string-downcase (string name)) *faces* :key #'face-name :test #'string=))

(defun register-face (name index doc)
  (require-doc (format nil "The face ~(~A~)" name) doc)
  (let ((name (string-downcase (string name))))
    (setf *faces* (sort (cons (make-face :name name :index index :doc doc)
                              (remove-if (lambda (f) (or (string= (face-name f) name) (= (face-index f) index)))
                                         *faces*))
                        #'< :key #'face-index))
    (when (>= index (length *attr-sgr*))
      (let ((new (make-array (1+ index) :initial-element "0")))
        (replace new *attr-sgr*)
        (setf *attr-sgr* new)))
    name))

(defmacro defface (name index doc)
  "Name the kind of text that screen cells numbered INDEX hold. DOC, which says
what the face is for, must be given."
  `(register-face ',name ,index ,(require-doc (format nil "The face ~(~A~)" name) doc)))

(defface normal 0
  "Text that is nothing else. Its colours are the window's: every other face
has them wherever it gives none of its own.")
(defface selection 1 "The text selected in visual mode, and a match :s asks about.")
(defface search 2 "The matches of the last search ('hlsearch'), and of a pattern as it is typed.")
(defface error 3 "An error on the message line.")
(defface filler 4 "The ~ on rows after the end of the buffer, and the @ and > of lines that do not fit.")
(defface line-number 5 "Line numbers ('number'), and the offsets of the hex view.")
(defface status 6 "The status line of the current window.")
(defface comment 7 "Comments in Lisp code.")
(defface string 8 "Strings and character literals in Lisp code.")
(defface keyword 9 "Keywords and lambda-list words in Lisp code: :key &optional.")
(defface special-form 10 "The operators that shape Lisp code: defun let when, and those in 'lispwords'.")
(defface definition 11 "The name a definition form defines.")
(defface match 12 "The bracket that matches the one at the cursor ('showmatch').")
(defface inactive-status 13 "The status line of a window that is not current, and the bar between windows.")
(defface changed 14 "Bytes changed since the buffer was written, in the hex view; the text :s will put in.")
(defface prompt 15 "A question the editor asks under its output: Press ENTER.")

;;; Colours

(defparameter *ansi-colours*
  '(("black" 0 0 0) ("red" 205 0 0) ("green" 0 205 0) ("yellow" 205 205 0)
    ("blue" 0 0 238) ("magenta" 205 0 205) ("cyan" 0 205 205) ("white" 229 229 229)
    ("bright-black" 127 127 127) ("bright-red" 255 0 0) ("bright-green" 0 255 0)
    ("bright-yellow" 255 255 0) ("bright-blue" 92 92 255) ("bright-magenta" 255 0 255)
    ("bright-cyan" 0 255 255) ("bright-white" 255 255 255))
  "The sixteen colours every terminal has, by number, with the red, green and blue they usually are.")

(defun parse-hex-colour (text)
  "(list r g b) for \"#rrggbb\", or NIL."
  (and (stringp text) (= (length text) 7) (char= (char text 0) #\#)
       (every (lambda (c) (digit-char-p c 16)) (subseq text 1))
       (list (parse-integer text :start 1 :end 3 :radix 16)
             (parse-integer text :start 3 :end 5 :radix 16)
             (parse-integer text :start 5 :end 7 :radix 16))))

(defun normalize-colour (colour)
  "COLOUR as a theme keeps it: an ANSI name, an integer from 0 to 255, or \"#rrggbb\".
Signals a VI-ERROR if it is none of these."
  (cond ((and (integerp colour) (<= 0 colour 255)) colour)
        ((and (stringp colour) (every #'digit-char-p colour) (plusp (length colour))
              (<= 0 (parse-integer colour) 255))
         (parse-integer colour))
        ((and (or (stringp colour) (symbolp colour))
              (assoc (string-downcase (string colour)) *ansi-colours* :test #'string=))
         (string-downcase (string colour)))
        ((parse-hex-colour colour) (string-downcase colour))
        (t (vi-error "Not a colour: ~A  (a name such as red or bright-blue, 0 to 255, or #rrggbb)" colour))))

(defparameter +cube-levels+ #(0 95 135 175 215 255) "The six levels of each channel in the 256-colour cube.")

(defun palette-rgb (n)
  "(list r g b) of colour N of the 256-colour palette."
  (cond ((< n 16) (rest (nth n *ansi-colours*)))
        ((< n 232)
         (let ((k (- n 16)))
           (list (aref +cube-levels+ (floor k 36))
                 (aref +cube-levels+ (mod (floor k 6) 6))
                 (aref +cube-levels+ (mod k 6)))))
        (t (let ((v (+ 8 (* 10 (- n 232))))) (list v v v)))))

(defun colour-distance (a b)
  (reduce #'+ (mapcar (lambda (x y) (* (- x y) (- x y))) a b)))

(defun nearest-256 (rgb)
  "The colour of the 256-colour palette, from 16 up, nearest to RGB."
  (flet ((level (v)
           (let ((best 0))
             (dotimes (i 6)
               (when (< (abs (- (aref +cube-levels+ i) v)) (abs (- (aref +cube-levels+ best) v)))
                 (setf best i)))
             best)))
    (let* ((cube (+ 16 (* 36 (level (first rgb))) (* 6 (level (second rgb))) (level (third rgb))))
           (grey (+ 232 (max 0 (min 23 (round (- (/ (reduce #'+ rgb) 3) 8) 10))))))
      (if (< (colour-distance rgb (palette-rgb grey)) (colour-distance rgb (palette-rgb cube)))
          grey
          cube))))

(defun nearest-ansi (rgb)
  "The number of the ANSI colour nearest to RGB."
  (let ((best 0))
    (dotimes (i 16)
      (when (< (colour-distance rgb (rest (nth i *ansi-colours*)))
               (colour-distance rgb (rest (nth best *ansi-colours*))))
        (setf best i)))
    best))

(defun colour-sgr (colour background depth)
  "The SGR parameters that set COLOUR as the foreground, or with BACKGROUND the
background, on a terminal of DEPTH colours."
  (flet ((ansi (i) (princ-to-string (+ i (if (< i 8) (if background 40 30) (if background 92 82)))))
         (indexed (n) (format nil "~D;5;~D" (if background 48 38) n)))
    (let ((name (and (stringp colour) (position colour *ansi-colours* :key #'first :test #'string=)))
          (rgb (parse-hex-colour colour)))
      (cond (name (ansi name))
            ((and (integerp colour) (< colour 16)) (ansi colour))
            ((integerp colour)
             (if (>= depth 256) (indexed colour) (ansi (nearest-ansi (palette-rgb colour)))))
            ((> depth 256) (format nil "~D;2;~{~D~^;~}" (if background 48 38) rgb))
            ((= depth 256) (indexed (nearest-256 rgb)))
            (t (ansi (nearest-ansi rgb)))))))

(defun face-sgr (spec normal depth)
  "The SGR parameters for a face that looks as plist SPEC says, on a terminal of
DEPTH colours. Where SPEC gives no colour, the one plist NORMAL gives is used."
  (let ((fg (or (getf spec :fg) (getf normal :fg)))
        (bg (or (getf spec :bg) (getf normal :bg))))
    (format nil "0~:[~;;1~]~:[~;;3~]~:[~;;4~]~:[~;;7~]~@[;~A~]~@[;~A~]"
            (getf spec :bold) (getf spec :italic) (getf spec :underline) (getf spec :reverse)
            (and fg (colour-sgr fg nil depth))
            (and bg (colour-sgr bg t depth)))))

(defun change-of-termcolors (value)
  (declare (ignore value))
  (apply-theme))

(defoption termcolors :type (member 0 16 256 16777216) :default 0 :abbrev "tco"
  :on-change 'change-of-termcolors
  :doc "How many colours the terminal has: 16, 256 or 16777216; 0 asks the terminal ($COLORTERM, $TERM).")

(defun colour-depth ()
  "How many colours themes are drawn with."
  (let ((set (option :termcolors))
        (colorterm (string-downcase (or (uiop:getenv "COLORTERM") "")))
        (term (string-downcase (or (uiop:getenv "TERM") ""))))
    (cond ((plusp set) set)
          ((or (search "truecolor" colorterm) (search "24bit" colorterm)) 16777216)
          ((search "256color" term) 256)
          (t 16))))

;;; Themes

(defstruct theme name doc inherit faces)

(defvar *themes* '() "The themes, in the order they were defined.")
(defvar *theme* "default" "The name of the theme in use.")
(defvar *face-overrides* '() "What :highlight has changed since the theme was chosen: (face-name . spec).")

(defun find-theme (name)
  (find (string-downcase (string name)) *themes* :key #'theme-name :test #'string=))

(defun normalize-spec (spec)
  "Face spec SPEC, a plist, with its colours checked and written one way."
  (loop for (key value) on spec by #'cddr
        append (ecase key
                 ((:fg :bg) (list key (normalize-colour value)))
                 ((:bold :italic :underline :reverse) (and value (list key t))))))

(defun register-theme (name inherit doc faces)
  (require-doc (format nil "The theme ~(~A~)" name) doc)
  (let ((name (string-downcase (string name))))
    (when inherit
      (unless (find-theme inherit) (error "The theme ~A inherits from ~A, which is not defined" name inherit)))
    (let ((theme (make-theme
                  :name name :doc doc :inherit (and inherit (string-downcase (string inherit)))
                  :faces (loop for (face . spec) in faces
                               collect (cons (face-name (or (find-face face)
                                                            (error "The theme ~A names ~(~A~), which is not a face"
                                                                   name face)))
                                             (normalize-spec spec))))))
      (setf *themes* (append (remove name *themes* :key #'theme-name :test #'string=) (list theme)))
      (when (string= name *theme*) (apply-theme))
      name)))

(defmacro deftheme (name (&key inherit) doc &rest faces)
  "Define the colour theme NAME. DOC says what it is for and must be given.
Each of FACES is (FACE . SPEC), SPEC a plist of :fg :bg (a colour: an ANSI name,
0 to 255, or \"#rrggbb\") and :bold :italic :underline :reverse. A face that is
not named looks as it does in the theme INHERIT names, or else as normal text."
  `(register-theme ',name ',inherit ,(require-doc (format nil "The theme ~(~A~)" name) doc) ',faces))

(defun theme-face-spec (theme face-name)
  "How THEME draws the face: its own word on it, or that of the theme it inherits from."
  (let ((own (assoc face-name (theme-faces theme) :test #'string=)))
    (cond (own (cdr own))
          ((theme-inherit theme) (theme-face-spec (find-theme (theme-inherit theme)) face-name)))))

(defun current-face-spec (face-name)
  "The spec the face is drawn with now: what :highlight said, or the theme."
  (let ((override (assoc face-name *face-overrides* :test #'string=)))
    (if override
        (cdr override)
        (theme-face-spec (or (find-theme *theme*) (find-theme "default")) face-name))))

(defun apply-theme ()
  "Fill *ATTR-SGR* for the theme in use and the colours the terminal has, and ask for the screen to be drawn again."
  (when (find-theme "default")
    (let ((depth (colour-depth))
          (normal (current-face-spec "normal")))
      (dolist (f *faces*)
        (setf (svref *attr-sgr* (face-index f))
              (face-sgr (current-face-spec (face-name f)) normal depth))))
    (when *editor* (setf (editor-redraw-full *editor*) t))))

(defun set-theme (name)
  "Draw the screen with the theme NAME from now on. What :highlight changed is forgotten."
  (let ((theme (or (find-theme name)
                   (vi-error "No theme ~A: there are ~{~A~^, ~}" name (mapcar #'theme-name *themes*)))))
    (setf *theme* (theme-name theme)
          *face-overrides* '())
    (apply-theme)
    (theme-name theme)))

(defun normal-sgr ()
  "The SGR parameters of text that is nothing else: what the screen is cleared to."
  (svref *attr-sgr* 0))

(defun themed-background-p ()
  "True if the theme colours the window, so that cells left blank must be painted too."
  (string/= (normal-sgr) "0"))

;;; The themes

(deftheme default ()
  "The terminal's own colours: lvi with no theme chosen.
The foreground and background are the terminal's, and the rest are from its
sixteen ANSI colours, so it follows whatever palette the terminal is set to."
  (selection :reverse t)
  (search :fg black :bg yellow)
  (error :fg bright-white :bg red)
  (filler :fg blue)
  (line-number :fg yellow)
  (status :bold t :reverse t)
  (comment :fg cyan)
  (string :fg green)
  (keyword :fg magenta)
  (special-form :bold t)
  (definition :bold t :fg blue)
  (match :fg black :bg cyan)
  (inactive-status :reverse t)
  (changed :bold t :fg red)
  (prompt :fg green))

(deftheme dark ()
  "Soft colours on a dark grey background."
  (normal :fg "#d4d7dd" :bg "#1b1e23")
  (selection :bg "#36414f")
  (search :fg "#1b1e23" :bg "#e2b84d")
  (error :fg "#ffffff" :bg "#b3353a")
  (filler :fg "#4d5869")
  (line-number :fg "#66707f")
  (status :bold t :fg "#1b1e23" :bg "#9fb4cc")
  (inactive-status :fg "#c3c9d2" :bg "#343a44")
  (comment :italic t :fg "#7d8796")
  (string :fg "#9bc27a")
  (keyword :fg "#c79be0")
  (special-form :bold t :fg "#6fb3e8")
  (definition :bold t :fg "#e9c46a")
  (match :fg "#1b1e23" :bg "#5fc7c0")
  (changed :bold t :fg "#f0717a")
  (prompt :fg "#9bc27a"))

(deftheme light ()
  "Dark text on an off-white background."
  (normal :fg "#24292f" :bg "#fbfaf7")
  (selection :bg "#cfe0f5")
  (search :fg "#24292f" :bg "#ffe08a")
  (error :fg "#ffffff" :bg "#c0392b")
  (filler :fg "#a9b1ba")
  (line-number :fg "#8b949e")
  (status :bold t :fg "#fbfaf7" :bg "#44546a")
  (inactive-status :fg "#24292f" :bg "#d8dde3")
  (comment :italic t :fg "#6e7781")
  (string :fg "#1a7f37")
  (keyword :fg "#8250df")
  (special-form :bold t :fg "#0a58ca")
  (definition :bold t :fg "#9a5b00")
  (match :fg "#24292f" :bg "#8fd6cf")
  (changed :bold t :fg "#c62828")
  (prompt :fg "#1a7f37"))

(deftheme mono ()
  "No colour: bold, italic, underline and reverse video only.
For a terminal with no colour, a screen that shows it badly, or a taste for none."
  (selection :reverse t)
  (search :bold t :reverse t)
  (error :bold t :reverse t)
  (status :bold t :reverse t)
  (inactive-status :reverse t)
  (comment :italic t)
  (keyword :underline t)
  (special-form :bold t)
  (definition :bold t :underline t)
  (match :reverse t)
  (changed :bold t :underline t)
  (prompt :bold t))

(deftheme high-contrast ()
  "Bright colours on black, each kind of text far from the others.
For low vision, a poor screen or a bright room."
  (normal :fg "#ffffff" :bg "#000000")
  (selection :fg "#000000" :bg "#ffffff")
  (search :fg "#000000" :bg "#ffff00")
  (error :bold t :fg "#ffffff" :bg "#ff0000")
  (filler :fg "#00aaff")
  (line-number :fg "#ffff00")
  (status :bold t :fg "#000000" :bg "#00ffff")
  (inactive-status :fg "#000000" :bg "#c0c0c0")
  (comment :fg "#00ff00")
  (string :fg "#ffff00")
  (keyword :bold t :fg "#ff80ff")
  (special-form :bold t :fg "#00ffff")
  (definition :bold t :underline t)
  (match :fg "#000000" :bg "#ff00ff")
  (changed :bold t :fg "#ff4040")
  (prompt :bold t :fg "#00ff00"))

(deftheme solarized-dark ()
  "The Solarized palette on its dark background."
  (normal :fg "#839496" :bg "#002b36")
  (selection :fg "#93a1a1" :bg "#073642")
  (search :fg "#002b36" :bg "#b58900")
  (error :fg "#fdf6e3" :bg "#dc322f")
  (filler :fg "#586e75")
  (line-number :fg "#586e75" :bg "#073642")
  (status :bold t :fg "#002b36" :bg "#93a1a1")
  (inactive-status :fg "#839496" :bg "#073642")
  (comment :italic t :fg "#586e75")
  (string :fg "#2aa198")
  (keyword :fg "#6c71c4")
  (special-form :fg "#859900")
  (definition :bold t :fg "#268bd2")
  (match :fg "#002b36" :bg "#2aa198")
  (changed :bold t :fg "#dc322f")
  (prompt :fg "#859900"))

(deftheme solarized-light (:inherit solarized-dark)
  "The Solarized palette on its light background."
  (normal :fg "#657b83" :bg "#fdf6e3")
  (selection :fg "#586e75" :bg "#eee8d5")
  (search :fg "#fdf6e3" :bg "#b58900")
  (filler :fg "#93a1a1")
  (line-number :fg "#93a1a1" :bg "#eee8d5")
  (status :bold t :fg "#fdf6e3" :bg "#586e75")
  (inactive-status :fg "#657b83" :bg "#eee8d5")
  (comment :italic t :fg "#93a1a1")
  (match :fg "#fdf6e3" :bg "#2aa198"))

(deftheme gruvbox-dark ()
  "The Gruvbox palette on its dark background: warm, low glare."
  (normal :fg "#ebdbb2" :bg "#282828")
  (selection :bg "#504945")
  (search :fg "#282828" :bg "#fabd2f")
  (error :bold t :fg "#282828" :bg "#fb4934")
  (filler :fg "#665c54")
  (line-number :fg "#7c6f64")
  (status :bold t :fg "#282828" :bg "#a89984")
  (inactive-status :fg "#a89984" :bg "#3c3836")
  (comment :italic t :fg "#928374")
  (string :fg "#b8bb26")
  (keyword :fg "#d3869b")
  (special-form :fg "#fb4934")
  (definition :bold t :fg "#fabd2f")
  (match :fg "#282828" :bg "#8ec07c")
  (changed :bold t :fg "#fe8019")
  (prompt :fg "#b8bb26"))

(deftheme gruvbox-light ()
  "The Gruvbox palette on its light background."
  (normal :fg "#3c3836" :bg "#fbf1c7")
  (selection :bg "#d5c4a1")
  (search :fg "#fbf1c7" :bg "#b57614")
  (error :bold t :fg "#fbf1c7" :bg "#9d0006")
  (filler :fg "#bdae93")
  (line-number :fg "#a89984")
  (status :bold t :fg "#fbf1c7" :bg "#7c6f64")
  (inactive-status :fg "#3c3836" :bg "#ebdbb2")
  (comment :italic t :fg "#928374")
  (string :fg "#79740e")
  (keyword :fg "#8f3f71")
  (special-form :fg "#9d0006")
  (definition :bold t :fg "#b57614")
  (match :fg "#fbf1c7" :bg "#427b58")
  (changed :bold t :fg "#af3a03")
  (prompt :fg "#79740e"))

(apply-theme)

;;; Commands

(defun spec-text (spec)
  "A face spec as :highlight takes and shows it."
  (if spec
      (format nil "~{~A~^ ~}"
              (loop for (key value) on spec by #'cddr
                    collect (ecase key
                              (:fg (format nil "fg=~A" value))
                              (:bg (format nil "bg=~A" value))
                              ((:bold :italic :underline :reverse) (string-downcase (string key))))))
      "none"))

(defun parse-highlight-words (words)
  "The face spec that the words after a face's name in :highlight spell."
  (normalize-spec
   (loop for word in words
         append (let ((w (string-downcase word)))
                  (cond ((string-prefix-p "fg=" w) (list :fg (subseq w 3)))
                        ((string-prefix-p "bg=" w) (list :bg (subseq w 3)))
                        ((member w '("bold" "italic" "underline" "reverse") :test #'string=)
                         (list (intern (string-upcase w) :keyword) t))
                        (t (ex-error "Not understood: ~A  (fg=COLOUR bg=COLOUR bold italic underline reverse, or NONE)"
                                     word)))))))

(defex "colorscheme" (:complete :theme :abbrev "colo" :args "[name]" :range :none) (ed inv)
  "Draw the screen with a colour theme; without a name, say which is in use and list them.
What :highlight changed is forgotten. A theme with colours the terminal lacks
is drawn with the nearest it has ('termcolors'). To start with a theme, put
colorscheme NAME in ~/.exrc. :help themes describes each one."
  (let ((name (trim-blanks (exinv-args inv))))
    (if (string= name "")
        (show-lines ed (cons (format nil "The theme is ~A, drawn with ~D colours. The themes:" *theme* (colour-depth))
                             (loop for theme in *themes*
                                   collect (format nil "~:[ ~;*~] ~A~20T~A" (string= (theme-name theme) *theme*)
                                                   (theme-name theme) (doc-summary (theme-doc theme))))))
        (progn (set-theme name)
               (setf (editor-redraw-full ed) t)
               (set-message ed "Theme ~A, drawn with ~D colours" *theme* (colour-depth))))))

(defex "highlight" (:complete 'complete-highlight :abbrev "hi" :args "[face [fg=COLOUR] [bg=COLOUR] [bold] [italic] [underline] [reverse] | face NONE]"
                    :range :none) (ed inv)
  "Show how each kind of text is drawn, or change one of them on top of the theme.
:highlight alone lists the faces; :highlight comment shows one. With more, the
face is drawn as they say until the next :colorscheme: :highlight comment
fg=#808080 italic. A colour is a name (red, bright-blue), a number from 0 to
255, or #rrggbb. NONE puts the face back as the theme has it."
  (let* ((words (split-sequence-blanks (exinv-args inv)))
         (face (and words (or (find-face (first words))
                              (ex-error "No face ~A: there are ~{~A~^ ~}" (first words)
                                        (mapcar #'face-name *faces*))))))
    (flet ((line (f)
             (format nil "~A~18T~A~:[~;  (changed by :highlight)~]" (face-name f)
                     (spec-text (current-face-spec (face-name f)))
                     (assoc (face-name f) *face-overrides* :test #'string=))))
      (cond ((null words)
             (show-lines ed (cons (format nil "Theme ~A. :help faces says what each face is for." *theme*)
                                  (mapcar #'line *faces*))))
            ((null (rest words)) (set-message ed "~A" (line face)))
            (t
             (let ((name (face-name face)))
               (setf *face-overrides* (remove name *face-overrides* :key #'car :test #'string=))
               (unless (and (null (cddr words)) (string-equal (second words) "none"))
                 (push (cons name (parse-highlight-words (rest words))) *face-overrides*))
               (apply-theme)
               (setf (editor-redraw-full ed) t)
               (set-message ed "~A" (line face))))))))
