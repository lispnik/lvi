;;;; t/theme-tests.lisp — faces, colours for the terminal's depth, themes, :colorscheme, :highlight
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi-tests)

(def-suite :theme :in :lvi)
(in-suite :theme)

(defun sgr (face) (svref lvi::*attr-sgr* (lvi::face-index (lvi::find-face face))))

(defmacro with-depth ((depth) &body body)
  "Run BODY with themes drawn for a terminal of DEPTH colours; the default theme is put back after."
  `(unwind-protect
        (progn (setf (lvi:option :termcolors) ,depth) ,@body)
     (setf (lvi:option :termcolors) 0)
     (lvi:set-theme "default")))

(test default-theme-is-what-lvi-always-looked-like
  (reset-options)
  (is (equalp #("0" "0;7" "0;30;43" "0;97;41" "0;34" "0;33" "0;1;7"
                "0;36" "0;32" "0;35" "0;1" "0;1;34" "0;30;46" "0;7" "0;1;31")
              (subseq lvi::*attr-sgr* 0 15)))
  (is (string= "0;32" (sgr "prompt")))
  (is (string= "default" lvi::*theme*)))

(test colours-for-each-depth
  (flet ((fg (colour depth) (lvi::colour-sgr colour nil depth))
         (bg (colour depth) (lvi::colour-sgr colour t depth)))
    ;; The sixteen names are the same everywhere.
    (is (string= "31" (fg "red" 16)))
    (is (string= "31" (fg "red" 16777216)))
    (is (string= "94" (fg "bright-blue" 256)))
    (is (string= "43" (bg "yellow" 16)))
    (is (string= "107" (bg "bright-white" 16)))
    ;; A palette number, where the terminal has the palette.
    (is (string= "38;5;208" (fg 208 256)))
    (is (string= "48;5;17" (bg 17 16777216)))
    (is (string= "32" (fg 2 256)))
    (is (string= "91" (fg 196 16)))                      ; pure red -> bright red
    ;; #rrggbb as it is, or the nearest there is.
    (is (string= "38;2;0;43;54" (fg "#002b36" 16777216)))
    (is (string= "48;2;253;246;227" (bg "#fdf6e3" 16777216)))
    (is (string= "38;5;196" (fg "#ff0000" 256)))
    (is (string= "38;5;244" (fg "#808080" 256)))         ; a grey from the grey ramp
    (is (string= "38;5;16" (fg "#000000" 256)))
    (is (string= "91" (fg "#ff0000" 16)))
    (is (string= "40" (bg "#050505" 16)))
    (is (string= "97" (fg "#fafafa" 16)))))

(test nearest-palette-entries
  (is (equal '(0 0 0) (lvi::palette-rgb 16)))
  (is (equal '(255 255 255) (lvi::palette-rgb 231)))
  (is (equal '(8 8 8) (lvi::palette-rgb 232)))
  (is (= 231 (lvi::nearest-256 '(255 255 255))))
  (is (= 21 (lvi::nearest-256 '(0 0 255))))
  (is (= 4 (lvi::nearest-ansi '(0 0 200))))
  (is (= 0 (lvi::nearest-ansi '(10 10 10)))))

(test face-sgr-order-and-inheritance
  (is (string= "0" (lvi::face-sgr nil nil 16)))
  (is (string= "0;1;3;4;7;31;44"
               (lvi::face-sgr '(:bg "blue" :fg "red" :reverse t :underline t :italic t :bold t) nil 16)))
  ;; A face with no colour of its own has the window's.
  (is (string= "0;37;40" (lvi::face-sgr nil '(:fg "white" :bg "black") 16)))
  (is (string= "0;1;31;40" (lvi::face-sgr '(:bold t :fg "red") '(:fg "white" :bg "black") 16)))
  (is (string= "0;37;44" (lvi::face-sgr '(:bg "blue") '(:fg "white" :bg "black") 16))))

(test colours-are-checked
  (is (string= "red" (lvi::normalize-colour 'red)))
  (is (string= "bright-blue" (lvi::normalize-colour "Bright-Blue")))
  (is (= 200 (lvi::normalize-colour "200")))
  (is (string= "#a0b0c0" (lvi::normalize-colour "#A0B0C0")))
  (signals lvi:vi-error (lvi::normalize-colour "reddish"))
  (signals lvi:vi-error (lvi::normalize-colour 256))
  (signals lvi:vi-error (lvi::normalize-colour "#12345")))

(test colorscheme-switches-theme
  (with-depth (16777216)
    (let ((ed (run-keys "|abc" ":colorscheme solarized-dark<CR>")))
      (is (string= "solarized-dark" lvi::*theme*))
      (is (search "Theme solarized-dark" (message ed)))
      (is (string= "0;38;2;131;148;150;48;2;0;43;54" (sgr "normal")))
      ;; The comment has its own foreground and the window's background.
      (is (string= "0;3;38;2;88;110;117;48;2;0;43;54" (sgr "comment")))
      (is-true (lvi::editor-redraw-full ed))
      (is-true (lvi::themed-background-p))
      ;; A theme that inherits takes what it does not say from the other.
      (run-keys nil ":colo solarized-light<CR>" :ed ed)
      (is (string= "0;38;2;42;161;152;48;2;253;246;227" (sgr "string")))
      (run-keys nil ":colorscheme nosuch<CR>" :ed ed)
      (is (search "No theme nosuch" (message ed)))
      (is (string= "solarized-light" lvi::*theme*))
      (run-keys nil ":colorscheme<CR>" :ed ed)
      (let ((lines (lvi::editor-long-message ed)))
        (is (search "The theme is solarized-light" (first lines)))
        (is (= (1+ (length lvi::*themes*)) (length lines)))
        (is (find-if (lambda (l) (lvi::string-prefix-p "* solarized-light" l)) lines)))
      (run-keys nil ":colorscheme default<CR>" :ed ed)
      (is (string= "0" (sgr "normal")))
      (is (not (lvi::themed-background-p))))))

(test themes-follow-the-colours-of-the-terminal
  (with-depth (16777216)
    (let ((ed (run-keys "|abc" ":colorscheme dark<CR>")))
      (is (search ";38;2;" (sgr "string")))
      (run-keys nil ":set termcolors=256<CR>" :ed ed)
      (is (search ";38;5;" (sgr "string")))
      (is (not (search ";2;" (sgr "string"))))
      (run-keys nil ":set termcolors=16<CR>" :ed ed)
      (is (not (search ";5;" (sgr "string"))))
      (is (cl-ppcre:scan "^0(;\\d{1,3})*$" (sgr "normal")))
      (run-keys nil ":set termcolors=7<CR>" :ed ed)
      (is (search "Invalid argument" (message ed))))))

(test every-theme-draws-every-face-at-every-depth
  (dolist (depth '(16 256 16777216))
    (with-depth (depth)
      (dolist (theme lvi::*themes*)
        (lvi:set-theme (lvi::theme-name theme))
        (dolist (f lvi::*faces*)
          (is (cl-ppcre:scan "^0(;\\d{1,3})*$" (svref lvi::*attr-sgr* (lvi::face-index f)))
              "~A draws ~A as ~S" (lvi::theme-name theme) (lvi::face-name f)
              (svref lvi::*attr-sgr* (lvi::face-index f))))))))

(test highlight-changes-one-face
  (with-depth (16777216)
    (let ((ed (run-keys "|abc" ":highlight comment fg=#808080 italic<CR>")))
      (is (string= "0;3;38;2;128;128;128" (sgr "comment")))
      (is (search "fg=#808080 italic" (message ed)))
      (is (search "changed by :highlight" (message ed)))
      (run-keys nil ":hi comment<CR>" :ed ed)
      (is (search "fg=#808080 italic" (message ed)))
      (run-keys nil ":highlight comment NONE<CR>" :ed ed)
      (is (string= "0;36" (sgr "comment")))
      (run-keys nil ":highlight search bg=bright-yellow fg=0 bold<CR>" :ed ed)
      (is (string= "0;1;30;103" (sgr "search")))
      ;; Choosing a theme forgets it.
      (run-keys nil ":colorscheme default<CR>" :ed ed)
      (is (string= "0;30;43" (sgr "search")))
      (run-keys nil ":highlight<CR>" :ed ed)
      (is (= (1+ (length lvi::*faces*)) (length (lvi::editor-long-message ed))))
      (is (find "comment           fg=cyan" (lvi::editor-long-message ed) :test #'string=))
      (run-keys nil "<CR>:highlight nosuch<CR>" :ed ed)
      (is (search "No face nosuch" (message ed)))
      (run-keys nil ":highlight comment fg=reddish<CR>" :ed ed)
      (is (search "Not a colour" (message ed)))
      (run-keys nil ":highlight comment sparkly<CR>" :ed ed)
      (is (search "Not understood" (message ed)))
      (is (string= "0;36" (sgr "comment"))))))

(test a-coloured-window-is-painted-whole
  (with-depth (16777216)
    (let* ((out (make-string-output-stream))
           (term (make-instance 'lvi::terminal :out out))
           (ed (make-test-editor "|abc" :rows 3 :cols 10))
           (esc (string #\Esc)))
      (lvi:set-theme "dark")
      (multiple-value-bind (g r c) (lvi::render ed)
        (lvi::emit-diff term nil g r c)
        (let ((s (get-output-stream-string out))
              (normal (sgr "normal")))
          ;; Cleared in the window's colours, and every row written to its end.
          (is (search (format nil "~A[~Am~A[H~A[2J" esc normal esc esc) s))
          (is (search (format nil "~A[3;1H" esc) s))
          (is (>= (count #\Space s) 20))
          (is (not (search (format nil "~A[0m" esc) s))))
        ;; After that, only what changes.
        (lvi:buffer-replace (lvi:editor-buffer ed) 1 2 "X")
        (multiple-value-bind (g2 r2 c2) (lvi::render ed)
          (lvi::emit-diff term g g2 r2 c2)
          (let ((s (get-output-stream-string out)))
            (is (not (search (format nil "~A[2J" esc) s)))
            (is (< (length s) 200))))))))

(test faces-and-themes-are-described
  (is (= 16 (length lvi::*faces*)))
  (dolist (f lvi::*faces*)
    (is (says-something-p (lvi::face-doc f)) "the face ~A has no documentation" (lvi::face-name f)))
  (dolist (theme lvi::*themes*)
    (is (says-something-p (lvi::theme-doc theme)) "the theme ~A has no documentation" (lvi::theme-name theme)))
  (is (equal '("default" "dark" "light" "mono" "high-contrast" "solarized-dark" "solarized-light"
               "gruvbox-dark" "gruvbox-light")
             (mapcar #'lvi::theme-name lvi::*themes*)))
  (is (search "THEMES" (help-line-for "themes")))
  (is (search "FACES" (help-line-for "faces")))
  (is (search "Comments in Lisp code" (help-line-for "face-comment")))
  (is (search "The Solarized palette on its dark background" (help-line-for "theme-solarized-dark")))
  (is (lvi::string-prefix-p "* default" (help-line-for "theme-default"))))

(test a-theme-defined-later
  (unwind-protect
       (progn
         (lvi:deftheme zzplain (:inherit mono)
           "A theme made by a test: mono, with red comments."
           (comment :fg red))
         (let ((ed (run-keys "|abc" ":colorscheme zzplain<CR>")))
           (declare (ignorable ed))
           (is (string= "0;31" (sgr "comment")))
           (is (string= "0;1" (sgr "special-form")))
           (is (search "mono, with red comments" (help-line-for "theme-zzplain")))))
    (lvi:set-theme "default")
    (setf lvi::*themes* (remove "zzplain" lvi::*themes* :key #'lvi::theme-name :test #'string=)))
  (signals error (lvi::register-theme "zzbad" nil "A theme that names no real face." '((sparkle :fg red))))
  (signals error (lvi::register-theme "zzbad" "nosuch" "A theme that inherits from nothing." '())))
