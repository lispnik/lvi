;;;; keys.lisp — key representation and <...> notation
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; A key is a CHARACTER (control characters included) or a keyword for keys
;;;; with no character: :up :down :left :right :home :end :page-up :page-down
;;;; :insert :delete.

(in-package #:lvi)

(defparameter +esc+ (code-char 27))
(defparameter +cr+ (code-char 13))
(defparameter +nl+ (code-char 10))
(defparameter +bs+ (code-char 8))
(defparameter +del+ (code-char 127))
(defparameter +tab+ (code-char 9))

(defun ctrl (ch)
  (code-char (logand (char-code (char-upcase ch)) #x1f)))

(defun key-enter-p (k) (or (eql k +cr+) (eql k +nl+)))
(defun key-backspace-p (k) (or (eql k +bs+) (eql k +del+)))
(defun key-escape-p (k) (eql k +esc+))

(defparameter *named-keys*
  `(("esc" . ,+esc+) ("cr" . ,+cr+) ("enter" . ,+cr+) ("return" . ,+cr+)
    ("nl" . ,+nl+) ("tab" . ,+tab+) ("bs" . ,+bs+) ("space" . #\Space)
    ("lt" . #\<) ("bar" . #\|) ("bslash" . #\\) ("del" . :delete)
    ("up" . :up) ("down" . :down) ("left" . :left) ("right" . :right)
    ("home" . :home) ("end" . :end) ("pageup" . :page-up) ("pagedown" . :page-down)
    ("insert" . :insert) ("paste" . :paste) ("mouse" . :mouse)))

(defun parse-key-name (name)
  "Key for the text inside <...>, or NIL."
  (let ((lname (string-downcase name)))
    (cond ((and (= (length name) 3) (char-equal (char name 0) #\c) (char= (char name 1) #\-))
           (ctrl (char name 2)))
          (t (cdr (assoc lname *named-keys* :test #'string=))))))

(defun parse-key-notation (string)
  "Turn \"d<C-v>x<Esc>\" into a list of keys. Unrecognized <...> is literal."
  (let ((keys '()) (i 0) (n (length string)))
    (loop while (< i n) do
      (let ((ch (char string i)))
        (if (char= ch #\<)
            (let* ((close (position #\> string :start (1+ i)))
                   (key (and close (> close (1+ i))
                             (parse-key-name (subseq string (1+ i) close)))))
              (if key
                  (progn (push key keys) (setf i (1+ close)))
                  (progn (push ch keys) (incf i))))
            (progn (push ch keys) (incf i)))))
    (nreverse keys)))

(defun key-name (key)
  "Printable name for KEY: \"x\", \"^X\", \"<Up>\"."
  (cond ((keywordp key) (format nil "<~:(~A~)>" key))
        ((eql key +esc+) "<Esc>")
        ((eql key +cr+) "<CR>")
        ((eql key +tab+) "<Tab>")
        ((eql key #\Space) "<Space>")
        ((< (char-code key) 32) (format nil "^~C" (code-char (+ 64 (char-code key)))))
        ((= (char-code key) 127) "^?")
        (t (string key))))

(defparameter *special-keys*
  #(:up :down :left :right :home :end :page-up :page-down :insert :delete :paste :mouse))

(defun encode-key (key)
  "Character for KEY in a register: special keys map to private-use characters."
  (if (keywordp key)
      (code-char (+ #xF700 (or (position key *special-keys*) 0)))
      key))

(defun decode-key (ch)
  (let ((i (- (char-code ch) #xF700)))
    (if (< -1 i (length *special-keys*)) (aref *special-keys* i) ch)))

(defun keys-string (keys)
  (apply #'concatenate 'string (mapcar #'key-name keys)))
