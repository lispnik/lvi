;;;; options.lisp — :set options
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

(defstruct opt name abbrev type value default doc on-change)

(defvar *option-table* (make-hash-table :test 'equal)
  "Option name or abbreviation (lowercase string) -> OPT.")
(defvar *option-list* '())

(defun register-option (name type default abbrev doc &optional on-change)
  (require-doc (format nil "The option ~(~A~)" name) doc)
  (let* ((n (string-downcase (string name)))
         (o (make-opt :name n :abbrev abbrev :type type
                      :value default :default default :doc doc :on-change on-change)))
    (setf (gethash n *option-table*) o)
    (when abbrev (setf (gethash abbrev *option-table*) o))
    (setf *option-list*
          (sort (cons o (remove n *option-list* :key #'opt-name :test #'string=))
                #'string< :key #'opt-name))
    o))

(defmacro defoption (name &key (type 'boolean) default abbrev doc on-change)
  "Declare an option. TYPE is a type specifier the value is checked against.
DOC, which says what the option does, must be given. ON-CHANGE, if given, is a
function called with the new value whenever one is set."
  `(register-option ',name ',type ,default ,abbrev ,doc ,on-change))

(defun find-option (name)
  (gethash (string-downcase (string name)) *option-table*))

(defun option (name)
  (let ((o (find-option name)))
    (unless o (error "Unknown option ~A" name))
    (opt-value o)))

(defun (setf option) (value name)
  (let ((o (find-option name)))
    (unless o (vi-error "Unknown option: ~A" (string-downcase (string name))))
    (unless (typep value (opt-type o))
      (vi-error "Invalid argument: ~A=~A" (opt-name o) value))
    (setf (opt-value o) value)
    (when (opt-on-change o) (funcall (opt-on-change o) value))
    value))

(defun boolean-option-p (o) (eq (opt-type o) 'boolean))

(defoption tabstop :type (integer 1 64) :default 8 :abbrev "ts" :doc "Columns per tab stop.")
(defoption shiftwidth :type (integer 1 64) :default 8 :abbrev "sw" :doc "Columns per shift (<, >, ^T, ^D).")
(defoption autoindent :default nil :abbrev "ai" :doc "Copy indent from the current line on a new line.")
(defoption expandtab :default nil :abbrev "et" :doc "Insert spaces instead of tabs.")
(defoption ignorecase :default nil :abbrev "ic" :doc "Ignore case in searches.")
(defoption smartcase :default nil :abbrev "scs" :doc "With ignorecase, an uppercase letter makes a search case sensitive.")
(defoption wrapscan :default t :abbrev "ws" :doc "Searches wrap around the end of the buffer.")
(defoption magic :default t :doc "Special characters . * [ ~ in patterns.")
(defoption number :default nil :abbrev "nu" :doc "Show line numbers.")
(defoption list :default nil :doc "Show tabs as ^I and line ends as $.")
(defoption wrap :default t :doc "Wrap long lines on screen.")
(defoption showmode :default t :abbrev "smd" :doc "Show the current mode on the last line.")
(defoption ruler :default t :abbrev "ru" :doc "Show line and column on the last line.")
(defoption scrolloff :type (integer 0 999) :default 0 :abbrev "so" :doc "Lines kept visible above and below the cursor.")
(defoption hlsearch :default nil :abbrev "hls" :doc "Highlight matches of the last search.")
(defoption fixeol :default t :abbrev "fixendofline" :doc "Write a final newline even if the file had none.")
(defoption report :type (integer 0) :default 5 :doc "Report changes to more than this many lines.")
(defoption undolevels :type (integer 0) :default 1000 :abbrev "ul" :doc "Maximum number of undo steps kept.")
(defoption timeoutlen :type (integer 0) :default 1000 :abbrev "tm" :doc "Milliseconds to wait for an ambiguous mapping.")
(defoption shell :type string :default "/bin/sh" :abbrev "sh" :doc "Shell for ! commands.")
(defoption readonly :default nil :abbrev "ro" :doc "Refuse to write the buffer without !.")
(defoption showmatch :default t :abbrev "sm" :doc "Highlight the bracket matching the one at the cursor.")
(defoption syntax :default t :abbrev "syn" :doc "Highlight syntax when the file type has it (Lisp, with 'lisp' set).")
(defoption textwidth :type (integer 0) :default 0 :abbrev "tw" :doc "Line width for gq (0 means 79).")
(defoption lisp :default nil :doc "= indents as Lisp. Set automatically for Lisp file types.")
(defoption equalprg :type string :default "" :abbrev "ep" :doc "External program for = (empty: built-in).")
(defoption lispwords :type string :abbrev "lw"
  :default "defun,defmacro,defmethod,defgeneric,defvar,defparameter,defconstant,defstruct,defclass,deftype,define-condition,lambda,let,let*,flet,labels,macrolet,symbol-macrolet,when,unless,do,do*,dolist,dotimes,case,ecase,ccase,typecase,etypecase,ctypecase,handler-case,handler-bind,restart-case,unwind-protect,block,catch,progn,prog1,prog2,multiple-value-bind,destructuring-bind,eval-when,tagbody"
  :doc "Forms whose bodies = indents by 2 (plus any def* and with-* form).")
(defoption hexcols :type (integer 0 256) :default 16 :doc "Bytes per row in a hex view (0: as many as fit).")
(defoption hexgroup :type (integer 1 8) :default 1 :doc "Bytes per group in a hex view: 1, 2, 4 or 8.")
(defoption hexpara :type (integer 0) :default 0 :doc "A blank row after every N rows in a hex view (0: none).")
(defoption hexdecimal :default nil :doc "Show hex view offsets in decimal.")
(defoption hexinspect :default t :doc "Show the inspector under a hex view.")
(defoption bigendian :default nil :doc "Read and write multi-byte values big-endian in a hex view.")
(defoption cedit :type string :default "<C-f>"
  :doc "Key that opens the history window from the : / ? line (empty: none).")
(defoption hidden :default nil :abbrev "hid" :doc "Allow leaving a modified buffer without writing it.")
(defoption swapfile :default t :abbrev "swf" :doc "Keep a swap file for crash recovery.")
(defoption laststatus :type (integer 0 2) :default 1 :abbrev "ls"
  :doc "Status line: 0 never, 1 when a REPL buffer exists too, 2 always.")
(defoption statusline :type string :abbrev "stl"
  :default " %f %m%r%=%y %R  %l,%c%V  %P "
  :doc "Status line format: %f %F %t %m %r %y %l %L %c %v %V %p %P %S %R %= %% %{lisp}.")
