;;;; package.lisp
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(defpackage #:lvi
  (:use #:cl)
  (:export
   ;; entry points
   #:main #:toplevel
   ;; editor state
   #:*editor* #:editor #:editor-buffer #:cursor-line #:cursor-col
   #:set-cursor #:set-message #:show-lines #:ring-bell
   ;; buffer
   #:buffer #:buffer-text #:buffer-pathname #:line-count #:line-text
   #:line-start #:line-end #:line-length #:buffer-replace #:buffer-string
   #:buffer-substring #:buffer-length
   ;; rope
   #:rope #:string-to-rope #:rope-string #:rope-substring #:rope-insert
   #:rope-delete #:rope-chars #:rope-lines #:rope-line-start #:rope-line-of
   ;; extension API
   #:defmotion #:defoperator #:defcommand #:deftextobject #:defvisual
   #:definsert #:defcmdline #:defhex
   #:defex #:defoption #:option
   #:region #:make-region #:region-start #:region-end #:region-kind
   #:region-start-line #:region-end-line
   #:vi-error #:motion-failed #:ex-error
   #:execute-ex-line #:run-insert #:register-get #:register-store
   #:*operator-pending*
   #:in-editor #:call-in-editor
   #:defhexstruct #:define-hexstruct #:read-hexstruct #:define-hexmagic
   #:defhook #:add-hook #:remove-hook #:run-hooks
   #:defface #:deftheme #:set-theme #:defarg
   #:*statusline-function*))

(defpackage #:lvi-user
  (:use #:cl #:lvi)
  (:documentation "Package in which ~/.config/lvi/init.lisp and :lisp forms are read."))
