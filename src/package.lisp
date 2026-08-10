;;;; src/package.lisp — the single LVI package.

(defpackage #:lvi
  (:use #:cl)
  (:export ;; conditions
           #:lvi-error
           #:lvi-error-message

           ;; buffer
           #:buffer
           #:make-empty-buffer
           #:buffer-lines
           #:buffer-filename
           #:buffer-modifiedp
           #:buffer-new-file-p
           #:buffer-line
           #:buffer-line-count
           #:buffer-line-length
           #:buffer-text
           #:buffer-from-text
           #:load-buffer
           #:save-buffer

           ;; editor state
           #:editor
           #:make-editor
           #:editor-buffer
           #:editor-line
           #:editor-col
           #:editor-goal-col
           #:editor-top-line
           #:editor-rows
           #:editor-cols
           #:editor-mode
           #:editor-pending
           #:editor-ex-line
           #:editor-message
           #:editor-quit
           #:editor-current-line
           #:editor-text-rows
           #:clamp-cursor
           #:ensure-visible
           #:editor-for-file

           ;; motions
           #:char-class
           #:motion-left
           #:motion-right
           #:motion-up
           #:motion-down
           #:motion-line-start
           #:motion-line-end
           #:motion-buffer-start
           #:motion-buffer-end
           #:motion-word-forward
           #:motion-word-back

           ;; editing and undo
           #:delete-char-at
           #:delete-line-at
           #:insert-char-at
           #:split-line-at
           #:open-line-below
           #:save-undo
           #:undo

           ;; ex commands
           #:execute-ex

           ;; key handling
           #:feed-key
           #:feed-keys

           ;; rendering
           #:render

           ;; terminal
           #:terminal-size
           #:with-raw-mode
           #:read-key
           #:make-fd-byte-source

           ;; entry point
           #:vi))
