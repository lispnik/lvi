;;;; image.lisp — saving the running editor as a new program
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :saveimage FILE writes a copy of the editor as it is now: its own code and
;;;; everything init.lisp, :lisp and :source have defined or loaded since it
;;;; started (commands, motions, options and their values, hooks, mappings,
;;;; abbreviations, libraries). FILE is a program that starts as lvi does, with
;;;; all of that already in place, so a long init.lisp costs nothing at startup:
;;;; it is read again only if it has changed since the image was saved.
;;;;
;;;; Buffers, registers and the like are not part of it. The image is written by
;;;; a child process, a copy of this one made with fork, and the editor goes on
;;;; running. A process with other threads cannot be copied that way, so there
;;;; must be no connection to a Lisp and no Swank server.

(in-package #:lvi)

(defvar *saved-image* nil
  "In a program written by :saveimage, what it was saved with: a plist of
:init-path :init-stamp (of init.lisp when it was last read), :normal-maps
:insert-maps :abbrevs (hash tables of the editor that saved it) and :saved-at.")

(defvar *init-stamp* nil
  "(path mtime size) of the init.lisp this process read, or NIL if it read none.")

(defun lisp-init-path ()
  (namestring (merge-pathnames ".config/lvi/init.lisp" (user-homedir-pathname))))

(defun file-stamp (path)
  "(path mtime size) of the file at PATH, or NIL if there is none."
  (let ((mtime (file-mtime path)) (size (file-size path)))
    (and mtime size (list (namestring path) mtime size))))

(defun saved-init-current-p ()
  "True in a saved image whose init.lisp is as it was when the image was saved,
so that what it defines is already here."
  (and *saved-image*
       (equal (getf *saved-image* :init-stamp) (file-stamp (lisp-init-path)))))

(defun copy-table-into (from to)
  (maphash (lambda (k v) (setf (gethash k to) v)) from)
  to)

(defun restore-saved-editor-state (ed)
  "Give a new editor the mappings and abbreviations the image was saved with."
  (when *saved-image*
    (loop for (key table) in (list (list :normal-maps (editor-normal-maps ed))
                                   (list :insert-maps (editor-insert-maps ed))
                                   (list :abbrevs (editor-abbrevs ed)))
          for saved = (getf *saved-image* key)
          do (when saved (copy-table-into saved table)))))

(defun image-description (ed)
  "What a saved image is to remember of editor ED."
  (list :init-stamp *init-stamp*
        :normal-maps (copy-table-into (editor-normal-maps ed) (make-hash-table :test 'equal))
        :insert-maps (copy-table-into (editor-insert-maps ed) (make-hash-table :test 'equal))
        :abbrevs (copy-table-into (editor-abbrevs ed) (make-hash-table :test 'equal))
        :saved-at (get-universal-time)))

(defun forget-session ()
  "Drop what belongs to this session, so that none of it is in the image."
  (setf *editor* nil
        (symbol-value '*editor*) nil
        *terminal* nil
        *help-buffer* nil
        *editor-thread* nil
        *remote-queue* '()
        *swank-port* nil
        *undo-files-swept* nil
        *last-replacement* nil
        *init-stamp* nil)
  (clrhash *scanner-cache*))

(defun other-threads ()
  "The threads besides this one that fork would not carry over: not those the Lisp runs for itself."
  (remove-if (lambda (th)
               (or (eq th sb-thread:*current-thread*)
                   (ignore-errors (sb-thread::thread-ephemeral-p th))))
             (sb-thread:list-all-threads)))

(defun write-image-in-child (path description)
  "In the child process: write the image to PATH and exit. Never returns."
  ;; The child must not touch the terminal the editor is drawn on.
  (handler-case
      (let ((null (sb-posix:open "/dev/null" sb-posix:o-rdwr)))
        (dotimes (fd 3) (sb-posix:dup2 null fd))
        (forget-session)
        (setf *saved-image* description)
        (sb-ext:save-lisp-and-die path :executable t :toplevel #'toplevel :save-runtime-options t))
    (error () (sb-ext:exit :code 3 :abort t)))
  (sb-ext:exit :code 3 :abort t))

(defun wait-for-child (pid)
  "The exit code of process PID, or NIL if it was killed."
  (loop
    (multiple-value-bind (done status)
        (handler-case (sb-posix:waitpid pid 0)
          (sb-posix:syscall-error () (values nil nil)))
      (when (and done (= done pid))
        (return (and (sb-posix:wifexited status) (sb-posix:wexitstatus status)))))))

(defun same-file-as-program-p (path)
  (let ((program sb-ext:*runtime-pathname*))
    (and program (probe-file path) (ignore-errors (same-file-p path program)))))

(defex "saveimage" (:complete :file :abbrev "savei" :args "file" :range :none :bang t) (ed inv)
  "Write the editor as it is now as a new program.
The program starts as lvi does, with everything init.lisp, :lisp and :source
have defined already in place, and reads init.lisp again only if it has
changed. Buffers and registers are not part of it. The editor goes on
running. Not while connected to a Lisp or running a Swank server. ! writes
over a file that exists."
  (let* ((name (or (file-arg ed (exinv-args inv)) (ex-error "Usage: saveimage file")))
         (path (namestring (merge-pathnames name)))
         (tmp (format nil "~A.~D.tmp" path (sb-posix:getpid))))
    (when (same-file-as-program-p path)
      (ex-error "~A is the program that is running: give another name" name))
    (when (and (probe-file path) (not (exinv-bang inv)))
      (ex-error "~A exists (add ! to write over it)" name))
    (when (other-threads)
      (ex-error "Not while connected to a Lisp or running a Swank server: :disconnect, or save from a new lvi"))
    (set-message ed "Saving ~A..." name)
    (when (editor-before-block-fn ed) (funcall (editor-before-block-fn ed) ed))
    (let* ((description (image-description ed))
           (pid (handler-case (sb-posix:fork)
                  (error (e) (ex-error "Cannot copy the editor: ~A" e)))))
      (when (zerop pid) (write-image-in-child tmp description))
      (let ((code (without-interruption (wait-for-child pid))))
        (unless (and (eql code 0) (probe-file tmp))
          (ignore-errors (delete-file tmp))
          (ex-error "The image could not be written~@[ (exit code ~D)~]" code))
        (sb-posix:chmod tmp #o755)
        (sb-posix:rename tmp path)
        (set-message ed "Saved ~A (~A): it starts as this lvi is now, without reading init.lisp unless that changes"
                     name (megabytes (file-size path)))))))
