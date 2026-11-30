;;;; bindings.lisp — keymaps, definition macros, the normal-mode command parser
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Grammar:  ["x] [count] ( command | operator [count] (motion | text-object | operator) | motion )
;;;; A motion computes a position, a text object computes a region, an operator
;;;; acts on a region. MOTION->REGION holds vi's irregular rules in one place.

(in-package #:lvi)

;;; Keymaps

(defstruct keymap
  (table (make-hash-table :test 'equal))
  (prefixes (make-hash-table :test 'equal)))

(defun keymap-bind (map spec binding)
  (let ((keys (if (stringp spec) (parse-key-notation spec) spec)))
    (setf (gethash keys (keymap-table map)) binding)
    (loop for i from 1 below (length keys)
          do (setf (gethash (subseq keys 0 i) (keymap-prefixes map)) t))
    keys))

(defun keymap-lookup (map keys) (gethash keys (keymap-table map)))
(defun keymap-prefix-p (map keys) (gethash keys (keymap-prefixes map)))

(defvar *motion-map* (make-keymap))
(defvar *operator-map* (make-keymap))
(defvar *command-map* (make-keymap))
(defvar *textobj-map* (make-keymap))
(defvar *visual-map* (make-keymap))

;;; Binding objects

(defstruct motion name doc fn (kind :exclusive) jump char-arg keep-col eol)
(defstruct operator name doc fn keys)
(defstruct command name doc fn char-arg repeat (undo t))
(defstruct textobj name doc fn)
(defstruct visual-command name doc fn char-arg)

(defstruct region
  start end
  (kind :char)       ; :char :line :block
  start-line end-line
  vstart vend        ; block: screen columns [vstart, vend] inclusive
  eol)               ; block: extends to the end of every line ($)

(defstruct cmd
  register count operator binding motion-count char self insert-keys)

(defvar *operator-pending* nil
  "True while a motion is computing an operator's target (l may reach end of line).")
(defvar *current-cmd* nil)
(defvar *replay-insert-keys* nil)

(defmacro defmotion (name keys (&key (kind :exclusive) jump char-arg keep-col eol)
                     (ed line col count &optional (char (gensym "CHAR"))) &body body)
  "Define a motion bound to KEYS. BODY begins with a documentation string and
returns (values line col). KIND is :exclusive, :inclusive or :linewise."
  (multiple-value-bind (doc body) (take-docstring (format nil "The motion ~(~A~)" name) body)
    `(let ((m (make-motion :name ',name :doc ,doc :kind ,kind :jump ,jump :char-arg ,char-arg
                           :keep-col ,keep-col :eol ,eol
                           :fn (lambda (,ed ,line ,col ,count ,char)
                                 (declare (ignorable ,ed ,line ,col ,count ,char))
                                 (block ,name ,@body)))))
       (dolist (k ',keys) (keymap-bind *motion-map* k m))
       ',name)))

(defmacro defoperator (name keys (ed region register) &body body)
  "Define an operator. BODY begins with a documentation string and receives a
resolved REGION and the target register."
  (multiple-value-bind (doc body) (take-docstring (format nil "The operator ~(~A~)" name) body)
    `(let ((o (make-operator :name ',name :doc ,doc :keys (mapcar #'parse-key-notation ',keys)
                             :fn (lambda (,ed ,region ,register)
                                   (declare (ignorable ,ed ,region ,register))
                                   (block ,name ,@body)))))
       (dolist (k ',keys) (keymap-bind *operator-map* k o))
       ',name)))

(defmacro defcommand (name keys (&key char-arg repeat (undo t)) (ed cmd) &body body)
  "Define a normal-mode command. BODY begins with a documentation string.
REPEAT makes it dot-repeatable."
  (multiple-value-bind (doc body) (take-docstring (format nil "The command ~(~A~)" name) body)
    `(let ((c (make-command :name ',name :doc ,doc :char-arg ,char-arg :repeat ,repeat :undo ,undo
                            :fn (lambda (,ed ,cmd) (declare (ignorable ,ed ,cmd)) (block ,name ,@body)))))
       (dolist (k ',keys) (keymap-bind *command-map* k c))
       ',name)))

(defmacro deftextobject (name keys (ed line col count) &body body)
  "Define a text object. BODY begins with a documentation string and returns a REGION."
  (multiple-value-bind (doc body) (take-docstring (format nil "The text object ~(~A~)" name) body)
    `(let ((o (make-textobj :name ',name :doc ,doc
                            :fn (lambda (,ed ,line ,col ,count)
                                  (declare (ignorable ,ed ,line ,col ,count))
                                  (block ,name ,@body)))))
       (dolist (k ',keys) (keymap-bind *textobj-map* k o))
       ',name)))

(defmacro defvisual (name keys (&key char-arg) (ed region cmd) &body body)
  "Define a visual-mode command. BODY begins with a documentation string.
Return :stay to remain in visual mode."
  (multiple-value-bind (doc body) (take-docstring (format nil "The visual-mode command ~(~A~)" name) body)
    `(let ((v (make-visual-command :name ',name :doc ,doc :char-arg ,char-arg
                                   :fn (lambda (,ed ,region ,cmd)
                                         (declare (ignorable ,ed ,region ,cmd))
                                         (block ,name ,@body)))))
       (dolist (k ',keys) (keymap-bind *visual-map* k v))
       ',name)))

;;; Insert mode and the command line
;;;
;;; Their keys are single keys that act at once, so there is no parser: the
;;; loop that reads a key looks it up here, and a key that is not here is typed
;;; text. A command gets the editor and the state of the loop that called it.

(defvar *insert-map* (make-keymap))
(defvar *cmdline-map* (make-keymap))

(defstruct insert-command name doc fn)
(defstruct cmdline-command name doc fn)

(defstruct (insert-state (:conc-name ins-))
  replace          ; true in replace mode
  (replaced '())   ; what replace mode typed over, newest first, for backspace
  read-key)        ; a function that reads the next key and records it for . to repeat

(defstruct (cmdline-state (:conc-name cl-))
  text             ; the line: a string with a fill pointer
  prompt
  history          ; earlier lines of this kind, newest first
  (hpos -1)        ; which of them is shown, or -1
  completion)      ; the round of completions Tab is going through, if any

(defmacro definsert (name keys (ed state) &body body)
  "Define an insert-mode key. KEYS are key notations, or forms that make a list
of keys. BODY begins with a documentation string; STATE is an INSERT-STATE."
  (multiple-value-bind (doc body) (take-docstring (format nil "The insert-mode key ~(~A~)" name) body)
    `(let ((c (make-insert-command :name ',name :doc ,doc
                                   :fn (lambda (,ed ,state)
                                         (declare (ignorable ,ed ,state))
                                         (block ,name ,@body)))))
       (dolist (k (list ,@keys)) (keymap-bind *insert-map* k c))
       ',name)))

(defmacro defcmdline (name keys (ed state) &body body)
  "Define a key of the command line (: / ? !). KEYS are key notations, or forms
that make a list of keys. BODY begins with a documentation string; STATE is a
CMDLINE-STATE."
  (multiple-value-bind (doc body) (take-docstring (format nil "The command-line key ~(~A~)" name) body)
    `(let ((c (make-cmdline-command :name ',name :doc ,doc
                                    :fn (lambda (,ed ,state)
                                          (declare (ignorable ,ed ,state))
                                          (block ,name ,@body)))))
       (dolist (k (list ,@keys)) (keymap-bind *cmdline-map* k c))
       ',name)))

(defun find-motion (spec) (keymap-lookup *motion-map* (parse-key-notation spec)))
(defun find-operator (spec) (keymap-lookup *operator-map* (parse-key-notation spec)))

;;; Regions

(defun make-line-region (b l1 l2)
  (let ((l1 (min l1 l2)) (l2 (max l1 l2)))
    (make-region :start (line-start b l1) :end (line-end b l2) :kind :line
                 :start-line l1 :end-line l2)))

(defun make-char-region (b start end)
  (let ((start (min start end)) (end (max start end)))
    (make-region :start start :end end :kind :char
                 :start-line (offset-line b start) :end-line (offset-line b end))))

(defun region-linewise-p (r) (eq (region-kind r) :line))

(defun region-block-p (r) (eq (region-kind r) :block))

(defun region-text (b r)
  (if (region-block-p r)
      (join-lines (loop for (l sc ec) in (block-spans b r)
                        collect (subseq (line-text b l) sc ec)))
      (buffer-substring b (region-start r) (region-end r))))

;;; Reading a command

(defun read-count (ed first-key)
  "Read a count starting with FIRST-KEY. Returns (values count next-key)."
  (let ((count nil) (k first-key))
    (loop while (and (characterp k) (digit-char-p k)
                     (or count (char/= k #\0)))
          do (setf count (+ (* 10 (or count 0)) (digit-char-p k))
                   k (next-key ed)))
    (values count k)))

(defun lookup-binding (ed first-key maps &key self-keys)
  "Read keys until they name a binding in MAPS. Returns the binding, or :self
when the keys repeat SELF-KEYS (dd, cc, g~~). When the keys stop naming
anything, a binding that a shorter run of them named is returned and the keys
after it are read again: > is an operator although >) is a command."
  (let ((seq (list first-key)) (best nil) (best-length 0))
    (loop
      (when (and self-keys
                 (or (equal seq self-keys)
                     (equal seq (last self-keys))))
        (return :self))
      (let ((exact (some (lambda (m) (keymap-lookup m seq)) maps))
            (prefix (or (some (lambda (m) (keymap-prefix-p m seq)) maps)
                        (and self-keys (> (length self-keys) (length seq))
                             (equal seq (subseq self-keys 0 (length seq)))))))
        (when exact (setf best exact best-length (length seq)))
        (cond ((and exact (not prefix)) (return exact))
              (prefix
               (let ((k (next-key ed)))
                 (when (eql k +esc+) (cancel-silently))
                 (setf seq (append seq (list k)))))
              (best
               (push-keys ed (nthcdr best-length seq) :noremap t)
               (return best))
              (t (if (eql first-key +esc+) (cancel-silently) (vi-error))))))))

(defun read-prefix (ed cmd k)
  "Consume register and count prefixes. Returns the first key after them."
  (loop
    (cond ((and (eql k #\") (null (cmd-register cmd)))
           (setf (cmd-register cmd) (check-register (next-char ed))
                 k (next-key ed)))
          ((and (characterp k) (digit-char-p k) (char/= k #\0) (null (cmd-count cmd)))
           (multiple-value-bind (count next) (read-count ed k)
             (setf (cmd-count cmd) count k next)))
          (t (return k)))))

(defun read-normal-command (ed)
  (let* ((cmd (make-cmd))
         (k (read-prefix ed cmd (read-mapped-key ed (editor-normal-maps ed))))
         (b (lookup-binding ed k (list *command-map* *operator-map* *motion-map*))))
    (etypecase b
      (operator
       (setf (cmd-operator cmd) b)
       (multiple-value-bind (mcount k2) (read-count ed (next-key ed))
         (setf (cmd-motion-count cmd) mcount)
         (let ((target (lookup-binding ed k2 (list *textobj-map* *motion-map*)
                                       :self-keys (first (operator-keys b)))))
           (if (eq target :self)
               (setf (cmd-self cmd) t)
               (setf (cmd-binding cmd) target))
           (when (and (motion-p target) (motion-char-arg target))
             (setf (cmd-char cmd) (next-char ed))))))
      (motion
       (setf (cmd-binding cmd) b)
       (when (motion-char-arg b) (setf (cmd-char cmd) (next-char ed))))
      (command
       (setf (cmd-binding cmd) b)
       (when (command-char-arg b) (setf (cmd-char cmd) (next-char ed)))))
    cmd))

;;; Executing a command

(defun effective-count (cmd)
  (if (or (cmd-count cmd) (cmd-motion-count cmd))
      (* (or (cmd-count cmd) 1) (or (cmd-motion-count cmd) 1))
      nil))

(defun move-by-motion (ed motion count char)
  (multiple-value-bind (l c) (funcall (motion-fn motion) ed (cursor-line ed) (cursor-col ed) count char)
    (when (motion-jump motion) (set-jump-mark ed))
    (setf (cursor-line ed) l (cursor-col ed) c)
    (clamp-cursor ed)
    (cond ((motion-eol motion) (setf (want-col ed) most-positive-fixnum))
          ((motion-keep-col motion))
          (t (update-want-col ed)))))

(defun only-blanks-before-p (b line col)
  (let ((s (line-text b line)))
    (every #'blankp (subseq s 0 (min col (length s))))))

(defun motion->region (ed motion count char op)
  "Region from the cursor to MOTION's target, applying vi's special cases."
  (let* ((b (editor-buffer ed))
         (l1 (cursor-line ed)) (c1 (cursor-col ed))
         (kind (motion-kind motion))
         (name (motion-name motion)))
    ;; cw / cW on a non-blank acts like ce / cE.
    (when (and (eq (operator-name op) 'change)
               (member name '(forward-word forward-bigword))
               (not (blankp (char-at b l1 c1)))
               (char-at b l1 c1)
               (char/= (char-at b l1 c1) #\Newline))
      (setf motion (find-motion (if (eq name 'forward-word) "e" "E"))
            kind :inclusive name (motion-name motion))
      ;; cw on the last char of a word changes just that word.
      (let ((ch (char-at b l1 c1)) (next (char-at b l1 (1+ c1))))
        (when (or (null next) (/= (char-class next (eq name 'end-bigword))
                                  (char-class ch (eq name 'end-bigword))))
          (when (or (null count) (= count 1))
            (return-from motion->region
              (make-char-region b (pos-offset b l1 c1) (1+ (pos-offset b l1 c1)))))
          (setf count (1- count)))))
    (multiple-value-bind (l2 c2 kind-override)
        (let ((*operator-pending* t))
          (funcall (motion-fn motion) ed l1 c1 count char))
      (when kind-override (setf kind kind-override))
      ;; dw on the last word of a line stops at the end of that line.
      (when (and (member name '(forward-word forward-bigword))
                 (> l2 l1)
                 (only-blanks-before-p b l2 c2))
        (psetf l2 (1- l2) c2 (line-length b (1- l2))))
      (let ((o1 (pos-offset b l1 c1))
            (o2 (pos-offset b l2 (min c2 (line-length b l2)))))
        (ecase kind
          (:linewise (make-line-region b l1 l2))
          (:inclusive
           (let ((lo (min o1 o2)) (hi (max o1 o2)))
             (make-char-region b lo (min (1+ hi) (line-end b (offset-line b hi))))))
          (:exclusive
           (let ((lo (min o1 o2)) (hi (max o1 o2)))
             (multiple-value-bind (sl sc) (offset-pos b lo)
               (multiple-value-bind (el ec) (offset-pos b hi)
                 ;; Exclusive motion ending in column 0 of a later line.
                 (if (and (> el sl) (zerop ec))
                     (if (only-blanks-before-p b sl sc)
                         (make-line-region b sl (1- el))
                         (make-char-region b lo (line-end b (1- el))))
                     (make-char-region b lo hi)))))))))))

(defun cmd-region (ed cmd)
  (let* ((b (editor-buffer ed))
         (count (effective-count cmd))
         (target (cmd-binding cmd)))
    (cond ((cmd-self cmd)
           (let ((l2 (min (last-line b) (+ (cursor-line ed) (1- (or count 1))))))
             (make-line-region b (cursor-line ed) l2)))
          ((textobj-p target)
           (funcall (textobj-fn target) ed (cursor-line ed) (cursor-col ed) count))
          ((motion-p target)
           (motion->region ed target count (cmd-char cmd) (cmd-operator cmd)))
          (t (vi-error)))))

(defun execute-operator (ed cmd)
  (let ((op (cmd-operator cmd)))
    (funcall (operator-fn op) ed (cmd-region ed cmd) (cmd-register cmd))
    (unless (eq (operator-name op) 'yank)
      (setf (editor-last-command ed) cmd))))

(defun execute-cmd (ed cmd)
  (let ((*current-cmd* cmd)
        (b (cmd-binding cmd)))
    (cond ((cmd-operator cmd)
           (with-change-group (ed) (execute-operator ed cmd)))
          ((and (motion-p b) (eq (motion-name b) 'next-line-start) (repl-buffer-p ed)
                (current-repl ed) (>= (cursor-offset ed) (line-start (editor-buffer ed)
                                                                     (offset-line (editor-buffer ed)
                                                                                  (repl-input-start (current-repl ed))))))
           (repl-submit ed))
          ((and (motion-p b) (eq (motion-name b) 'next-line-start)
                (buffer-property (editor-buffer ed) :enter-fn))
           ;; A window whose lines Enter acts on (the inspector).
           (funcall (buffer-property (editor-buffer ed) :enter-fn) ed))
          ((and (motion-p b) (eq (motion-name b) 'next-line-start) (list-buffer-p ed))
           (select-list-entry ed))
          ((and (motion-p b) (eq (motion-name b) 'next-line-start)
                (history-buffer-p (editor-buffer ed)))
           (history-accept ed))
          ((and (motion-p b) (eq (motion-name b) 'next-line-start)
                (eq (buffer-kind (editor-buffer ed)) :hexlist))
           (hexlist-accept ed))
          ((motion-p b)
           (move-by-motion ed b (cmd-count cmd) (cmd-char cmd)))
          ((command-p b)
           (if (command-undo b)
               (with-change-group (ed) (funcall (command-fn b) ed cmd))
               (funcall (command-fn b) ed cmd))
           (when (command-repeat b)
             (setf (editor-last-command ed) cmd))))))

(defun execute-next-command (ed)
  (if (buffer-hex (editor-buffer ed))
      ;; A hex view has its own commands (hex/keys.lisp).
      (hex-execute-next ed)
      (let ((cmd (read-normal-command ed)))
        (when cmd (execute-cmd ed cmd))
        ;; The window under a list of offsets shows the one the cursor is on.
        (when (eq (buffer-kind (editor-buffer ed)) :hexlist) (hexlist-preview ed)))))

(defun run-shorthand (ed cmd op-spec motion-spec)
  "Execute CMD as OP-SPEC applied to MOTION-SPEC (x = dl, D = d$, S = cc ...)."
  (let ((c (copy-cmd cmd)))
    (setf (cmd-operator c) (find-operator op-spec)
          (cmd-binding c) (if (eq motion-spec :self) nil (find-motion motion-spec))
          (cmd-self c) (eq motion-spec :self)
          (cmd-motion-count c) nil)
    (let ((*current-cmd* c))
      (execute-operator ed c))))

(defvar *debug* nil
  "When true, internal errors propagate to the debugger instead of being reported.")

(defun recover-from-error (ed)
  (abort-key-sources ed)
  (setf (editor-mode ed) :normal
        (visual-mode ed) nil
        (visual-start ed) nil
        (editor-cmdline ed) nil)
  (clamp-cursor ed))

(defmacro with-interruption ((ed) &body body)
  "Run BODY as a command that ^C can stop (see interrupt.lisp)."
  `(let ((*interrupt-fn* (and (editor-interrupt-fn ,ed)
                              (lambda () (funcall (editor-interrupt-fn ,ed) ,ed))))
         (*busy-fn* (and (editor-busy-fn ,ed)
                         (lambda () (funcall (editor-busy-fn ,ed) ,ed)))))
     ,@body))

(defun editor-step (ed)
  "Read and execute one normal-mode command, reporting errors in the editor."
  (handler-case (with-interruption (ed)
                  (execute-next-command ed)
                  (without-interruption
                    (filter-sync ed)
                    (swap-after-command ed)))
    (vi-error (e)
      (recover-from-error ed)
      (when (vi-error-bell e) (ring-bell ed))
      (when (vi-error-message e) (set-error-message ed (vi-error-message e))))
    ((and error (not end-of-keys)) (e)
      (if *debug*
          (error e)
          (progn
            (recover-from-error ed)
            (ring-bell ed)
            (set-error-message ed (format nil "Internal error: ~A" e)))))))
