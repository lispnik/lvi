;;;; undotree.lisp — going to any text the buffer has held
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; u and ^R walk one path of changes. A change made after an undo leaves the
;;;; undone changes on another path, which u can never reach again. The buffer
;;;; keeps every text as a node of a tree (buffer.lisp), numbered in the order
;;;; they were made, so:
;;;;
;;;;   g-  g+           the text made just before, or just after, this one
;;;;   :earlier N       N texts back; Ns Nm Nh Nd go back in time, Nf by file writes
;;;;   :later N         the other way
;;;;   :undolist        the texts, with when each was made
;;;;   :undodiff [N..]  how the text of then differs from the text now
;;;;
;;;; Going to a node makes the undo and redo lists the path through it, so u
;;;; and ^R carry on from there.

(in-package #:lvi)

(defun undo-node-here (ed)
  "The node of the current buffer's text."
  (let ((b (editor-buffer ed)))
    (when (buffer-hex b) (vi-error "Not in the hex view: use u and ^R, or :nohex first"))
    (undo-node-for b (buffer-text b))))

(defun newest-child (b node)
  (find node (buffer-undo-nodes b) :key #'unode-parent :test #'eq))

(defun goto-unode (ed node)
  "Make NODE's text the buffer's."
  (let ((b (editor-buffer ed))
        (here (undo-node-here ed)))
    (when (tag-hex-p (unode-tag node))
      (vi-error "That text was made in the hex view: :hex, then undo"))
    (unless (eq node here)
      (setf (buffer-undo-list b)
            (loop for n = node then p
                  for p = (unode-parent n)
                  while p
                  collect (list (unode-text p) (unode-line n) (unode-col n) (unode-tag p)))
            (buffer-redo-list b)
            (loop for c = (newest-child b node) then (newest-child b c)
                  while c
                  collect (list (unode-text c) (unode-line c) (unode-col c) (unode-tag c)))
            (buffer-text b) (unode-text node)
            *undo-touched* t)
      (apply-view-tag b (unode-tag node))
      ;; Where the next change on from here was made, as u would leave the cursor.
      (let ((at (or (newest-child b node) node)))
        (set-cursor ed (unode-line at) (unode-col at))))
    node))

(defun unodes-by-seq (b)
  (sort (copy-list (buffer-undo-nodes b)) #'< :key #'unode-seq))

(defun step-undo-seq (ed delta)
  "Go DELTA texts on in the order they were made (back if negative)."
  (let* ((here (undo-node-here ed))
         (nodes (unodes-by-seq (editor-buffer ed)))
         (pos (position here nodes))
         (target (max 0 (min (1- (length nodes)) (+ pos delta)))))
    (when (= target pos)
      (vi-error (if (minusp delta) "Already at oldest change" "Already at newest change")))
    (goto-unode ed (nth target nodes))))

(defun undo-time-target (ed seconds)
  "The node that was the newest SECONDS before now (after this one, if negative)."
  (let* ((here (undo-node-here ed))
         (nodes (unodes-by-seq (editor-buffer ed)))
         (newest (eq here (car (last nodes))))
         (target (if (plusp seconds)
                     (- (if newest (get-universal-time) (unode-time here)) seconds)
                     (- (unode-time here) seconds))))
    (or (find-if (lambda (n) (<= (unode-time n) target)) nodes :from-end t)
        (first nodes))))

(defun undo-write-target (ed count)
  "The node the file held COUNT writes ago (COUNT writes on, if negative)."
  (let* ((here (undo-node-here ed))
         (nodes (unodes-by-seq (editor-buffer ed)))
         (written (remove-if-not #'unode-written nodes)))
    (if (plusp count)
        (let ((before (reverse (remove-if-not (lambda (n) (< (unode-seq n) (unode-seq here))) written))))
          (or (nth (1- count) before) (first nodes)))
        (let ((after (remove-if-not (lambda (n) (> (unode-seq n) (unode-seq here))) written)))
          (or (nth (1- (- count)) after) (car (last nodes)))))))

(defun parse-undo-distance (arg)
  "\"3\" \"10s\" \"5m\" \"2h\" \"1d\" \"2f\" -> (values number unit), UNIT one of NIL #\\s #\\f."
  (multiple-value-bind (match regs) (cl-ppcre:scan-to-strings "^(\\d+)\\s*([smhdf]?)$" (trim-blanks arg))
    (unless match (ex-error "Usage: N, or Ns Nm Nh Nd for a time, or Nf for file writes"))
    (let ((n (parse-integer (aref regs 0)))
          (unit (aref regs 1)))
      (cond ((string= unit "") (values n nil))
            ((string= unit "f") (values n #\f))
            (t (values (* n (ecase (char unit 0) (#\s 1) (#\m 60) (#\h 3600) (#\d 86400))) #\s))))))

(defun undo-distance-node (ed arg direction)
  "The node ARG names, going back (DIRECTION -1) or on (1) from the current one."
  (multiple-value-bind (n unit) (parse-undo-distance arg)
    (let* ((here (undo-node-here ed))
           (nodes (unodes-by-seq (editor-buffer ed))))
      (case unit
        (#\s (undo-time-target ed (* (- direction) n)))
        (#\f (undo-write-target ed (* (- direction) n)))
        (t (nth (max 0 (min (1- (length nodes)) (+ (position here nodes) (* direction n)))) nodes))))))

(defun undo-travel (ed arg direction)
  (let* ((here (undo-node-here ed))
         (node (undo-distance-node ed (if (string= (trim-blanks arg) "") "1" arg) direction)))
    (when (eq node here)
      (vi-error (if (minusp direction) "Already at oldest change" "Already at newest change")))
    (goto-unode ed node)
    (set-message ed "Text ~D of ~D, made ~A" (unode-seq node)
                 (unode-seq (first (buffer-undo-nodes (editor-buffer ed))))
                 (time-ago (unode-time node)))))

(defun time-ago (time)
  (let ((d (max 0 (- (get-universal-time) time))))
    (cond ((< d 60) (format nil "~D second~:P ago" d))
          ((< d 3600) (format nil "~D minute~:P ago" (floor d 60)))
          ((< d 86400) (format nil "~D hour~:P ago" (floor d 3600)))
          (t (format nil "~D day~:P ago" (floor d 86400))))))

(defcommand undo-earlier ("g-") (:undo nil) (ed cmd)
  "Go to the text made just before this one, on whatever branch of changes it is.
A count goes back that many. u and ^R then carry on from there. :undolist
shows every text there is to go to."
  (step-undo-seq ed (- (or (cmd-count cmd) 1))))

(defcommand undo-later ("g+") (:undo nil) (ed cmd)
  "Go to the text made just after this one, on whatever branch of changes it is."
  (step-undo-seq ed (or (cmd-count cmd) 1)))

(defex "earlier" (:abbrev "ea" :args "[N | Ns Nm Nh Nd | Nf]" :range :none) (ed inv)
  "Go back to a text the buffer held before: N texts (g-), a length of time, or file writes.
:earlier 3, :earlier 10m (s m h d), :earlier 1f for the text the file held one
write ago. Texts on every branch of changes count, not only those u reaches."
  (undo-travel ed (exinv-args inv) -1))

(defex "later" (:abbrev "lat" :args "[N | Ns Nm Nh Nd | Nf]" :range :none) (ed inv)
  "Go on to a text the buffer held after this one: N texts (g+), a length of time, or file writes."
  (undo-travel ed (exinv-args inv) 1))

(defex "undolist" (:abbrev "undol" :range :none) (ed inv)
  "List every text of the buffer that undo can reach.
For each: its number, the text it was made from, its lines, when it was made
and whether the file was written with it. > marks the current one."
  (let* ((here (undo-node-here ed))
         (nodes (unodes-by-seq (editor-buffer ed))))
    (when (null (rest nodes)) (vi-error "Nothing to undo"))
    (show-lines ed (cons "   text  from  lines  made"
                         (loop for n in nodes
                               collect (format nil "~:[ ~;>~] ~5D ~5@A ~6D  ~A~:[~;  written~]"
                                               (eq n here) (unode-seq n)
                                               (if (unode-parent n) (unode-seq (unode-parent n)) "-")
                                               (1+ (rope-lines (unode-text n)))
                                               (time-ago (unode-time n))
                                               (unode-written n)))))))

;;; Differences between two texts

(defparameter +diff-max-cells+ 4000000
  "Two stretches of lines are compared line by line only if their lengths multiply to less than this.")

(defun diff-lines (a b)
  "How the lines of vector A become those of vector B: a list of (kind . line),
KIND one of :same :delete :insert, in order."
  (let* ((na (length a)) (nb (length b))
         (pre (or (mismatch a b :test #'string=) na))
         (suf (let ((m (mismatch a b :test #'string= :from-end t)))
                (min (if m (- na m) na) (- (min na nb) pre))))
         (n (- na pre suf)) (m (- nb pre suf))
         (ops '()))
    (flet ((emit (kind line) (push (cons kind line) ops)))
      (dotimes (i pre) (emit :same (aref a i)))
      (if (> (* n m) +diff-max-cells+)
          (progn (dotimes (i n) (emit :delete (aref a (+ pre i))))
                 (dotimes (j m) (emit :insert (aref b (+ pre j)))))
          ;; Longest common subsequence: LCS[i][j] is that of the lines from I and J on.
          (let ((lcs (make-array (list (1+ n) (1+ m)) :element-type 'fixnum :initial-element 0)))
            (loop for i from (1- n) downto 0 do
              (check-interrupt)
              (loop for j from (1- m) downto 0 do
                (setf (aref lcs i j)
                      (if (string= (aref a (+ pre i)) (aref b (+ pre j)))
                          (1+ (aref lcs (1+ i) (1+ j)))
                          (max (aref lcs (1+ i) j) (aref lcs i (1+ j)))))))
            (let ((i 0) (j 0))
              (loop while (or (< i n) (< j m)) do
                (cond ((and (< i n) (< j m) (string= (aref a (+ pre i)) (aref b (+ pre j))))
                       (emit :same (aref a (+ pre i))) (incf i) (incf j))
                      ((and (< i n) (or (= j m) (>= (aref lcs (1+ i) j) (aref lcs i (1+ j)))))
                       (emit :delete (aref a (+ pre i))) (incf i))
                      (t (emit :insert (aref b (+ pre j))) (incf j)))))))
      (dotimes (i suf) (emit :same (aref a (+ pre n i)))))
    (nreverse ops)))

(defun unified-diff (old new &key (context 3))
  "Lines of a unified diff of strings OLD and NEW, or NIL if they are the same."
  (let* ((ops (coerce (diff-lines (coerce (split-lines old) 'vector) (coerce (split-lines new) 'vector))
                      'vector))
         (n (length ops))
         (out '())
         (i 0) (la 1) (lb 1))
    (flet ((changed-p (k) (not (eq (car (aref ops k)) :same))))
      (loop while (< i n) do
        (if (not (changed-p i))
            (progn (incf i) (incf la) (incf lb))
            ;; A hunk: from CONTEXT lines before this change to CONTEXT after the
            ;; last change that is within twice that of the one before it.
            (let* ((start (max 0 (- i context)))
                   (end i))
              (loop for k from i below n
                    do (cond ((changed-p k) (setf end (1+ k)))
                             ((>= (- k end) (* 2 context)) (return))))
              (let* ((stop (min n (+ end context)))
                     (back (- i start))
                     (a0 (- la back)) (b0 (- lb back))
                     (as (count-if (lambda (op) (not (eq (car op) :insert))) ops :start start :end stop))
                     (bs (count-if (lambda (op) (not (eq (car op) :delete))) ops :start start :end stop)))
                (push (format nil "@@ -~D,~D +~D,~D @@" a0 as b0 bs) out)
                (loop for k from start below stop
                      for (kind . line) = (aref ops k)
                      do (push (format nil "~A~A" (ecase kind (:same " ") (:delete "-") (:insert "+")) line)
                               out))
                (setf la (+ a0 as) lb (+ b0 bs) i stop))))))
    (nreverse out)))

(defex "undodiff" (:abbrev "undod" :args "[N | Ns Nm Nh Nd | Nf]" :range :none) (ed inv)
  "Show in a window how the text differs from the file as written, or from an earlier text.
The earlier text is named as for :earlier: :undodiff 10m, :undodiff 3,
:undodiff 1f. The window holds a unified diff; :q closes it."
  (let* ((b (editor-buffer ed))
         (arg (trim-blanks (exinv-args inv)))
         (now (buffer-text b))
         (then (if (string= arg "")
                   (buffer-saved-text b)
                   (unode-text (undo-distance-node ed arg -1))))
         (what (if (string= arg "") "the file as written" (format nil "~A earlier" arg))))
    (when (or (large-rope-p now) (large-rope-p then)) (ex-error "The file is too large to compare"))
    (when (eq now then) (ex-error "No changes since ~A" what))
    (let ((lines (or (unified-diff (rope-string then) (rope-string now))
                     (ex-error "No changes since ~A" what))))
      (show-view ed "Changes"
                 (join-lines (list* (format nil "--- ~A, ~A" (buffer-display-name b) what)
                                    (format nil "+++ ~A, now" (buffer-display-name b))
                                    lines))
                 :line 2
                 :message (format nil "~D line~:P differ: /^@@ finds the next change, :q closes"
                                  (count-if (lambda (l) (find (char l 0) "+-")) lines))))))
