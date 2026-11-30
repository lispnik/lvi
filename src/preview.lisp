;;;; preview.lisp — seeing what a command line will do while it is typed
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; With 'inccommand', while :s, :g or :v is being typed the window shows the
;;;; matches of its pattern in the lines of its range, and once :s has a
;;;; replacement, those lines as they will be. With 'incsearch', / and ? show
;;;; their matches and the window goes to the one the search will find.
;;;; Nothing in the buffer changes, and the cursor is where it was once the
;;;; line is entered or abandoned.
;;;;
;;;; The preview is state of the editor that the display reads: for each line
;;;; it draws, PREVIEW-LINE gives the text to show and the stretches to mark.

(in-package #:lvi)

(defoption inccommand :default t :abbrev "icm"
  :doc "Show the effect of :s, :g and :v in the window while they are typed.")
(defoption incsearch :default t :abbrev "is"
  :doc "Show the matches of / and ? while the pattern is typed.")

(defstruct preview
  buffer
  scanner
  replacement          ; a string once :s has one, else NIL: matches are only marked
  global               ; :s with the g flag
  (line1 0) (line2 0)  ; the lines it applies to
  origin               ; (line col want-col top leftcol) of the window before it began
  (shown-line -1) shown-ranges)   ; what PREVIEW-LINE last worked out, for the display

(defparameter +preview-scan-lines+ 50000
  "How many lines are searched for the first match to show.")
(defparameter +preview-max-line+ 10000 "Longer lines are shown as they are.")

(defun window-origin (ed)
  (list (cursor-line ed) (cursor-col ed) (want-col ed) (window-top ed) (window-leftcol ed)))

(defun restore-preview-origin (ed origin)
  (destructuring-bind (line col want top left) origin
    (setf (cursor-line ed) line (cursor-col ed) col (want-col ed) want
          (window-top ed) top (window-leftcol ed) left)
    (clamp-cursor ed)))

(defun end-preview (ed)
  "Leave the window as it was before the command line was begun."
  (let ((p (editor-preview ed)))
    (when p
      (setf (editor-preview ed) nil)
      (when (eq (preview-buffer p) (editor-buffer ed))
        (restore-preview-origin ed (preview-origin p))))))

(defun ex-line-preview (ed text)
  "A PREVIEW for the ex command line TEXT, or NIL if it is not one that has any."
  (multiple-value-bind (line1 line2 naddr i) (parse-range ed text 0)
    (let ((i (skip-blanks text i)))
      (multiple-value-bind (name j) (parse-ex-name text i)
        (let* ((def (and name (alpha-char-p (char name 0)) (find-ex-command name)))
               (kind (and def (cdr (assoc (excmd-name def)
                                          '(("substitute" . :substitute) ("global" . :global)
                                            ("vglobal" . :global))
                                          :test #'string=))))
               (j (if (and kind (< j (length text)) (char= (char text j) #\!)) (1+ j) j))
               (args (and kind (string-left-trim '(#\Space #\Tab) (subseq text j))))
               (count (line-count (editor-buffer ed))))
          (when (and kind (plusp (length args))
                     (not (alphanumericp (char args 0))) (not (find (char args 0) "\\\"| &")))
            (multiple-value-bind (pattern replacement flags) (parse-delimited-args args)
              (unless (string= pattern "")
                (when (zerop naddr)
                  (if (eq kind :substitute)
                      (setf line1 (1+ (cursor-line ed)) line2 line1)
                      (setf line1 1 line2 count)))
                (make-preview
                 :buffer (editor-buffer ed)
                 :scanner (editor-scanner ed pattern)
                 :replacement (and (eq kind :substitute) replacement
                                   (if (string= replacement "%")
                                       (or (editor-last-replacement ed) "")
                                       (expand-tilde-replacement ed replacement)))
                 :global (and (eq kind :substitute) (find #\g (parse-sub-flags flags)) t)
                 :line1 (max 0 (1- (min line1 line2 count)))
                 :line2 (max 0 (1- (min (max line1 line2) count))))))))))))

(defun search-line-preview (ed text delim)
  (let ((pattern (unescape-delimiter (split-search-offset text delim) delim)))
    (unless (string= pattern "")
      (make-preview :buffer (editor-buffer ed)
                    :scanner (editor-scanner ed pattern)
                    :line1 0 :line2 (last-line (editor-buffer ed))))))

(defun preview-first-line (ed p from)
  "The first line at or after FROM that the preview changes, or else the first before it."
  (let ((b (editor-buffer ed))
        (scanner (preview-scanner p)))
    (flet ((look (l1 l2)
             (and (<= l1 l2)
                  (map-lines b (lambda (l text)
                                 (and (first-match-after scanner text -1) l))
                             l1 (min l2 (+ l1 +preview-scan-lines+))))))
      (or (look (max from (preview-line1 p)) (preview-line2 p))
          (look (preview-line1 p) (min (1- from) (preview-line2 p)))))))

(defun update-preview (ed prompt text)
  "The command line after PROMPT now reads TEXT: show what it would do."
  (let* ((kind (char prompt 0))
         (old (editor-preview ed))
         (origin (if old (preview-origin old) (window-origin ed)))
         (b (editor-buffer ed)))
    (when old (restore-preview-origin ed origin))
    (setf (editor-preview ed) nil)
    (when (and (not (buffer-hex b))
               (not (large-rope-p (buffer-text b)))
               (case kind
                 (#\: (option :inccommand))
                 ((#\/ #\?) (option :incsearch))))
      ;; A pattern half typed is often not one yet, and an address may name nothing.
      (let ((p (ignore-errors
                (prog1 (if (char= kind #\:)
                           (ex-line-preview ed text)
                           (search-line-preview ed text kind))
                  ;; An address with ; moves the cursor as it is read.
                  (restore-preview-origin ed origin)))))
        (restore-preview-origin ed origin)
        (when p
          (setf (preview-origin p) origin
                (editor-preview ed) p)
          (let ((target
                  (ignore-errors
                   (if (char= kind #\:)
                       (preview-first-line ed p (cursor-line ed))
                       ;; Where the search will go.
                       (multiple-value-bind (pat) (split-search-offset text kind)
                         (multiple-value-bind (l c)
                             (search-pattern ed (unescape-delimiter pat kind)
                                             (if (char= kind #\/) :forward :backward)
                                             (cursor-line ed) (cursor-col ed))
                           (setf (cursor-col ed) c)
                           l))))))
            (when (and target
                       (or (char/= kind #\:)
                           (not (<= (window-top ed) target
                                    (+ (window-top ed) (max 0 (- (editor-text-rows ed) 1)))))))
              (setf (cursor-line ed) target)
              (when (char= kind #\:) (setf (cursor-col ed) 0))
              (clamp-cursor ed))))))))

(defun preview-line (ed line string)
  "The text to draw for LINE, whose text is STRING, while a preview is shown.
The stretches to mark are left in the preview for HIGHLIGHT-RANGES."
  (let ((p (editor-preview ed)))
    (cond
      ((or (null p) (not (eq (preview-buffer p) (editor-buffer ed)))) string)
      ((or (< line (preview-line1 p)) (> line (preview-line2 p))
           (> (length string) +preview-max-line+))
       (setf (preview-shown-line p) line (preview-shown-ranges p) '())
       string)
      (t
       (let* ((replacement (preview-replacement p))
              (matches (line-matches (preview-scanner p) string
                                     :first-only (and replacement (not (preview-global p)))))
              (ranges '()))
         (setf (preview-shown-line p) line)
         (cond
           ((null replacement)
            (dolist (m matches)
              (push (list (first m) (max (1+ (first m)) (second m)) 2) ranges))
            (setf (preview-shown-ranges p) ranges)
            string)
           (t
            (let ((out (make-string-output-stream)) (pos 0) (at 0))
              (dolist (m matches)
                (destructuring-bind (ms me rs re) m
                  ;; A replacement that breaks the line is shown on one line.
                  (let ((rep (substitute #\Space #\Newline (expand-replacement replacement string ms me rs re))))
                    (write-string string out :start pos :end ms)
                    (incf at (- ms pos))
                    (write-string rep out)
                    (when (plusp (length rep))
                      (push (list at (+ at (length rep)) +attr-changed+) ranges))
                    (incf at (length rep))
                    (setf pos me))))
              (write-string string out :start pos)
              (setf (preview-shown-ranges p) ranges)
              (get-output-stream-string out)))))))))

(defun preview-ranges (ed line)
  "The stretches PREVIEW-LINE marked on LINE: a list, and true if there is a preview of this buffer."
  (let ((p (editor-preview ed)))
    (if (and p (eq (preview-buffer p) (editor-buffer ed)))
        (values (and (= line (preview-shown-line p)) (preview-shown-ranges p)) t)
        (values nil nil))))
