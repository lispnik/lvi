;;;; hex/layout.lisp — the hex view: rows of bytes, the cursor, what changed
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :hex puts a file buffer in byte mode: its text becomes one character per
;;;; byte of the file (see data.lisp), so a character offset is a file
;;;; offset and the rope, undo, registers, swap files and lazy loading all work
;;;; as they do for text. The window then shows rows of bytes instead of lines:
;;;; an offset column, a hex pane, a text pane, and under them an inspector
;;;; that reads the bytes at the cursor as numbers.
;;;;
;;;; A hex buffer has its own commands (*HEX-MAP*). The cursor is still the
;;;; editor's line and column, converted to and from a byte offset; the
;;;; window's TOP is a row of bytes, not a line.
(in-package #:lvi)

(defun hex-buffer-p (b) (and (buffer-hex b) t))

(defun require-hex (ed)
  (let ((b (editor-buffer ed)))
    (unless (hex-buffer-p b) (vi-error "Not a hex view: use :hex first"))
    b))

;;; Geometry

(defstruct hexgeo
  cols            ; bytes per row
  group           ; bytes per group
  addr-width
  xh              ; screen column of each byte's first hex digit
  xt              ; screen column of each byte in the text pane
  shift           ; how far row 0 is indented so that the origin starts a row
  para)           ; a blank row before every PARA-th row, or 0

(defun hex-columns-x (cols group addr-width)
  "Screen columns of the hex digits and of the text cells for COLS bytes a row."
  (let ((xh (make-array cols)) (x (+ addr-width 2)))
    (dotimes (i cols)
      (when (plusp i)
        (when (zerop (mod i group)) (incf x))
        (when (and (zerop (mod i 8)) (< group 8)) (incf x)))
      (setf (aref xh i) x)
      (incf x 2))
    (let ((xt (make-array cols)))
      (dotimes (i cols) (setf (aref xt i) (+ x 2 i)))
      (values xh xt (+ x 2 cols)))))

(defun hex-geometry (ed)
  (let* ((b (editor-buffer ed))
         (size (buffer-length b))
         (group (let ((g (option :hexgroup))) (if (member g '(1 2 4 8)) g 1)))
         (addr-width (if (option :hexdecimal)
                         (max 8 (length (princ-to-string size)))
                         (max 8 (length (format nil "~X" size)))))
         (wanted (option :hexcols))
         (cols (if (plusp wanted)
                   wanted
                   ;; Auto: the widest row that fits the window.
                   (or (find-if (lambda (c)
                                  (<= (nth-value 2 (hex-columns-x c group addr-width)) (editor-cols ed)))
                                '(64 48 40 32 24 16 8 4 2))
                       1))))
    (multiple-value-bind (xh xt) (hex-columns-x cols group addr-width)
      (make-hexgeo :cols cols :group group :addr-width addr-width :xh xh :xt xt
                   :shift (mod (- cols (mod (buffer-hex-origin b) cols)) cols)
                   :para (option :hexpara)))))

(defun hex-row-of (geo offset) (floor (+ offset (hexgeo-shift geo)) (hexgeo-cols geo)))
(defun hex-column-of (geo offset) (mod (+ offset (hexgeo-shift geo)) (hexgeo-cols geo)))
(defun hex-row-start (geo row) (max 0 (- (* row (hexgeo-cols geo)) (hexgeo-shift geo))))
(defun hex-row-end (geo row size)
  "One past the last offset of ROW."
  (min size (- (* (1+ row) (hexgeo-cols geo)) (hexgeo-shift geo))))

(defun hex-inspector-rows (ed)
  (let ((rows (editor-text-rows ed)))
    (cond ((not (option :hexinspect)) 0)
          ((>= rows 28) 8)
          ((>= rows 14) 6)
          ((>= rows 8) 3)
          (t 0))))

(defun hex-data-rows (ed)
  "Screen rows that show bytes."
  (max 1 (- (editor-text-rows ed) (hex-inspector-rows ed))))

(defun hex-visible-rows (geo top screen-rows)
  "How many rows of bytes fit in SCREEN-ROWS starting at row TOP, given paragraph gaps."
  (let ((para (hexgeo-para geo)))
    (if (or (zerop para) (<= screen-rows 1))
        screen-rows
        (loop with used = 0
              for row from top
              for gap = (if (and (> row top) (zerop (mod row para))) 1 0)
              while (<= (+ used gap 1) screen-rows)
              do (incf used (1+ gap))
              count t))))

(defun hex-scroll-to-cursor (ed geo)
  (let* ((row (hex-row-of geo (cursor-offset ed)))
         (screen (hex-data-rows ed)))
    ;; After a jump far outside the window the cursor's row goes to the middle,
    ;; so that what is around it shows; otherwise the window moves just enough.
    (cond ((or (< row (- (window-top ed) screen)) (> row (+ (window-top ed) (* 2 screen))))
           (let ((last-row (hex-row-of geo (hex-last-offset (editor-buffer ed)))))
             ;; In the middle, but without scrolling past the end of the file.
             (setf (window-top ed)
                   (max 0 (min (- row (floor screen 2)) (- last-row screen -1))))))
          ((< row (window-top ed)) (setf (window-top ed) row)))
    (loop while (>= row (+ (window-top ed) (hex-visible-rows geo (window-top ed) screen)))
          do (incf (window-top ed)))
    (setf (window-top ed) (max 0 (window-top ed)))))

;;; The cursor

(defun hex-goto (ed offset)
  "Put the cursor on byte OFFSET, or just past the last byte."
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (l c) (offset-pos b (max 0 (min offset (buffer-length b))))
      (setf (cursor-line ed) l (cursor-col ed) c))
    (setf (buffer-hex-nibble b) 0)))

(defun hex-last-offset (b) (max 0 (1- (buffer-length b))))

(defun hex-selection-range (ed)
  "The selected bytes as (values start end), END exclusive, or NIL."
  (let* ((b (editor-buffer ed))
         (anchor (buffer-hex-anchor b)))
    (when anchor
      (let ((off (cursor-offset ed)) (anchor (min anchor (buffer-length b))))
        (values (min anchor off) (min (buffer-length b) (1+ (max anchor off))))))))

(defun hex-range (ed count)
  "The selection, or COUNT bytes from the cursor: (values start end)."
  (multiple-value-bind (s e) (hex-selection-range ed)
    (if s
        (values s e)
        (let ((off (cursor-offset ed)))
          (values off (min (buffer-length (editor-buffer ed)) (+ off (or count 1))))))))

;;; Which bytes changed since the buffer was saved

(defun rope-common-suffix (a b)
  "How many characters ropes A and B share at their ends. Shared leaves are not read."
  (let ((sa (list a)) (sb (list b)) (la nil) (lb nil) (ra 0) (rb 0) (n 0))
    (flet ((previous-leaf (stack)
             (loop
               (let ((x (pop stack)))
                 (cond ((null x) (return (values nil nil)))
                       ((leaf-p x) (unless (zerop (rope-chars x)) (return (values x stack))))
                       (t (push (branch-left x) stack)
                          (push (branch-right x) stack)))))))
      (loop
        (when (zerop ra)
          (multiple-value-setq (la sa) (previous-leaf sa))
          (setf ra (if la (rope-chars la) 0)))
        (when (zerop rb)
          (multiple-value-setq (lb sb) (previous-leaf sb))
          (setf rb (if lb (rope-chars lb) 0)))
        (cond ((or (null la) (null lb)) (return n))
              ((and (= ra rb) (= ra (rope-chars la)) (= rb (rope-chars lb))
                    (or (eq la lb) (same-file-range-p la lb)))
               (incf n ra)
               (setf ra 0 rb 0))
              (t
               (let* ((k (min ra rb))
                      (m (mismatch (leaf-text la) (leaf-text lb)
                                   :start1 (- ra k) :end1 ra :start2 (- rb k) :end2 rb
                                   :from-end t)))
                 (when m (return (+ n (- ra m))))
                 (incf n k)
                 (decf ra k)
                 (decf rb k))))))))

(defun hex-changed-bounds (b)
  "(values first-changed after-last-changed) in the current text, or NIL if it is as saved."
  (let ((text (buffer-text b)) (saved (buffer-saved-text b))
        (cache (buffer-hex-change-cache b)))
    (unless (and cache (eq (first cache) text) (eq (second cache) saved))
      (let* ((prefix (rope-mismatch saved text))
             (suffix (and prefix
                          (min (rope-common-suffix saved text)
                               (- (min (rope-chars text) (rope-chars saved)) prefix)))))
        (setf cache (list text saved prefix (and prefix (- (rope-chars text) suffix)))
              (buffer-hex-change-cache b) cache)))
    (values (third cache) (fourth cache))))
