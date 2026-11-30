;;;; hex.lisp — the hex view: display, movement and editing
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; :hex puts a file buffer in byte mode: its text becomes one character per
;;;; byte of the file (see hexdata.lisp), so a character offset is a file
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

;;; Switching a buffer between text and bytes
;;;
;;; The same file is two different ropes: characters for the text view, bytes
;;; for the hex view. Changing view turns the buffer's rope into the other
;;; kind. Undo steps are ropes too, and each says which view it was made in
;;; (BUFFER-VIEW-TAG); a step from the other view is turned into this one when
;;; it is undone to, so undo history survives the change. Each buffer remembers
;;; the ropes it has turned, both ways, so going to the hex view and straight
;;; back gives the very same text and nothing is converted twice.
;;;
;;; A rope held in memory is converted through its bytes. A rope over file
;;; leaves is too big for that. To bytes it goes leaf by leaf: a file leaf names
;;; the same bytes of the same private copy, read as bytes. To text it is
;;; written out as a new private copy, which is read as any large file is.

(defun set-byte-mode-flags (b)
  (setf (buffer-hex b) t
        (buffer-binary b) t
        (buffer-line-ending b) :lf
        ;; The text is every byte of the file, final newline included.
        (buffer-missing-eol b) t
        (buffer-hex-pane b) :hex
        (buffer-hex-nibble b) 0
        (buffer-hex-state b) nil
        (buffer-hex-anchor b) nil
        (buffer-hex-origin b) 0
        (buffer-hex-peer b) nil
        (buffer-hex-diff b) nil
        (buffer-hex-bookmarks b) '()
        (buffer-hex-change-cache b) nil))

(defun tag-hex-p (tag) (eq (first tag) :hex))

(defun apply-view-tag (b tag)
  "Give text buffer B the line ending and final newline that TAG's rope was read with."
  (when (and tag (not (tag-hex-p tag)) (not (buffer-hex b)))
    (destructuring-bind (ending missing binary) (rest tag)
      (setf (buffer-line-ending b) ending
            (buffer-missing-eol b) missing
            (buffer-binary b) binary))))

(defun large-rope-p (r)
  "True if some of R is in a file, not in memory."
  (< (rope-mem r) (rope-chars r)))

(defun small-text-to-bytes (rope tag)
  (destructuring-bind (ending missing binary) (rest tag)
    (declare (ignore binary))
    (let* ((crlf (eq ending :crlf))
           (text (rope-string rope))
           (octets (encode-text-for-file
                    ;; The final newline is not in the text; an empty buffer is an empty file.
                    (if (or missing (zerop (length text)))
                        text
                        (concatenate 'string text (string #\Newline)))
                    crlf)))
      (values (string-to-rope (bytes-to-chars octets)) '(:hex)))))

(defun small-bytes-to-text (rope)
  (multiple-value-bind (raw converted) (decode-octets (chars-to-bytes (rope-string rope)))
    (let ((binary (binary-text-p raw converted)))
      (multiple-value-bind (text ending missing) (file-text-to-buffer-text raw binary)
        (values (string-to-rope text) (list :text ending missing binary))))))

(defun source-bytes-twin (b source)
  "A source that reads the file of SOURCE as bytes."
  (or (find source (buffer-sources b) :key #'file-source-twin-of)
      (let ((twin (open-file-source (file-source-path source) :bytes t)))
        (setf (file-source-twin-of twin) source
              (buffer-sources b) (append (buffer-sources b) (list twin)))
        twin)))

(defun large-text-to-bytes (b rope tag)
  (destructuring-bind (ending missing binary) (rest tag)
    (declare (ignore binary))
    (let ((crlf (eq ending :crlf))
          (parts (make-array 64 :adjustable t :fill-pointer 0)))
      (map-rope-leaves
       (lambda (leaf)
         (let ((source (and (file-leaf-p leaf) (%leaf-source leaf))))
           (if (and source (not (file-source-bytes source))
                    (eq (and (file-source-crlf source) t) crlf))
                ;; The leaf's bytes in the file are its bytes in the hex view, and
                ;; every newline of the text is one LF byte.
                (vector-push-extend
                 (%make-file-leaf (source-bytes-twin b source) (%leaf-start leaf) (%leaf-bytes leaf)
                                  (%leaf-bytes leaf) (rope-lines leaf))
                 parts)
                (let ((chars (bytes-to-chars (encode-text-for-file (leaf-text leaf) crlf))))
                  (loop for start from 0 below (length chars) by +leaf-max+
                        do (vector-push-extend
                            (make-leaf (subseq chars start (min (length chars) (+ start +leaf-max+))))
                            parts))))))
       rope)
      (unless (or missing (zerop (rope-chars rope)))
        (vector-push-extend (make-leaf (if crlf (coerce '(#\Return #\Newline) 'string) (string #\Newline)))
                            parts))
      ;; Not joined with ROPE-CONCAT, which would read small file leaves to merge them.
      (values (leaves-to-rope parts) '(:hex)))))

(defun large-bytes-to-text (b rope)
  (let ((copy (private-copy-path b)))
    (handler-bind ((error (lambda (e) (declare (ignore e))
                            (ignore-errors (delete-file (uiop:parse-native-namestring copy))))))
      (with-private-output (out copy)
        (write-rope-octets rope out nil))
      (multiple-value-bind (chunks raw nul last-byte) (scan-and-copy-file copy nil)
        (multiple-value-bind (text source binary crlf final-newline)
            (text-rope-over-copy copy chunks raw nul last-byte)
          (setf (buffer-sources b) (append (buffer-sources b) (list source)))
          (values text (list :text (if crlf :crlf :lf) (not final-newline) binary)))))))

(defun rope-in-view (b rope tag to-hex &key (slow t))
  "ROPE, which is the kind of text TAG says, as bytes (TO-HEX) or as text:
(values rope tag). Without SLOW, NIL if that would mean copying a large file."
  (if (eq (tag-hex-p tag) (and to-hex t))
      (values rope tag)
      (let* ((memo (buffer-view-memo b))
             (known (gethash rope memo)))
        (if (and known (equal (first known) tag))
            (values (second known) (third known))
            (multiple-value-bind (new new-tag)
                (cond ((not (large-rope-p rope))
                       (if to-hex (small-text-to-bytes rope tag) (small-bytes-to-text rope)))
                      (to-hex (large-text-to-bytes b rope tag))
                      (slow (large-bytes-to-text b rope))
                      (t (return-from rope-in-view nil)))
              (setf (gethash rope memo) (list tag new new-tag)
                    (gethash new memo) (list new-tag rope tag))
              (values new new-tag))))))

(defun view-cursor (from line col to to-hex)
  "Where the place LINE COL of rope FROM is in TO, the same file in the other
view: (values line col). Both have the same newlines, so the line is the same."
  (let* ((line (min line (rope-lines from)))
         (start (rope-line-start from line))
         (prefix (rope-substring from start (+ start col))))
    (values (min line (rope-lines to))
            (if to-hex
                (length (encode-string prefix))
                (length (decode-octets (chars-to-bytes prefix)))))))

(defun undo-entry-in-view (ed entry)
  "The undo step ENTRY as (values rope line col tag) for the view the buffer is in now."
  (destructuring-bind (rope line col &optional tag) entry
    (let* ((b (editor-buffer ed))
           (to-hex (hex-buffer-p b)))
      (if (or (null tag) (eq (tag-hex-p tag) to-hex))
          (values rope line col tag)
          (multiple-value-bind (new new-tag) (rope-in-view b rope tag to-hex :slow nil)
            (unless new
              (vi-error "That change to a large file was made in the hex view: :hex, then undo"))
            (multiple-value-bind (l c) (view-cursor rope line col new to-hex)
              (values new l c new-tag)))))))

(defun buffer-file-octets (b)
  "The bytes a text buffer stands for: what its file holds, or would once written."
  (chars-to-bytes (rope-string (rope-in-view b (buffer-text b) (buffer-view-tag b) t))))

(defun reset-windows-on (ed b)
  "The other windows showing B start again at its top: their positions were in other units."
  (dolist (w (other-windows ed))
    (when (eq (win-buffer w) b)
      (setf (win-line w) 0 (win-col w) 0 (win-top w) 0 (win-leftcol w) 0))))

(defun switch-buffer-mode (ed to-hex)
  "Turn the current buffer into a hex view or back into text."
  (let ((b (editor-buffer ed)))
    (unless (eq (buffer-kind b) :file) (vi-error "Only a file buffer has a hex view"))
    (unless (eq (and to-hex t) (hex-buffer-p b))
      (let ((old (buffer-text b))
            (old-saved (buffer-saved-text b))
            (tag (buffer-view-tag b)))
        (multiple-value-bind (text new-tag) (rope-in-view b old tag to-hex)
          (multiple-value-bind (line col) (view-cursor old (cursor-line ed) (cursor-col ed) text to-hex)
            (let ((saved (if (eq old-saved old)
                             text
                             ;; Unsaved changes are still unsaved. What was saved is kept
                             ;; too, to show what changed, unless that takes a copy of a large file.
                             (or (rope-in-view b old-saved tag to-hex :slow nil) (make-leaf ""))))
                  (peer (buffer-hex-peer b)))
              (when peer (end-hex-diff b))
              (setf (buffer-text b) text
                    (buffer-saved-text b) saved
                    ;; Marks were offsets into the other rope.
                    (buffer-trackers b) '()
                    (buffer-tracker-sets b) '())
              (clrhash (buffer-marks b))
              (cond (to-hex (set-byte-mode-flags b))
                    (t (setf (buffer-hex b) nil)
                       (apply-view-tag b new-tag)))
              (setf (buffer-swap-root b) nil
                    (buffer-seen-root b) nil
                    (buffer-syntax-cache b) nil
                    (buffer-hex-change-cache b) nil
                    (slot-value b 'cache-root) nil
                    (window-top ed) 0
                    (window-leftcol ed) 0
                    (editor-redraw-full ed) t)
              (reset-windows-on ed b)
              ;; Changing view is not a change to undo.
              (setf *undo-touched* t)
              (maybe-spill-buffer b)
              (setf (cursor-line ed) line (cursor-col ed) col)
              (clamp-cursor ed)
              (if (hex-buffer-p b)
                  (setf (buffer-hex-nibble b) 0)
                  (update-want-col ed)))))))))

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

;;; Display

(defconstant +attr-changed+ 14)

(defun hex-text-cell (ch)
  (let ((code (char-code ch)))
    (if (<= 32 code 126) ch #\.)))

(defun put-string (g row col string attr)
  (loop for ch across string
        for c from col
        do (grid-put g row c ch attr)))

(defun hex-address-text (geo offset)
  (if (option :hexdecimal)
      (format nil "~v,'0D" (hexgeo-addr-width geo) offset)
      (format nil "~(~v,'0X~)" (hexgeo-addr-width geo) offset)))

(defun hex-bookmark-at (b start end)
  "The name of a bookmark on an offset in [START,END), or NIL."
  (loop for (name . tr) in (buffer-hex-bookmarks b)
        when (and (tracker-valid tr) (<= start (tracker-offset tr)) (< (tracker-offset tr) end))
          return name))

(defun hex-status-text (ed width)
  (let* ((b (editor-buffer ed))
         (size (buffer-length b))
         (saved (rope-chars (buffer-saved-text b)))
         (off (cursor-offset ed))
         (left (format nil " ~A ~:[~;[+] ~][hex]~:[~; ~:*[~@D byte~:P]~]"
                       (buffer-display-name b) (buffer-modified-p b)
                       (and (buffer-modified-p b) (plusp saved) (/= size saved) (- size saved))))
         (right (format nil "0x~(~X~)/0x~(~X~)  ~D% " off size
                        (if (zerop size) 100 (floor (* 100 (min off size)) size))))
         (room (- width (length right))))
    (let ((text (if (>= room (length left))
                    (concatenate 'string left
                                 (make-string (- room (length left)) :initial-element #\Space) right)
                    (concatenate 'string left " " right))))
      (subseq (concatenate 'string text (make-string width :initial-element #\Space)) 0 width))))

(defun hex-mode-text (ed)
  "What the message line shows for the state of a hex view, or NIL."
  (let ((b (editor-buffer ed)))
    (when (hex-buffer-p b)
      (case (buffer-hex-state b)
        (:insert "-- HEX INSERT --")
        (:replace "-- HEX REPLACE --")
        (t (and (buffer-hex-anchor b) "-- HEX VISUAL --"))))))

(defun hex-ruler-text (ed)
  (format nil "0x~(~X~)" (cursor-offset ed)))

(defun hex-inspector-lines (ed)
  "Eight lines reading the bytes at the cursor; a small window shows the first of them."
  (let* ((b (editor-buffer ed))
         (size (buffer-length b))
         (off (cursor-offset ed))
         (big (option :bigendian))
         (octets (chars-to-bytes (buffer-substring b off (min size (+ off 16)))))
         (n (length octets)))
    (flet ((value (name)
             (multiple-value-bind (type) (parse-value-type name big)
               (or (decode-value type octets 0 big) "-")))
           (uint (bytes) (and (>= n bytes) (bytes-integer octets 0 bytes big))))
      (list
       (multiple-value-bind (s e) (hex-selection-range ed)
         (format nil " offset 0x~(~X~) (~D) of 0x~(~X~) (~D)  ~:[little~;big~]-endian~@[  selected ~D~]~@[  bookmark ~A~]"
                 off off size size big (and s (- e s))
                 (hex-bookmark-at b off (1+ off))))
       (if (zerop n)
           " end of file"
           (let ((byte (aref octets 0)))
             (format nil " u8 ~D  i8 ~D  hex ~(~2,'0X~)  oct ~3,'0O  bin ~8,'0B  chr ~A~@[  utf8 ~A~]"
                     byte (bytes-integer octets 0 1 big t) byte byte byte
                     (if (<= 32 byte 126) (format nil "'~C'" (code-char byte)) "-")
                     (utf8-at octets 0))))
       (format nil " u16 ~A  i16 ~A  u32 ~A  i32 ~A" (value "u16") (value "i16") (value "u32") (value "i32"))
       (format nil " u64 ~A  i64 ~A" (value "u64") (value "i64"))
       (format nil " f16 ~A  f32 ~A  f64 ~A" (value "f16") (value "f32") (value "f64"))
       (format nil " time32 ~A  time64 ~A  uleb128 ~A  sleb128 ~A"
               (or (and (uint 4) (unix-time-string (uint 4))) "-")
               (or (and (uint 8) (unix-time-string (uint 8))) "-")
               (or (decode-leb128 octets 0) "-")
               (or (decode-leb128 octets 0 t) "-"))
       (format nil " dos ~A  filetime ~A  ipv4 ~A  ipv6 ~A"
               (or (and (uint 4)
                        ;; Time then date, as FAT and zip store them.
                        (dos-datetime-string (bytes-integer octets 0 2 big)
                                             (bytes-integer octets 2 2 big)))
                   "-")
               (or (and (uint 8) (filetime-string (uint 8))) "-")
               (or (ipv4-string octets 0) "-")
               (or (ipv6-string octets 0) "-"))
       (format nil " guid ~A  bits ~A"
               (or (guid-string octets 0 big) "-")
               (if (zerop n) "-" (bits-string octets 0 4)))))))

(defun render-hex-view (ed &key (message t) (current t))
  "RENDER-VIEW for a hex buffer."
  (let* ((geo (hex-geometry ed))
         (rows (editor-rows ed))
         (cols (editor-cols ed))
         (text-rows (editor-text-rows ed))
         (inspector (hex-inspector-rows ed))
         (data-rows (- text-rows inspector))
         (g (make-grid rows cols))
         (b (editor-buffer ed))
         (text (buffer-text b))
         (size (buffer-length b))
         (off (cursor-offset ed))
         (pane (buffer-hex-pane b))
         (peer (buffer-hex-peer b))
         (saved (buffer-saved-text b))
         (same-size (= size (rope-chars saved)))
         (mark-s (car (buffer-hex-highlight b)))
         (mark-e (cdr (buffer-hex-highlight b)))
         (cur-r 0) (cur-c 0))
    (hex-scroll-to-cursor ed geo)
    (multiple-value-bind (sel-s sel-e) (hex-selection-range ed)
      (multiple-value-bind (chg-s chg-e) (hex-changed-bounds b)
        (let ((r 0) (row (window-top ed)) (last-row (hex-row-of geo size)))
          (loop while (and (< r data-rows) (<= row last-row)) do
            (when (and (plusp (hexgeo-para geo)) (> row (window-top ed))
                       (zerop (mod row (hexgeo-para geo))))
              (incf r)
              (when (>= r data-rows) (return)))
            (let* ((start (hex-row-start geo row))
                   (end (hex-row-end geo row size))
                   (bytes (rope-substring text start end))
                   (old (and chg-s same-size (< start chg-e) (> end chg-s)
                             (rope-substring saved start end)))
                   (differs (and peer (hex-diff-row b start end)))
                   (mark (hex-bookmark-at b start end)))
              (put-string g r 0 (hex-address-text geo start) (if mark +attr-keyword+ 5))
              (when mark (grid-put g r (hexgeo-addr-width geo) #\* +attr-keyword+))
              (loop for o from start below end
                    for i from 0
                    do (let* ((ch (char bytes i))
                              (byte (char-byte ch))
                              (column (hex-column-of geo o))
                              (attr (cond ((and sel-s (<= sel-s o) (< o sel-e)) 1)
                                          ((and mark-s (<= mark-s o) (< o mark-e)) 2)
                                          ((and differs (= 1 (sbit differs i))) 2)
                                          ((and chg-s (<= chg-s o) (< o chg-e)
                                                (or (not same-size) (char/= ch (char old i))))
                                           +attr-changed+)
                                          (t 0)))
                              ;; The cursor's byte is also marked in the pane it is not in.
                              (twin (and current (= o off) (not sel-s))))
                         (let ((x (aref (hexgeo-xh geo) column))
                               (ha (if (and twin (eq pane :text)) +attr-match+ attr)))
                           (grid-put g r x (char-downcase (digit-char (ash byte -4) 16)) ha)
                           (grid-put g r (1+ x) (char-downcase (digit-char (logand byte 15) 16)) ha))
                         (grid-put g r (aref (hexgeo-xt geo) column) (hex-text-cell ch)
                                   (if (and twin (eq pane :hex)) +attr-match+ attr))))
              (when (and (<= start off) (or (< off end) (and (= off size) (= row last-row))))
                (let ((column (hex-column-of geo off)))
                  (setf cur-r r
                        cur-c (if (eq pane :text)
                                  (aref (hexgeo-xt geo) column)
                                  (+ (aref (hexgeo-xh geo) column) (buffer-hex-nibble b)))))))
            (incf r)
            (incf row))
          (loop for rr from r below data-rows do (grid-put g rr 0 #\~ 4)))))
    (when (plusp inspector)
      (loop for line in (hex-inspector-lines ed)
            for i from 0 below inspector
            do (put-string g (+ data-rows i) 0 line (if (zerop i) 5 0))))
    (when (statusline-visible-p ed)
      (put-string g text-rows 0 (hex-status-text ed cols) (if current 6 +attr-inactive-status+)))
    (when message
      (multiple-value-bind (cr cc) (render-status ed g)
        (when cr (setf cur-r cr cur-c cc))))
    (values g cur-r (min cur-c (1- cols)))))

;;; Searching for bytes

(defparameter +hex-search-chunk+ 65536)

(defun rope-search-forward (text pattern start)
  "Offset of the first PATTERN (a string) in rope TEXT at or after START, or NIL."
  (let* ((size (rope-chars text)) (n (length pattern)) (pos (max 0 start)))
    (when (plusp n)
      (loop while (<= (+ pos n) size) do
        (let* ((end (min size (+ pos +hex-search-chunk+ n -1)))
               (hit (search pattern (rope-substring text pos end))))
          (when hit (return (+ pos hit)))
          (when (>= end size) (return nil))
          (setf pos (- end (1- n))))))))

(defun hex-search-forward (b pattern start)
  "Offset of the first PATTERN (a byte-character string) at or after START, or NIL."
  (rope-search-forward (buffer-text b) pattern start))

(defun hex-search-backward (b pattern start)
  "Offset of the last PATTERN that begins at or before START, or NIL."
  (let* ((text (buffer-text b)) (size (rope-chars text)) (n (length pattern))
         (hi (min size (+ start n))))
    (when (plusp n)
      (loop while (>= hi n) do
        (let* ((lo (max 0 (- hi +hex-search-chunk+ n -1)))
               (hit (search pattern (rope-substring text lo hi) :from-end t)))
          (when hit (return (+ lo hit)))
          (when (zerop lo) (return nil))
          (setf hi (+ lo (1- n))))))))

(defun parse-hex-digits (text)
  "The byte-character string for hex digits in TEXT (spaces, commas and 0x ignored), or NIL."
  (let* ((clean (remove-if (lambda (ch) (find ch " ,;:_")) (cl-ppcre:regex-replace-all "0[xX]" text "")))
         (clean (remove #\Tab (remove #\Newline (remove #\Return clean)))))
    (when (and (plusp (length clean)) (evenp (length clean))
               (every (lambda (ch) (digit-char-p ch 16)) clean))
      (let ((s (make-string (floor (length clean) 2))))
        (dotimes (i (length s) s)
          (setf (schar s i) (byte-char (parse-integer clean :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16))))))))

(defun parse-text-pattern (text)
  "TEXT as bytes: UTF-8, with \\xNN for a byte and \\\\ for a backslash."
  (let ((out (make-string-output-stream)) (i 0) (n (length text)))
    (loop while (< i n) do
      (let ((ch (char text i)))
        (cond ((and (char= ch #\\) (< (+ i 3) n) (char-equal (char text (1+ i)) #\x)
                    (digit-char-p (char text (+ i 2)) 16) (digit-char-p (char text (+ i 3)) 16))
               (write-char (byte-char (parse-integer text :start (+ i 2) :end (+ i 4) :radix 16)) out)
               (incf i 4))
              ((and (char= ch #\\) (< (1+ i) n) (char= (char text (1+ i)) #\\))
               (write-char #\\ out)
               (incf i 2))
              (t (write-string (text-to-byte-chars (string ch)) out)
                 (incf i)))))
    (get-output-stream-string out)))

(defun hex-find (ed pattern forward &key (count 1))
  "Move to the next (or previous) PATTERN, wrapping as 'wrapscan' says."
  (let* ((b (editor-buffer ed)) (off (cursor-offset ed)) (found nil))
    (dotimes (i (or count 1))
      (setf found
            (if forward
                (or (hex-search-forward b pattern (1+ off))
                    (and (option :wrapscan) (hex-search-forward b pattern 0)))
                (or (and (plusp off) (hex-search-backward b pattern (1- off)))
                    (and (option :wrapscan) (hex-search-backward b pattern (buffer-length b))))))
      (unless found (vi-error "Bytes not found"))
      (setf off found))
    (set-jump-mark ed)
    (hex-goto ed found)))

;;; Commands

(defvar *hex-map* (make-keymap))

(defparameter *hex-delegated-keys*
  (list #\u (ctrl #\r) (ctrl #\w) #\Z (ctrl #\^) (ctrl #\l) (ctrl #\g) (ctrl #\z) #\q #\@)
  "First keys of commands a hex view passes to normal mode unchanged.")

(defvar *hex-register* nil "The register named before the hex view command that is running, or NIL.")

(defmacro defhex (name keys (ed count) &body body)
  "Define a hex view command. COUNT is the number typed before it, or NIL."
  `(progn
     (defun ,name (,ed ,count) (declare (ignorable ,ed ,count)) ,@body)
     (dolist (k ',keys) (keymap-bind *hex-map* k ',name))
     ',name))

(defun hex-read-command (ed)
  "Read a register, a count and a command: (values function count register), or :DELEGATE."
  (let ((count nil) (register nil) (prefix '()) (k (next-key ed)))
    (loop
      (cond ((and (eql k #\") (null register))
             (let ((name (next-char ed)))
               (setf register (check-register name))
               (setf prefix (append prefix (list k name)))))
            ((and (characterp k) (digit-char-p k) (or count (char/= k #\0)))
             (setf count (+ (* 10 (or count 0)) (digit-char-p k))
                   prefix (append prefix (list k))))
            (t (return)))
      (setf k (next-key ed)))
    (let ((keys (list k)))
      (loop
        (let ((fn (keymap-lookup *hex-map* keys)))
          (cond (fn (return (values fn count register)))
                ((keymap-prefix-p *hex-map* keys)
                 (setf keys (append keys (list (next-key ed)))))
                ((member (first keys) *hex-delegated-keys*)
                 (push-keys ed (append prefix keys) :noremap t)
                 (return :delegate))
                (t (vi-error))))))))

(defun hex-execute-next (ed)
  (multiple-value-bind (fn count register) (hex-read-command ed)
    (let* ((b (editor-buffer ed))
           (before (buffer-text b))
           (selected (multiple-value-bind (s e) (hex-selection-range ed) (and s (- e s))))
           (log (make-array 8 :adjustable t :fill-pointer 0)))
      (setf (buffer-hex-highlight b) nil)
      ;; The window follows the cursor when it is drawn; commands that scroll need it now.
      (hex-scroll-to-cursor ed (hex-geometry ed))
      (if (eq fn :delegate)
          (let ((cmd (read-normal-command ed)))
            (when cmd (execute-cmd ed cmd)))
          (unwind-protect
               (let ((*hex-register* register)
                     (*key-log* log))
                 (funcall fn ed count))
            ;; A command that changed bytes is what . repeats, with the keys it read.
            (when (and (eq b (editor-buffer ed)) (hex-buffer-p b)
                       (not (eq before (buffer-text b)))
                       (not (eq fn 'hex-repeat)))
              (setf (editor-hex-last-change ed)
                    (list fn count register (coerce log 'list) selected)))))
      (when (hex-buffer-p (editor-buffer ed))
        (clamp-cursor ed)
        (hex-sync-peer ed)))))

(defhex hex-repeat (".") (ed count)
  (destructuring-bind (&optional fn old-count register keys selected) (editor-hex-last-change ed)
    (unless fn (vi-error "No change to repeat"))
    (let ((b (editor-buffer ed)) (off (cursor-offset ed)))
      ;; A command that acted on a selection acts on as many bytes from the cursor.
      (when (and selected (not (buffer-hex-anchor b)))
        (when (>= off (buffer-length b)) (vi-error "No bytes here"))
        (setf (buffer-hex-anchor b) off)
        (hex-goto ed (min (hex-last-offset b) (+ off selected -1))))
      (let ((source (push-keys ed keys :noremap t :barrier t)))
        (unwind-protect
             (let ((*hex-register* register) (*key-log* nil))
               (funcall fn ed (or count old-count)))
          (pop-source ed source)
          (setf (buffer-hex-anchor b) nil))))))

;;; Movement

(defun hex-move (ed delta)
  (hex-goto ed (+ (cursor-offset ed) delta)))

(defhex hex-left ("h" "<Left>" "<BS>") (ed count) (hex-move ed (- (or count 1))))
(defhex hex-right ("l" "<Right>" "<Space>") (ed count) (hex-move ed (or count 1)))
(defhex hex-down ("j" "<Down>" "<C-n>" "<CR>") (ed count)
  (hex-move ed (* (or count 1) (hexgeo-cols (hex-geometry ed)))))
(defhex hex-up ("k" "<Up>" "<C-p>") (ed count)
  (let ((step (hexgeo-cols (hex-geometry ed))) (off (cursor-offset ed)))
    (hex-goto ed (- off (* step (min (or count 1) (floor off step)))))))

(defun hex-word-size (ed)
  (let ((group (hexgeo-group (hex-geometry ed))))
    (if (> group 1) group 4)))

(defhex hex-word-forward ("w") (ed count)
  (let ((size (hex-word-size ed)) (off (cursor-offset ed)))
    (hex-goto ed (* size (+ (floor off size) (or count 1))))))
(defhex hex-word-backward ("b") (ed count)
  (let ((size (hex-word-size ed)) (off (cursor-offset ed)))
    (hex-goto ed (* size (max 0 (- (ceiling off size) (or count 1)))))))

(defhex hex-row-first ("0" "^" "<Home>") (ed count)
  (let ((geo (hex-geometry ed)))
    (hex-goto ed (hex-row-start geo (hex-row-of geo (cursor-offset ed))))))
(defhex hex-row-last ("$" "<End>") (ed count)
  (let* ((geo (hex-geometry ed)) (size (buffer-length (editor-buffer ed))))
    (hex-goto ed (max 0 (1- (hex-row-end geo (hex-row-of geo (cursor-offset ed)) size))))))

(defhex hex-first ("gg") (ed count)
  (set-jump-mark ed)
  (hex-goto ed (or count 0)))
(defhex hex-last ("G") (ed count)
  (set-jump-mark ed)
  (hex-goto ed (or count (hex-last-offset (editor-buffer ed)))))

(defun hex-scroll (ed rows)
  "Move the cursor and the window ROWS rows."
  (let ((step (hexgeo-cols (hex-geometry ed))))
    (setf (window-top ed) (max 0 (+ (window-top ed) rows)))
    (hex-move ed (* rows step))))

(defhex hex-page-down ("<C-f>" "<PageDown>") (ed count)
  (hex-scroll ed (* (or count 1) (max 1 (- (hex-data-rows ed) 2)))))
(defhex hex-page-up ("<C-b>" "<PageUp>") (ed count)
  (hex-scroll ed (- (* (or count 1) (max 1 (- (hex-data-rows ed) 2))))))
(defhex hex-half-down ("<C-d>") (ed count) (hex-scroll ed (or count (max 1 (floor (hex-data-rows ed) 2)))))
(defhex hex-half-up ("<C-u>") (ed count) (hex-scroll ed (- (or count (max 1 (floor (hex-data-rows ed) 2))))))

(defhex hex-line-down ("<C-e>") (ed count)
  (let* ((geo (hex-geometry ed)) (n (or count 1)))
    (setf (window-top ed) (min (hex-row-of geo (buffer-length (editor-buffer ed))) (+ (window-top ed) n)))
    (when (< (hex-row-of geo (cursor-offset ed)) (window-top ed))
      (hex-move ed (* (hexgeo-cols geo) (- (window-top ed) (hex-row-of geo (cursor-offset ed))))))))
(defhex hex-line-up ("<C-y>") (ed count)
  (let* ((geo (hex-geometry ed)))
    (setf (window-top ed) (max 0 (- (window-top ed) (or count 1))))
    (let ((bottom (+ (window-top ed) (hex-visible-rows geo (window-top ed) (hex-data-rows ed)) -1))
          (row (hex-row-of geo (cursor-offset ed))))
      (when (> row bottom)
        (hex-move ed (- (* (hexgeo-cols geo) (- row bottom))))))))

(defun hex-paragraph-rows (ed)
  (let ((para (hexgeo-para (hex-geometry ed)))) (if (plusp para) para 16)))

(defhex hex-paragraph-forward ("}") (ed count)
  (let* ((geo (hex-geometry ed)) (para (hex-paragraph-rows ed))
         (row (hex-row-of geo (cursor-offset ed))))
    (set-jump-mark ed)
    (hex-goto ed (hex-row-start geo (* para (+ (floor row para) (or count 1)))))))
(defhex hex-paragraph-backward ("{") (ed count)
  (let* ((geo (hex-geometry ed)) (para (hex-paragraph-rows ed))
         (off (cursor-offset ed))
         (row (hex-row-of geo off))
         ;; From inside a paragraph, its start; from its start, the one before.
         (at-start (= off (hex-row-start geo (* para (floor row para)))))
         (target (- (floor row para) (if at-start (or count 1) (1- (or count 1))))))
    (set-jump-mark ed)
    (hex-goto ed (hex-row-start geo (* para (max 0 target))))))

(defhex hex-switch-pane ("<Tab>") (ed count)
  (let ((b (editor-buffer ed)))
    (setf (buffer-hex-pane b) (if (eq (buffer-hex-pane b) :hex) :text :hex)
          (buffer-hex-nibble b) 0)))

(defhex hex-set-mark ("m") (ed count)
  (let ((ch (next-char ed)))
    (unless (alpha-char-p ch) (vi-error))
    (set-mark (editor-buffer ed) ch (cursor-offset ed))))

(defun hex-goto-mark (ed)
  (let* ((ch (next-char ed))
         (name (if (find ch "'`") #\' ch))
         (off (or (get-mark (editor-buffer ed) name) (vi-error "Mark not set"))))
    (set-jump-mark ed)
    (hex-goto ed off)))
(defhex hex-mark-jump ("'" "`") (ed count) (hex-goto-mark ed))

;;; Selecting

(defhex hex-select ("v") (ed count)
  (let ((b (editor-buffer ed)))
    (setf (buffer-hex-anchor b) (if (buffer-hex-anchor b) nil (cursor-offset ed)))))

(defhex hex-select-swap ("o") (ed count)
  (let* ((b (editor-buffer ed)) (anchor (buffer-hex-anchor b)))
    (when anchor
      (setf (buffer-hex-anchor b) (cursor-offset ed))
      (hex-goto ed anchor))))

(defhex hex-escape ("<Esc>") (ed count)
  (let ((b (editor-buffer ed)))
    (setf (buffer-hex-anchor b) nil (buffer-hex-nibble b) 0)))

(defun hex-end-selection (ed)
  (setf (buffer-hex-anchor (editor-buffer ed)) nil))

;;; Changing bytes

(defun hex-replace-bytes (ed start end chars)
  "Replace bytes [START,END) with the byte characters CHARS."
  (buffer-replace (editor-buffer ed) start end chars))

(defun hex-overwrite (ed offset chars)
  "Write CHARS over the bytes at OFFSET, extending the buffer at its end."
  (let ((size (buffer-length (editor-buffer ed))))
    (hex-replace-bytes ed offset (min size (+ offset (length chars))) chars)))

(defun hex-yank-range (ed start end kind)
  (register-store ed *hex-register* (buffer-substring (editor-buffer ed) start end) nil :kind kind))

(defhex hex-yank ("y") (ed count)
  (multiple-value-bind (s e) (hex-range ed count)
    (hex-yank-range ed s e :yank)
    (hex-end-selection ed)
    (hex-goto ed s)
    (set-message ed "~D byte~:P yanked" (- e s))))

(defun hex-delete-range (ed start end)
  (when (< start end)
    (hex-yank-range ed start end :delete)
    (with-change-group (ed)
      (hex-replace-bytes ed start end "")
      (hex-goto ed start))
    (when (> (- end start) 1) (set-message ed "~D bytes deleted" (- end start)))))

(defhex hex-delete ("x" "d" "<Del>") (ed count)
  (multiple-value-bind (s e) (hex-range ed count)
    (hex-end-selection ed)
    (hex-delete-range ed s e)))

(defhex hex-delete-before ("X") (ed count)
  (let ((off (cursor-offset ed)))
    (hex-end-selection ed)
    (hex-delete-range ed (max 0 (- off (or count 1))) off)))

(defun hex-read-byte (ed)
  "Read one byte from the keyboard for the pane the cursor is in: two hex
digits, or a character (the first byte of its UTF-8 form). Returns byte characters."
  (let ((b (editor-buffer ed)))
    (if (eq (buffer-hex-pane b) :text)
        (let ((k (next-key ed)))
          (cond ((key-enter-p k) (string (byte-char 10)))
                ((and (characterp k) (not (eql k +esc+))) (text-to-byte-chars (string k)))
                (t (cancel-silently))))
        (let* ((hi (digit-char-p (next-char ed) 16))
               (lo (and hi (digit-char-p (next-char ed) 16))))
          (unless lo (vi-error "Two hex digits are needed (Tab changes to the text pane)"))
          (string (byte-char (+ (* 16 hi) lo)))))))

(defhex hex-replace-one ("r") (ed count)
  (let* ((b (editor-buffer ed)) (chars (hex-read-byte ed)))
    (multiple-value-bind (s e) (hex-selection-range ed)
      (with-change-group (ed)
        (cond (s
               ;; Fill the selection with the byte.
               (hex-replace-bytes ed s e (make-string (- e s) :initial-element (char chars 0)))
               (hex-end-selection ed)
               (hex-goto ed s))
              (t
               (let* ((off (cursor-offset ed))
                      (fill (if count (make-string count :initial-element (char chars 0)) chars)))
                 (when (>= off (buffer-length b)) (vi-error "No byte here to replace"))
                 (hex-overwrite ed off fill)
                 (hex-goto ed (+ off (length fill) -1)))))))))

(defun hex-type-nibble (ed digit mode)
  "A hex digit typed in the hex pane."
  (let* ((b (editor-buffer ed)) (off (cursor-offset ed)) (size (buffer-length b)))
    (cond ((zerop (buffer-hex-nibble b))
           (if (and (eq mode :replace) (< off size))
               (let ((old (char-byte (buffer-char b off))))
                 (hex-replace-bytes ed off (1+ off) (string (byte-char (logior (ash digit 4) (logand old 15))))))
               (hex-replace-bytes ed off off (string (byte-char (ash digit 4)))))
           (hex-goto ed off)
           (setf (buffer-hex-nibble b) 1))
          (t
           (let ((old (char-byte (buffer-char b off))))
             (hex-replace-bytes ed off (1+ off) (string (byte-char (logior (logand old #xF0) digit)))))
           (hex-goto ed (1+ off))))))

(defun hex-type-chars (ed chars mode)
  (let ((off (cursor-offset ed)))
    (if (eq mode :replace)
        (hex-overwrite ed off chars)
        (hex-replace-bytes ed off off chars))
    (hex-goto ed (+ off (length chars)))))

(defun hex-input (ed mode)
  "Type bytes until ESC: MODE :INSERT adds them, :REPLACE writes over what is there."
  (let ((b (editor-buffer ed)))
    (hex-end-selection ed)
    (setf (buffer-hex-state b) mode (buffer-hex-nibble b) 0)
    (unwind-protect
         (with-change-group (ed)
           (loop
             (let ((k (next-key ed)))
               (cond ((eql k +esc+) (return))
                     ((eql k #\Tab)
                      (setf (buffer-hex-pane b) (if (eq (buffer-hex-pane b) :hex) :text :hex)
                            (buffer-hex-nibble b) 0))
                     ((key-backspace-p k)
                      (let ((off (cursor-offset ed)))
                        (cond ((plusp (buffer-hex-nibble b)) (setf (buffer-hex-nibble b) 0))
                              ((zerop off))
                              ((eq mode :insert)
                               (hex-replace-bytes ed (1- off) off "")
                               (hex-goto ed (1- off)))
                              (t (hex-goto ed (1- off))))))
                     ((eq (buffer-hex-pane b) :text)
                      (cond ((key-enter-p k) (hex-type-chars ed (string (byte-char 10)) mode))
                            ((characterp k) (hex-type-chars ed (text-to-byte-chars (string k)) mode))))
                     ((and (characterp k) (digit-char-p k 16))
                      (hex-type-nibble ed (digit-char-p k 16) mode))
                     ((and (characterp k) (char= k #\Space)))
                     (t (ring-bell ed))))))
      (setf (buffer-hex-state b) nil
            (buffer-hex-nibble b) 0))))

(defhex hex-replace-mode ("R") (ed count) (hex-input ed :replace))
(defhex hex-insert ("i") (ed count) (hex-input ed :insert))
(defhex hex-append ("a") (ed count)
  (let ((off (cursor-offset ed)))
    (when (< off (buffer-length (editor-buffer ed))) (hex-goto ed (1+ off)))
    (hex-input ed :insert)))
(defhex hex-append-end ("A") (ed count)
  (hex-goto ed (buffer-length (editor-buffer ed)))
  (hex-input ed :insert))

(defun hex-register-chars (ed)
  (let ((r (register-get ed *hex-register*)))
    (unless r (vi-error "Nothing to put"))
    (text-to-byte-chars (reg-text r))))

(defun hex-put (ed count after)
  (let* ((chars (hex-register-chars ed))
         (b (editor-buffer ed))
         (off (cursor-offset ed))
         (at (if (and after (< off (buffer-length b))) (1+ off) off))
         (all (if (and count (> count 1))
                  (apply #'concatenate 'string (make-list count :initial-element chars))
                  chars)))
    (hex-end-selection ed)
    (with-change-group (ed)
      (hex-replace-bytes ed at at all)
      (hex-goto ed (+ at (max 0 (1- (length all))))))
    (set-message ed "~D byte~:P inserted" (length all))))

(defhex hex-put-after ("p") (ed count) (hex-put ed count t))
(defhex hex-put-before ("P") (ed count) (hex-put ed count nil))

;;; Searching, from the keyboard

(defun hex-search-prompt (ed forward)
  (let* ((b (editor-buffer ed))
         (input (read-cmdline ed (if forward "/" "?")))
         (pattern (cond ((string= input "")
                         (or (car (buffer-hex-search b)) (vi-error "No previous search")))
                        ((eq (buffer-hex-pane b) :text) (parse-text-pattern input))
                        (t (or (parse-hex-digits input)
                               (vi-error "Hex pane: type pairs of hex digits (Tab changes to the text pane to search for text)"))))))
    (push-history ed (if forward #\/ #\?) input)
    (setf (buffer-hex-search b) (cons pattern forward))
    (hex-find ed pattern forward)))

(defhex hex-search-forward-command ("/") (ed count) (hex-search-prompt ed t))
(defhex hex-search-backward-command ("?") (ed count) (hex-search-prompt ed nil))

(defun hex-search-again (ed count reverse)
  (let ((last (buffer-hex-search (editor-buffer ed))))
    (unless last (vi-error "No previous search"))
    (hex-find ed (car last) (if reverse (not (cdr last)) (cdr last)) :count count)))
(defhex hex-search-next ("n") (ed count) (hex-search-again ed count nil))
(defhex hex-search-previous ("N") (ed count) (hex-search-again ed count t))

;;; Display toggles

(defhex hex-toggle-endian ("ge") (ed count)
  (setf (option :bigendian) (not (option :bigendian)))
  (set-message ed "~:[little~;big~]-endian" (option :bigendian)))

(defhex hex-toggle-inspector ("gi") (ed count)
  (setf (option :hexinspect) (not (option :hexinspect))))

;;; Ex commands from a hex view

(defhex hex-ex (":") (ed count)
  (let ((b (editor-buffer ed)))
    (multiple-value-bind (s e) (hex-selection-range ed)
      (let ((*hex-selection* (and s (cons s e))))
        (unwind-protect (ex-prompt ed "")
          (when s (setf (buffer-hex-anchor b) nil)))))))

(defun parse-offset (text &optional current)
  "The offset TEXT names: decimal, 0x hex, or with CURRENT a +N or -N relative to it. NIL if it is none."
  (let* ((s (trim-blanks text))
         (relative (and current (plusp (length s)) (find (char s 0) "+-")))
         (body (if relative (subseq s 1) s))
         (hex (string-prefix-p "0x" (string-downcase body)))
         (digits (if hex (subseq body 2) body))
         (radix (if hex 16 10)))
    (when (and (plusp (length digits)) (every (lambda (ch) (digit-char-p ch radix)) digits))
      (let ((n (parse-integer digits :radix radix)))
        (cond ((null relative) n)
              ((char= relative #\+) (+ current n))
              (t (- current n)))))))

(defun hex-ex-goto (ed line)
  "In a hex view an ex line that is just a number is an offset to go to. Returns true if LINE was one."
  (let ((off (parse-offset line (cursor-offset ed))))
    (when off
      (set-jump-mark ed)
      (hex-goto ed off)
      t)))
