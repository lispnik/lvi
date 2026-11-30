;;;; hex/render.lisp — the hex view: drawing the rows, the inspector and the status line
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>

(in-package #:lvi)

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
