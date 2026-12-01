;;;; display.lisp — render editor state to a cell grid, diff it to the terminal
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; RENDER is pure (editor state -> grid + cursor position) so it is tested
;;;; headless. EMIT-DIFF sends only the cells that changed since the last frame.

(in-package #:lvi)

;;; Each cell has an attribute: the number of a face (theme.lisp), which says
;;; what kind of text it is. *ATTR-SGR* holds how the theme in use draws each.
;;; 0 normal, 1 selection, 2 search match, 3 error, 4 filler (~ @), 5 line
;;; number, 6 status line, then syntax (see syntax.lisp): 7 comment, 8 string,
;;; 9 keyword, 10 special form, 11 defined name, 12 matching bracket; 13 the
;;; status line of a window that is not current and the bar between windows;
;;; 14 a byte changed since the buffer was saved; 15 a prompt.

(defun repl-line-attrs (ed line string)
  "Attributes for a REPL buffer line: only the input after the prompt is Lisp."
  (let ((repl (current-repl ed)))
    (when (and repl (option :syntax) (plusp (length string))
               (eq (editor-buffer ed) (repl-buffer repl))
               (repl-input repl) (not (repl-reply repl)))
      (let ((b (editor-buffer ed)))
        (multiple-value-bind (il ic) (offset-pos b (repl-input-start repl))
          (when (<= il line (+ il 500))
            (let ((state 0) (attrs nil))
              (loop for l from il to line
                    do (let* ((s (if (= l line) string (line-text b l)))
                              (from (if (= l il) (min ic (length s)) 0))
                              (text (subseq s from))
                              (a (and (= l line)
                                      (make-array (length text) :element-type 'fixnum :initial-element 0))))
                         (setf state (lisp-lex-line text state a))
                         (when a
                           (setf attrs (make-array (length s) :element-type 'fixnum :initial-element 0))
                           (replace attrs a :start1 from))))
              attrs)))))))

(defvar *bracket-match* '()
  "Positions (line col) of brackets to highlight in the frame being rendered.")

(defun cursor-bracket-match (ed)
  "The bracket at the cursor (or just before it in insert mode) and its match,
when the match is in the window."
  (when (and (option :showmatch) (not (visual-mode ed)))
    (let* ((b (editor-buffer ed))
           (line (cursor-line ed))
           (s (line-text b line))
           (col (cursor-col ed))
           (at (cond ((> (length s) *syntax-max-line*) nil)
                     ((and (< col (length s)) (find (char s col) +brackets+)) col)
                     ((and (insert-like-mode-p ed) (< 0 col (1+ (length s)))
                           (find (char s (1- col)) +brackets+))
                      (1- col)))))
      (when at
        (multiple-value-bind (l c)
            (find-matching-bracket b line at
                                   :min-line (window-top ed)
                                   :max-line (+ (window-top ed) (editor-text-rows ed))
                                   :max-length *syntax-max-line*)
          (when l
            (if (= at col)
                (list (list l c))
                (list (list l c) (list line at)))))))))

(defstruct (grid (:constructor %make-grid))
  (rows 0 :type fixnum)
  (cols 0 :type fixnum)
  (cells #() :type simple-vector)
  (attrs (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*))))

(defun make-grid (rows cols)
  (%make-grid :rows rows :cols cols
              :cells (make-array (* rows cols) :initial-element #\Space)
              :attrs (make-array (* rows cols) :element-type 'fixnum :initial-element 0)))

(defun grid-put (g r c cell attr)
  (when (and (< -1 r (grid-rows g)) (< -1 c (grid-cols g)))
    (let ((i (+ (* r (grid-cols g)) c)))
      (setf (svref (grid-cells g) i) cell
            (aref (grid-attrs g) i) attr))))

(defun grid-cell (g r c) (svref (grid-cells g) (+ (* r (grid-cols g)) c)))

(defun grid-row-string (g r)
  "Row R as a string (for tests); wide-char continuations are skipped."
  (with-output-to-string (out)
    (dotimes (c (grid-cols g))
      (let ((cell (grid-cell g r c)))
        (cond ((null cell))
              ((stringp cell) (write-string cell out))
              (t (write-char cell out)))))))

;;; Laying out one buffer line

(defun char-cells (ch vcol)
  "Cells for CH at virtual column VCOL: a list of cell values (NIL marks a wide-char continuation)."
  (let ((code (char-code ch)))
    (cond ((char= ch #\Tab)
           (if (option :list)
               (list #\^ #\I)
               (make-list (let ((ts (option :tabstop))) (- ts (mod vcol ts))) :initial-element #\Space)))
          ((or (< code 32) (= code 127)) (list #\^ (code-char (logxor code 64))))
          ((<= #x80 code #x9f) (coerce (format nil "<~(~2,'0x~)>" code) 'list))
          ;; A byte that was not valid UTF-8 (see files.lisp).
          ((<= #xDC80 code #xDCFF) (coerce (format nil "<~(~2,'0x~)>" (- code #xDC00)) 'list))
          ((<= #xD800 code #xDFFF) (list #\?))
          (t (case (char-width ch vcol)
               (0 :combining)
               (2 (list ch nil))
               (t (list ch)))))))

(defun selection-cols (ed line len)
  "Character columns [s, e) selected on LINE, or NIL. E may be LEN+1 (the newline)."
  (when (and (visual-mode ed) (visual-start ed))
    (multiple-value-bind (l1 c1 l2 c2) (visual-bounds ed)
      (when (<= l1 line l2)
        (case (visual-mode ed)
          (:line (values 0 (1+ len)))
          (:block (let ((r (block-visual-region ed)))
                    (block-cols (line-text (editor-buffer ed) line)
                                (region-vstart r) (region-vend r) (region-eol r))))
          (t (values (if (= line l1) c1 0)
                     (if (= line l2) (1+ c2) (1+ len)))))))))

(defun highlight-ranges (ed line string)
  ;; While a command line is previewed its marks are the only ones.
  (multiple-value-bind (marked previewing) (preview-ranges ed line)
    (when previewing (return-from highlight-ranges marked)))
  (let ((ranges '()))
    (let ((cm (editor-confirm-match ed)))
      (when (and cm (= (first cm) line))
        (push (list (second cm) (max (1+ (second cm)) (third cm)) 1) ranges)))
    (when (and (option :hlsearch) (editor-last-search ed) (not (editor-hl-suppressed ed)))
      (let ((scanner (ignore-errors (editor-scanner ed (editor-last-search ed)))))
        (when scanner
          (cl-ppcre:do-scans (s e rs re scanner string)
            (push (list s (max (1+ s) e) 2) ranges)))))
    ranges))

(defun layout-line (ed string line width)
  "Cells and attributes for STRING wrapped at WIDTH, and the cell index where
each character starts. Returns (values cells attrs starts)."
  (let ((cells (make-array (+ 8 (length string)) :adjustable t :fill-pointer 0))
        (attrs (make-array (+ 8 (length string)) :adjustable t :fill-pointer 0))
        (starts (make-array (1+ (length string))))
        (vcol 0)
        (len (length string))
        (ranges (highlight-ranges ed line string))
        (syntax (if (repl-buffer-p ed)
                    (repl-line-attrs ed line string)
                    (syntax-line-attrs (editor-buffer ed) line string)))
        (brackets (loop for (l c) in *bracket-match* when (= l line) collect c)))
    (multiple-value-bind (sel-s sel-e) (selection-cols ed line len)
      (flet ((attr-for (i)
               ;; Selection, then search matches, then the matching bracket, then syntax.
               (cond ((and sel-s (<= sel-s i) (< i sel-e)) 1)
                     ((third (find-if (lambda (r) (and (<= (first r) i) (< i (second r)))) ranges)))
                     ((member i brackets) +attr-match+)
                     (syntax (aref syntax i))
                     (t 0))))
        (dotimes (i len)
          (let* ((ch (char string i))
                 (cl (char-cells ch vcol))
                 (a (attr-for i)))
            (setf (aref starts i) (fill-pointer cells))
            (cond ((eq cl :combining)
                   (if (plusp (fill-pointer cells))
                       (let* ((j (1- (fill-pointer cells)))
                              (j (if (and (null (aref cells j)) (> j 0)) (1- j) j))
                              (prev (aref cells j)))
                         (setf (aref cells j) (concatenate 'string (string prev) (string ch))))
                       (progn (vector-push-extend ch cells) (vector-push-extend a attrs))))
                  (t
                   ;; A wide character never straddles a row boundary.
                   (when (and (option :wrap) (= (length cl) 2) (null (second cl))
                              (= (mod (fill-pointer cells) width) (1- width)))
                     (vector-push-extend #\> cells) (vector-push-extend 4 attrs))
                   (setf (aref starts i) (fill-pointer cells))
                   (dolist (c cl) (vector-push-extend c cells) (vector-push-extend a attrs))
                   (incf vcol (length cl))))))
        (setf (aref starts len) (fill-pointer cells))
        (when (option :list)
          (vector-push-extend #\$ cells) (vector-push-extend 4 attrs))
        ;; A selected line end shows as one highlighted cell.
        (when (and sel-s (> sel-e len) (not (option :list)) (zerop len))
          (vector-push-extend #\Space cells) (vector-push-extend 1 attrs))))
    (values cells attrs starts)))

(defun line-display-width (ed line)
  (let ((s (line-text (editor-buffer ed) line)))
    (+ (string-display-width s) (if (option :list) 1 0))))

(defun number-width (ed)
  (if (option :number)
      (1+ (max 3 (length (princ-to-string (line-count (editor-buffer ed))))))
      0))

(defun text-width (ed) (max 1 (- (editor-cols ed) (number-width ed))))

(defun line-rows (ed line width)
  (if (option :wrap)
      (max 1 (ceiling (line-display-width ed line) width))
      1))

(defun last-visible-line (ed)
  "Last buffer line wholly visible in the window."
  (let* ((b (editor-buffer ed))
         (rows (editor-text-rows ed))
         (width (text-width ed))
         (used 0)
         (line (window-top ed)))
    (loop while (<= line (last-line b)) do
      (incf used (line-rows ed line width))
      (when (> used rows) (return))
      (incf line))
    (max (window-top ed) (1- line))))

(defun scroll-to-cursor (ed)
  (let* ((b (editor-buffer ed))
         (rows (editor-text-rows ed))
         (width (text-width ed))
         (cl (cursor-line ed))
         (so (min (option :scrolloff) (floor (1- rows) 2)))
         (target (min (last-line b) (+ cl so))))
    (when (> (window-top ed) (last-line b)) (setf (window-top ed) (last-line b)))
    (when (< cl (+ (window-top ed) so))
      (setf (window-top ed) (max 0 (- cl so))))
    (when (> (- target (window-top ed)) rows)
      (setf (window-top ed) (max 0 (- target rows -1))))
    (loop while (and (< (window-top ed) cl)
                     (> (loop for l from (window-top ed) to target sum (line-rows ed l width)) rows))
          do (incf (window-top ed)))
    (unless (option :wrap)
      (let* ((s (line-text b cl))
             (v (vcol-of s (cursor-col ed))))
        (cond ((< v (window-leftcol ed)) (setf (window-leftcol ed) v))
              ((>= v (+ (window-leftcol ed) width))
               (setf (window-leftcol ed) (- v width -1))))))))

(defun render-status (ed g)
  (let* ((row (1- (grid-rows g)))
         (cols (grid-cols g))
         (cmdline (editor-cmdline ed))
         (text (cond (cmdline (concatenate 'string (car cmdline) (cdr cmdline)))
                     ((editor-message ed))
                     ((and (option :showmode) (hex-mode-text ed)))
                     ((and (option :showmode) (editor-recording ed) (eq (editor-mode ed) :normal))
                      (format nil "recording @~C" (editor-recording ed)))
                     ((option :showmode)
                      (case (editor-mode ed)
                        (:insert "-- INSERT --")
                        (:replace "-- REPLACE --")
                        (:visual (case (visual-mode ed)
                                   (:line "-- VISUAL LINE --")
                                   (:block "-- VISUAL BLOCK --")
                                   (t "-- VISUAL --")))
                        (t "")))
                     (t "")))
         (attr (if (and (not cmdline) (editor-message ed) (editor-message-error ed)) 3 0))
         (col 0))
    (loop for ch across text
          while (< col cols)
          do (let ((cl (char-cells ch col)))
               (unless (eq cl :combining)
                 (dolist (c cl) (grid-put g row col c attr) (incf col)))))
    ;; After the command line, the completions still to come, as far as they
    ;; fit: the last column is left alone.
    (when (and cmdline (editor-cmdline-hint ed))
      (loop for ch across (printable-line (editor-cmdline-hint ed))
            for c from (+ col 3) below (1- cols)
            do (grid-put g row c ch 4)))
    (let ((end col))
      (when (and (option :ruler) (not cmdline) (not (statusline-visible-p ed)))
        (let* ((hex (buffer-hex (editor-buffer ed)))
               (s (if hex "" (current-line-text ed)))
               (c (cursor-col ed))
               (v (if hex 1 (1+ (vcol-of s c))))
               (ruler (cond
                        ((buffer-hex (editor-buffer ed)) (hex-ruler-text ed))
                        (t (if (/= v (1+ c))
                          (format nil "~D,~D-~D" (1+ (cursor-line ed)) (if (zerop (length s)) 0 (1+ c)) v)
                          (format nil "~D,~D" (1+ (cursor-line ed)) (if (zerop (length s)) 0 (1+ c)))))))
               (start (- cols 18)))
          (when (and (> start (1+ end)) (> start 0))
            (loop for ch across ruler for i from start below cols do (grid-put g row i ch 0)))))
      (if cmdline
          (values row (min (1- cols) (+ (length (car cmdline)) (string-display-width (cdr cmdline)))))
          (values nil nil)))))

(defun render (ed)
  "Render the editor. Returns (values grid cursor-row cursor-col)."
  (if (editor-layout ed)
      (render-windows ed)
      (render-view ed)))

(defun render-windows (ed)
  "Render every window into one grid, then the message line."
  (layout-windows ed)
  (let* ((rows (editor-screen-rows ed))
         (cols (editor-screen-cols ed))
         (g (make-grid rows cols))
         (current (editor-current-win ed))
         (cur-r 0) (cur-c 0))
    (dolist (w (editor-windows ed))
      (call-with-win
       ed w
       (lambda ()
         (multiple-value-bind (vg r c) (render-view ed :message nil :current (eq w current))
           (dotimes (rr (win-h w))
             (dotimes (cc (win-w w))
               (let ((i (+ (* rr (grid-cols vg)) cc)))
                 (grid-put g (+ (win-y w) rr) (+ (win-x w) cc)
                           (svref (grid-cells vg) i) (aref (grid-attrs vg) i)))))
           (when (eq w current)
             (setf cur-r (+ (win-y w) r) cur-c (+ (win-x w) c))))))
      ;; The column right of a window that has a neighbour there.
      (let ((sep (+ (win-x w) (win-w w))))
        (when (< sep cols)
          (dotimes (rr (win-h w))
            (grid-put g (+ (win-y w) rr) sep #\| +attr-inactive-status+)))))
    (multiple-value-bind (cr cc) (render-status ed g)
      (when cr (setf cur-r cr cur-c cc)))
    (values g cur-r cur-c)))

(defun render-view (ed &key (message t) (current t))
  "Render the current window: its text and status line, and with MESSAGE the
message line below. Returns (values grid cursor-row cursor-col)."
  (when (buffer-hex (editor-buffer ed))
    (return-from render-view (render-hex-view ed :message message :current current)))
  (scroll-to-cursor ed)
  (let* ((rows (editor-rows ed))
         (cols (editor-cols ed))
         (text-rows (editor-text-rows ed))
         (g (make-grid rows cols))
         (b (editor-buffer ed))
         (nw (number-width ed))
         (width (text-width ed))
         (wrap (option :wrap))
         (r 0) (line (window-top ed))
         (shown "")     ; the text drawn for LINE: its own, or a preview of it
         (cur-r 0) (cur-c nw)
         (*bracket-match* (and current (cursor-bracket-match ed))))
    (loop while (and (< r text-rows) (<= line (last-line b))) do
      (multiple-value-bind (cells attrs starts)
          (layout-line ed (setf shown (preview-line ed line (line-text b line))) line width)
        (let* ((n (fill-pointer cells))
               (height (if wrap (max 1 (ceiling n width)) 1)))
          (when (and wrap (> (+ r height) text-rows) (/= line (window-top ed)))
            (loop for rr from r below text-rows do (grid-put g rr 0 #\@ 4))
            (setf r text-rows)
            (return))
          (when (plusp nw)
            (let ((num (format nil "~vD " (1- nw) (1+ line))))
              (loop for ch across num for c from 0 do (grid-put g r c ch 5))))
          (if wrap
              (dotimes (i n)
                (grid-put g (+ r (floor i width)) (+ nw (mod i width)) (aref cells i) (aref attrs i)))
              (let ((left (window-leftcol ed)))
                (loop for i from left below (min n (+ left width))
                      do (grid-put g r (+ nw (- i left)) (aref cells i) (aref attrs i)))))
          (when (= line (cursor-line ed))
            (let* ((col (min (cursor-col ed) (length shown)))
                   (ci (if (and (not (insert-like-mode-p ed))
                                (< col (length shown)))
                           ;; Normal mode sits on the last cell of a tab, vi style.
                           (let ((ch (char shown col)))
                             (if (char= ch #\Tab) (max (aref starts col) (1- (aref starts (1+ col)))) (aref starts col)))
                           (aref starts col))))
              (if wrap
                  (setf cur-r (min (1- text-rows) (+ r (floor ci width)))
                        cur-c (+ nw (mod ci width)))
                  (setf cur-r r
                        cur-c (+ nw (max 0 (min (1- width) (- ci (window-leftcol ed)))))))))
          (incf r height)
          (incf line))))
    (loop for rr from r below text-rows do (grid-put g rr 0 #\~ 4))
    (when (statusline-visible-p ed)
      (loop for ch across (statusline-text ed cols)
            for c from 0
            do (grid-put g text-rows c ch (if current 6 +attr-inactive-status+))))
    (when message
      (multiple-value-bind (cr cc) (render-status ed g)
        (when cr (setf cur-r cr cur-c cc))))
    (values g cur-r cur-c)))

;;; Emitting

(defun cell-equal (a b) (equal a b))

(defun emit-diff (term old new cur-r cur-c)
  (let ((out (make-string-output-stream))
        (rows (grid-rows new))
        (cols (grid-cols new))
        (esc #\Esc))
    (format out "~C[?25l" esc)
    (when (or (null old) (/= (grid-rows old) rows) (/= (grid-cols old) cols))
      ;; Cleared to the theme's background, where the terminal does that.
      (format out "~C[~Am~C[H~C[2J" esc (normal-sgr) esc esc)
      (setf old (make-grid rows cols))
      ;; Where it does not, a blank cell would keep the terminal's own colour:
      ;; with a theme that colours the window, nothing on the screen is taken as drawn.
      (when (themed-background-p)
        (fill (grid-cells old) nil)))
    (dotimes (r rows)
      (let ((first nil) (last nil))
        (dotimes (c cols)
          (let ((i (+ (* r cols) c)))
            (unless (and (cell-equal (svref (grid-cells old) i) (svref (grid-cells new) i))
                         (= (aref (grid-attrs old) i) (aref (grid-attrs new) i)))
              (unless first (setf first c))
              (setf last c))))
        (when first
          ;; Never start in the middle of a wide character.
          (loop while (and (> first 0) (null (grid-cell new r first))) do (decf first))
          (format out "~C[~D;~DH" esc (1+ r) (1+ first))
          (let ((attr -1))
            (loop for c from first to (min (1- cols) (1+ last))
                  for i = (+ (* r cols) c)
                  for cell = (svref (grid-cells new) i)
                  for a = (aref (grid-attrs new) i)
                  do (when cell
                       (unless (= a attr)
                         (format out "~C[~Am" esc (svref *attr-sgr* a))
                         (setf attr a))
                       (if (stringp cell) (write-string cell out) (write-char cell out))))
            (format out "~C[~Am" esc (normal-sgr))))))
    (format out "~C[~D;~DH~C[?25h" esc (1+ cur-r) (1+ cur-c) esc)
    (term-write term (get-output-stream-string out))
    (term-flush term)))

(defun printable-line (line)
  "LINE with tabs expanded and control characters shown as ^X."
  (with-output-to-string (out)
    (let ((col 0))
      (loop for ch across line
            do (let ((cells (char-cells ch col)))
                 (if (eq cells :combining)
                     (write-char ch out)
                     (dolist (c cells) (when c (write-char c out)) (incf col))))))))

(defun show-long-message (ed term)
  "Show accumulated output lines with a Press ENTER prompt, vi style."
  (let* ((lines (editor-long-message ed))
         (rows (terminal-rows term))
         (cols (terminal-cols term))
         (lines (mapcar #'printable-line lines))
         (wrapped (loop for l in lines
                        append (if (<= (length l) cols)
                                   (list l)
                                   (loop for i from 0 below (length l) by cols
                                         collect (subseq l i (min (length l) (+ i cols)))))))
         (shown (last wrapped (1- rows)))
         (out (make-string-output-stream)))
    (setf (editor-long-message ed) '())
    (format out "~C[~Am~C[H~C[2J" #\Esc (normal-sgr) #\Esc #\Esc)
    (loop for l in shown for r from 1
          do (format out "~C[~D;1H~A" #\Esc r l))
    (format out "~C[~D;1H~C[~AmPress ENTER or type command to continue~C[~Am"
            #\Esc (min rows (1+ (length shown)))
            #\Esc (svref *attr-sgr* (face-index (find-face "prompt"))) #\Esc (normal-sgr))
    (term-write term (get-output-stream-string out))
    (term-flush term)
    (setf (terminal-grid term) nil)
    (let ((k (terminal-read-key term)))
      (when (eql k #\:) (push-keys ed (list k))))))

(defun redisplay (ed)
  (without-interruption (redisplay-1 ed)))

(defun show-busy (ed)
  "Say on the message line that a command is still running."
  (declare (ignore ed))
  (let ((term *terminal*))
    (when term
      (term-write term (format nil "~C[~D;1H~C[~Am~C[2KWorking... (^C to stop)"
                               #\Esc (terminal-rows term) #\Esc (normal-sgr) #\Esc))
      (term-flush term)
      ;; What is on the screen is no longer what was last drawn.
      (setf (terminal-grid term) nil))))

(defun redisplay-1 (ed)
  (let ((term *terminal*))
    (when term
      (when (editor-long-message ed)
        (show-long-message ed term))
      (when (editor-redraw-full ed)
        (setf (terminal-grid term) nil
              (editor-redraw-full ed) nil))
      (set-screen-size ed (terminal-rows term) (terminal-cols term))
      (multiple-value-bind (g r c) (render ed)
        (emit-diff term (terminal-grid term) g r c)
        (setf (terminal-grid term) g)))))
