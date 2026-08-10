;;;; src/render.lisp — turning the editor into a screenful of strings.
;;;;
;;;; RENDER is a pure function: it reads the editor, allocates a fresh vector of
;;;; strings, and mutates nothing.  Scrolling has already happened by the time
;;;; it runs -- ENSURE-VISIBLE owns TOP-LINE -- so the screen a test sees is the
;;;; screen the terminal would show, and the whole display can be checked with
;;;; STRING=.

(in-package #:lvi)

(defconstant +tab-width+ 8
  "Columns between tab stops.  Tabs are expanded here rather than being written
through to the terminal, because a raw tab makes the terminal's idea of the
cursor column disagree with ours.")

;;; --- Tab expansion ---------------------------------------------------------

(defun expand-tabs (text &optional (tab-width +tab-width+))
  "Return TEXT with each tab replaced by spaces up to the next tab stop."
  (if (null (find #\Tab text))
      text
      (with-output-to-string (out)
        (let ((column 0))
          (loop for ch across text
                do (cond ((char= ch #\Tab)
                          (let ((spaces (- tab-width (mod column tab-width))))
                            (dotimes (i spaces) (write-char #\Space out))
                            (incf column spaces)))
                         (t (write-char ch out)
                            (incf column))))))))

(defun display-column (text col &optional (tab-width +tab-width+))
  "Return the screen column that buffer column COL of TEXT appears at.

Only differs from COL when the line contains tabs before it, but when it does,
getting this wrong puts the cursor visibly in the wrong place."
  (let ((column 0))
    (loop for i below (min col (length text))
          do (if (char= (char text i) #\Tab)
                 (incf column (- tab-width (mod column tab-width)))
                 (incf column)))
    column))

(defun fit (text width)
  "Return TEXT truncated to WIDTH columns.

Long lines are cut off rather than wrapped, which is what vi does and what
keeps one buffer line equal to one screen row."
  (if (> (length text) width)
      (subseq text 0 (max 0 width))
      text))

;;; --- The status line -------------------------------------------------------

(defun status-line (editor)
  "Return the bottom row of the screen.

While the ex line is being typed it shows the prompt; a pending message -- an
error, or the report from a write -- displaces everything; otherwise it is the
filename and state on the left and the cursor position on the right."
  (let ((cols (editor-cols editor))
        (buffer (editor-buffer editor)))
    (cond
      ((eq (editor-mode editor) :ex)
       (fit (concatenate 'string ":" (editor-ex-line editor)) cols))
      ((editor-message editor)
       (fit (editor-message editor) cols))
      (t
       (let* ((name (or (buffer-filename buffer) "[No Name]"))
              (flag (cond ((buffer-new-file-p buffer) " [New File]")
                          ((buffer-modifiedp buffer) " [Modified]")
                          (t "")))
              (left (concatenate 'string name flag))
              (right (format nil "~D,~D"
                             (1+ (editor-line editor))
                             (1+ (editor-col editor))))
              (gap (- cols (length left) (length right))))
         (if (plusp gap)
             (concatenate 'string left (make-string gap :initial-element #\Space)
                          right)
             ;; Too narrow to show both: the position matters less than knowing
             ;; which file you are in.
             (fit left cols)))))))

;;; --- The screen ------------------------------------------------------------

(defun render (editor)
  "Return (values ROWS CURSOR-ROW CURSOR-COL) for EDITOR.

ROWS is a fresh simple vector of exactly (EDITOR-ROWS EDITOR) strings: the
visible buffer lines, then \"~\" for every row past the end of the buffer, then
the status line.  CURSOR-ROW and CURSOR-COL are screen coordinates, zero-based,
so the caller can place the hardware cursor and a test can check that scrolling
put it where it belongs."
  (let* ((rows (editor-rows editor))
         (cols (editor-cols editor))
         (text-rows (editor-text-rows editor))
         (top (editor-top-line editor))
         (buffer (editor-buffer editor))
         (count (buffer-line-count buffer))
         (screen (make-array rows :initial-element "")))
    (dotimes (i text-rows)
      (let ((line (+ top i)))
        (setf (aref screen i)
              (if (< line count)
                  (fit (expand-tabs (buffer-line buffer line)) cols)
                  "~"))))
    (setf (aref screen (1- rows)) (status-line editor))
    (if (eq (editor-mode editor) :ex)
        ;; The cursor sits after the text typed at the ":" prompt.
        (values screen
                (1- rows)
                (min (1+ (length (editor-ex-line editor))) (max 0 (1- cols))))
        (values screen
                (max 0 (min (- (editor-line editor) top) (1- text-rows)))
                (min (display-column (editor-current-line editor)
                                     (editor-col editor))
                     (max 0 (1- cols)))))))
