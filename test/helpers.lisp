;;;; test/helpers.lisp — the scaffolding the rest of the suite is written on.
;;;;
;;;; The editor is driven exactly as the event loop drives it -- one key at a
;;;; time through FEED-KEY -- and inspected as plain data.  No terminal is
;;;; involved anywhere in this suite except the key-decoder tests, and those
;;;; feed the decoder a list of bytes.

(in-package #:lvi/test)

(defun make-ed (lines &key (rows 24) (cols 80) filename)
  "Return an editor over LINES, a list of strings, or a single string.

ROWS and COLS default to a classic terminal.  The cursor starts at the top
left, already clamped and scrolled, exactly as EDITOR-FOR-FILE would leave it."
  (let* ((lines (if (listp lines) lines (list lines)))
         (editor (make-editor :buffer (lvi::buffer-from-lines lines
                                                              :filename filename)
                              :rows rows
                              :cols cols)))
    (clamp-cursor editor)
    (ensure-visible editor)
    editor))

(defun at (editor line col)
  "Place EDITOR's cursor at LINE, COL -- including the sticky column -- and
return the editor, so that a test can chain straight into FEED-KEYS."
  (setf (editor-line editor) line
        (editor-col editor) col
        (editor-goal-col editor) col)
  (clamp-cursor editor)
  (ensure-visible editor)
  editor)

(defun text-of (editor)
  "Return EDITOR's buffer as a list of line strings."
  (coerce (buffer-lines (editor-buffer editor)) 'list))

(defun cursor-of (editor)
  "Return EDITOR's cursor as the list (LINE COL)."
  (list (editor-line editor) (editor-col editor)))

(defun screen-of (editor)
  "Return EDITOR's rendered screen as a list of strings."
  (coerce (render editor) 'list))

(defun text-rows-of (editor)
  "Return EDITOR's rendered screen without the status line."
  (butlast (screen-of editor)))

(defmacro with-temp-file ((path &optional contents) &body body)
  "Run BODY with PATH bound to a temporary file that is deleted afterwards.

When CONTENTS is supplied the file is created holding it; otherwise PATH names
a file that does not exist yet, which is what the new-file tests need."
  (let ((text (gensym "TEXT")))
    `(let ((,text ,contents))
       (uiop:with-temporary-file (:pathname ,path :keep nil)
         (if ,text
             (with-open-file (out ,path :direction :output
                                        :if-exists :supersede
                                        :external-format :utf-8)
               (write-string ,text out))
             ;; No contents means "a name that nothing exists at yet", which is
             ;; what the [New File] and :w-creates-the-file tests need.
             (uiop:delete-file-if-exists ,path))
         ,@body))))

(defun file-contents (path)
  "Return the contents of PATH as a string."
  (uiop:read-file-string path :external-format :utf-8))

;;; --- Byte sources for the key decoder --------------------------------------

(defun byte-source (&rest items)
  "Return a byte source yielding ITEMS in order, then :EOF.

Each item is an integer byte, a character (encoded as its code, ASCII only), a
string (each character in turn), or the keyword :TIMEOUT, which stands for the
terminal having nothing more to say -- the thing a real source reports when an
escape-sequence timeout expires."
  (let ((queue (loop for item in items
                     append (etypecase item
                              (integer (list item))
                              (character (list (char-code item)))
                              (keyword (list item))
                              (string (map 'list #'char-code item))))))
    (lambda (timeout-ms)
      (declare (ignore timeout-ms))
      (if queue (pop queue) :eof))))

(defun decode-keys (&rest items)
  "Decode ITEMS -- see BYTE-SOURCE -- into the list of keys they produce.

Stops at :EOF, which is not included in the result."
  (let ((source (apply #'byte-source items)))
    (loop for key = (read-key source)
          until (eq key :eof)
          collect key)))
