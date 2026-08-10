;;;; test/render-tests.lisp
;;;;
;;;; RENDER is pure, so the whole display -- scrolling, the tilde filler,
;;;; truncation, the status line in every mode -- can be checked with STRING=.

(in-package #:lvi/test)

(in-suite rendering)

(defun cursor-on-screen (editor)
  "Return the rendered cursor position as the list (ROW COL)."
  (multiple-value-bind (screen row col) (render editor)
    (declare (ignore screen))
    (list row col)))

;;; --- Shape -----------------------------------------------------------------

(test render-returns-exactly-as-many-rows-as-the-window-has
  (is (= 24 (length (screen-of (make-ed '("a"))))))
  (is (= 5 (length (screen-of (make-ed '("a") :rows 5)))))
  (is (= 2 (length (screen-of (make-ed '("a") :rows 2))))))

(test the-last-row-is-the-status-line
  (let ((e (make-ed '("hello") :rows 3 :cols 20 :filename "notes.txt")))
    (is (search "notes.txt" (car (last (screen-of e)))))))

(test buffer-lines-appear-in-order-from-the-top
  (let ((e (make-ed '("one" "two" "three") :rows 5)))
    (is (equal '("one" "two" "three" "~") (text-rows-of e)))))

(test rows-past-the-end-of-the-buffer-are-tildes
  (let ((e (make-ed '("only") :rows 4)))
    (is (equal '("only" "~" "~") (text-rows-of e)))))

(test an-empty-buffer-renders-one-blank-row-then-tildes
  (let ((e (make-ed '("") :rows 4)))
    (is (equal '("" "~" "~") (text-rows-of e)))))

(test long-lines-are-truncated-to-the-window-width
  (let ((e (make-ed '("abcdefghijklmnop") :rows 3 :cols 8)))
    (is (string= "abcdefgh" (first (text-rows-of e))))))

(test a-line-exactly-as-wide-as-the-window-is-not-truncated
  (let ((e (make-ed '("12345678") :rows 3 :cols 8)))
    (is (string= "12345678" (first (text-rows-of e))))))

;;; --- Tabs ------------------------------------------------------------------

(test tabs-are-expanded-to-the-next-tab-stop
  (is (string= "        x" (lvi::expand-tabs (format nil "~Ax" #\Tab))))
  (is (string= "a       b" (lvi::expand-tabs (format nil "a~Ab" #\Tab))))
  (is (string= "no tabs here" (lvi::expand-tabs "no tabs here"))))

(test a-rendered-line-shows-tabs-as-spaces
  (let ((e (make-ed (list (format nil "a~Ab" #\Tab)) :rows 3 :cols 20)))
    (is (string= "a       b" (first (text-rows-of e))))))

(test the-cursor-column-accounts-for-expanded-tabs
  (let ((e (at (make-ed (list (format nil "a~Ab" #\Tab)) :rows 3 :cols 20) 0 2)))
    (is (equal '(0 8) (cursor-on-screen e)))))

(test display-column-maps-buffer-columns-through-tabs
  (let ((text (format nil "a~Ab" #\Tab)))
    (is (= 0 (lvi::display-column text 0)))
    (is (= 1 (lvi::display-column text 1)))
    (is (= 8 (lvi::display-column text 2)))))

;;; --- Scrolling -------------------------------------------------------------

(defun numbered-lines (n)
  "Return N lines named line1, line2, ..."
  (loop for i from 1 to n collect (format nil "line~D" i)))

(test a-buffer-shorter-than-the-window-never-scrolls
  (let ((e (make-ed (numbered-lines 3) :rows 10)))
    (feed-keys e "G")
    (is (= 0 (editor-top-line e)))
    (is (equal '(2 0) (cursor-on-screen e)))))

(test moving-below-the-window-scrolls-down-by-one
  (let ((e (make-ed (numbered-lines 20) :rows 5)))    ; four text rows
    (feed-keys e "jjj")
    (is (= 0 (editor-top-line e)))
    (is (equal '(3 0) (cursor-on-screen e)))
    (feed-keys e "j")
    (is (= 1 (editor-top-line e)))
    (is (equal '(3 0) (cursor-on-screen e)))
    (is (string= "line2" (first (text-rows-of e))))))

(test the-cursor-stays-on-the-last-text-row-while-scrolling
  (let ((e (make-ed (numbered-lines 20) :rows 5)))
    (dotimes (i 10) (feed-keys e "j"))
    (is (equal '(3 0) (cursor-on-screen e)))
    (is (string= "line11" (car (last (text-rows-of e)))))))

(test moving-above-the-window-scrolls-up
  (let ((e (make-ed (numbered-lines 20) :rows 5)))
    (feed-keys e "G")
    (is (= 16 (editor-top-line e)))
    (dotimes (i 19) (feed-keys e "k"))
    (is (= 0 (editor-top-line e)))
    (is (equal '(0 0) (cursor-on-screen e)))))

(test capital-g-puts-the-last-line-on-the-bottom-text-row
  (let ((e (make-ed (numbered-lines 20) :rows 5)))
    (feed-keys e "G")
    (is (equal '(3 0) (cursor-on-screen e)))
    (is (string= "line20" (car (last (text-rows-of e)))))
    (is (equal '("line17" "line18" "line19" "line20") (text-rows-of e)))))

(test gg-scrolls-back-to-the-top
  (let ((e (make-ed (numbered-lines 20) :rows 5)))
    (feed-keys e "G" "gg")
    (is (= 0 (editor-top-line e)))
    (is (string= "line1" (first (text-rows-of e))))))

(test deleting-lines-below-the-viewport-keeps-the-screen-full
  (let ((e (make-ed (numbered-lines 20) :rows 5)))
    (feed-keys e "G")
    (dotimes (i 18) (feed-keys e "dd"))
    (is (= 2 (buffer-line-count (editor-buffer e))))
    (is (= 0 (editor-top-line e)))
    (is (equal '("line1" "line2" "~" "~") (text-rows-of e)))))

(test a-one-row-window-still-renders-one-text-row
  (let ((e (make-ed '("text") :rows 2 :cols 10)))
    (is (= 2 (length (screen-of e))))
    (is (equal '("text") (text-rows-of e)))))

;;; --- The status line -------------------------------------------------------

(defun padded-status (left right width)
  "Return LEFT and RIGHT pushed to opposite ends of a WIDTH-column line."
  (concatenate 'string left
               (make-string (- width (length left) (length right))
                            :initial-element #\Space)
               right))

(test the-status-line-shows-the-filename-and-position
  (let ((e (make-ed '("hello" "world") :rows 3 :cols 30 :filename "notes.txt")))
    (is (string= (padded-status "notes.txt" "1,1" 30) (car (last (screen-of e)))))
    (is (= 30 (length (car (last (screen-of e))))))
    (feed-keys e "jl")
    (is (string= (padded-status "notes.txt" "2,2" 30) (car (last (screen-of e)))))))

(test an-unnamed-buffer-shows-no-name
  (let ((e (make-ed '("x") :rows 3 :cols 20)))
    (is (search "[No Name]" (car (last (screen-of e)))))))

(test a-modified-buffer-is-flagged
  (let ((e (make-ed '("abc") :rows 3 :cols 40 :filename "f.txt")))
    (is-false (search "[Modified]" (car (last (screen-of e)))))
    (feed-keys e "x")
    (is (search "[Modified]" (car (last (screen-of e)))))))

(test a-new-file-is-flagged
  (let ((e (make-editor :buffer (make-empty-buffer :filename "new.txt"
                                                   :new-file-p t)
                        :rows 3 :cols 40)))
    (is (search "[New File]" (car (last (screen-of e)))))))

(test the-status-line-shows-the-ex-prompt-while-it-is-typed
  (let ((e (make-ed '("abc") :rows 3 :cols 20 :filename "f.txt")))
    (feed-keys e ":" "wq")
    (is (string= ":wq" (car (last (screen-of e)))))
    (is (equal '(2 3) (cursor-on-screen e)))))

(test the-status-line-shows-a-pending-message
  (let ((e (make-ed '("abc") :rows 3 :cols 40 :filename "f.txt")))
    (feed-keys e ":" "bogus" :return)
    (is (string= "E492: Not an editor command: bogus"
                 (car (last (screen-of e)))))))

(test a-status-line-too-wide-for-the-window-is-truncated-not-wrapped
  (let ((e (make-ed '("x") :rows 3 :cols 6 :filename "a-very-long-filename.txt")))
    (is (= 6 (length (car (last (screen-of e))))))
    (is (string= "a-very" (car (last (screen-of e)))))))

(test the-position-indicator-is-one-based
  (let ((e (at (make-ed '("one" "two" "three") :rows 6 :cols 30 :filename "f") 2 4)))
    (is (search "3,5" (car (last (screen-of e)))))))

;;; --- The cursor ------------------------------------------------------------

(test the-cursor-is-reported-in-screen-coordinates
  (let ((e (at (make-ed '("one" "two" "three") :rows 6 :cols 30) 2 3)))
    (is (equal '(2 3) (cursor-on-screen e)))))

(test the-cursor-never-reports-a-column-off-the-right-edge
  (let ((e (at (make-ed '("abcdefghijklmnop") :rows 3 :cols 8) 0 15)))
    (is (equal '(0 7) (cursor-on-screen e)))))
