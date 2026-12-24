(in-package #:canvas-protocol/tests)

;;; 0.9.0 (UN, cl-stack#1130): canvas-protocol#36 (KEY-CHORD-P and
;;; PARSE-SORT-STRING; KEY-CHORD and PARSE-SORT keep every 0.8.1 answer and
;;; refusal) and canvas-protocol#21 (CELL-TEXT).

(defun ch (&rest codes)
  "The string of the characters with CODES (the source stays ASCII)."
  (map 'string #'code-char codes))

;;; canvas-protocol#36: KEY-CHORD is unchanged. The keys + and space are
;;; spelled "Plus" and "Space" in a chord; the literal characters and a key
;;; above ASCII are not chords (KEY-CHORD-REFUSALS in hx-attributes-test.lisp).

(deftest-parametrize key-chord-still-refuses
    ((what thunk)
     ;; the literal characters are not chords
     ("a lone +" (lambda () (key-chord "+")))
     ("a lone space" (lambda () (key-chord " ")))
     ("Ctrl++" (lambda () (key-chord "Ctrl++")))
     ("Ctrl+ and a space" (lambda () (key-chord "Ctrl+ ")))
     ("alt++" (lambda () (key-chord "alt++")))
     ;; a key above ASCII is not a chord
     ("e acute" (lambda () (key-chord (ch #xE9))))
     ("E acute" (lambda () (key-chord (ch #xC9))))
     ("Ctrl+E acute" (lambda () (key-chord (s+ "Ctrl+" (ch #xC9)))))
     ("Cyrillic ZHE after modifiers" (lambda () (key-chord (s+ "alt+ctrl+" (ch #x416)))))
     ("a CJK ideograph" (lambda () (key-chord (s+ "meta+" (ch #x4E2D)))))
     ("two characters above ASCII" (lambda () (key-chord (ch #xE9 #xE9))))
     ("a control character above ASCII (U+0085)" (lambda () (key-chord (ch #x85))))
     ;; and the rest, as in 0.8.1
     ("empty" (lambda () (key-chord "")))
     ("no key after the modifier" (lambda () (key-chord "Ctrl+")))
     ("Shift with a digit" (lambda () (key-chord "Shift+1")))
     ("Shift with Plus" (lambda () (key-chord "Shift+Plus")))
     ("a repeated modifier" (lambda () (key-chord "Ctrl+Ctrl+a")))
     ("an unknown modifier" (lambda () (key-chord "Hyper+z")))
     ("two ASCII characters" (lambda () (key-chord "ab")))
     ("an unknown key name" (lambda () (key-chord "F13")))
     ("not a string" (lambda () (key-chord 42))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

(deftest-parametrize key-chord-0.8.1-answers
    ((expected chord)
     ("Ctrl+z" "ctrl+Z")
     ("Ctrl+Alt+Shift+Meta+a" "meta+shift+alt+control+A")
     ("ArrowUp" "arrowup")
     ("Shift+Space" "shift+space")
     ("Ctrl+Space" "ctrl+space")
     ("Space" "SPACE")
     ("Plus" "plus")
     ("Ctrl+Plus" "Ctrl+Plus")
     ("Alt+Plus" "alt+plus")
     ("?" "?")
     ("F12" "f12"))
  (ok (equal expected (key-chord chord)) (format nil "~S" chord)))

(deftest key-chord-in-hx-keys
  ;; KEYS of HX-GET / HX-POST canonicalizes through KEY-CHORD, as in 0.8.1.
  (ok (equal "Ctrl+Plus Space"
             (getf (hx-get "/x" :keys '("ctrl+plus" "space")) :data-canvas-keys)))
  (ok (signals (setf *un-sink* (hx-get "/x" :keys '("Ctrl++"))) 'canvas-error))
  (ok (signals (setf *un-sink* (hx-post "/x" :keys " ")) 'canvas-error)))

;;; canvas-protocol#36: KEY-CHORD-P, the addition. The canonical chord where
;;; KEY-CHORD answers, NIL where KEY-CHORD would signal; it never signals.

(deftest-parametrize key-chord-p-answers
    ((expected chord)
     ("Ctrl+z" "ctrl+Z")
     ("Ctrl+Alt+Shift+Meta+a" "meta+shift+alt+control+A")
     ("ArrowUp" "arrowup")
     ("Shift+Space" "shift+space")
     ("Ctrl+Space" "ctrl+space")
     ("Plus" "plus")
     ("Ctrl+Plus" "Ctrl+Plus")
     ("?" "?")
     ("F12" "f12")
     ("a" "A"))
  (ok (equal expected (key-chord-p chord)) (format nil "~S" chord))
  (ok (equal (key-chord chord) (key-chord-p chord)) "exactly KEY-CHORD's answer"))

(deftest-parametrize key-chord-p-nil
    ((what object)
     ;; NIL where KEY-CHORD would signal
     ("a lone +" "+")
     ("a lone space" " ")
     ("Ctrl++" "Ctrl++")
     ("Ctrl+ and a space" "Ctrl+ ")
     ("e acute" (ch #xE9))
     ("Ctrl+E acute" (s+ "Ctrl+" (ch #xC9)))
     ("a control character (U+0085)" (ch #x85))
     ("empty" "")
     ("no key after the modifier" "Ctrl+")
     ("Shift with a digit" "Shift+1")
     ("Shift with Plus" "Shift+Plus")
     ("a repeated modifier" "Ctrl+Ctrl+a")
     ("an unknown modifier" "Hyper+z")
     ("two characters" "ab")
     ("an unknown key name" "F13")
     ("a newline in the string" (format nil "a~%"))
     ;; a non-string too
     ("a number" 42)
     ("NIL" nil)
     ("a keyword" :ctrl)
     ("a symbol" 'z)
     ("a list of chords" '("Ctrl+a"))
     ("a character" #\a))
  ;; it never signals: the call is kept (*UN-SINK*) and no error leaves it
  (ok (not (signals (setf *un-sink* (key-chord-p object)) 'error)) what)
  (ok (null (key-chord-p object)) what))

;;; canvas-protocol#36: PARSE-SORT-STRING, and PARSE-SORT as it was

(deftest parse-sort-string-values
  (multiple-value-bind (name descending) (parse-sort-string "name")
    (ok (equal "name" name))
    (ok (not descending)))
  (multiple-value-bind (name descending) (parse-sort-string "-name")
    (ok (equal "name" name))
    (ok descending))
  ;; no column list: any name parses, known or not
  (multiple-value-bind (name descending) (parse-sort-string "-no.such_column")
    (ok (equal "no.such_column" name))
    (ok descending)))

(deftest-parametrize parse-sort-string-nil
    ((what sort)
     ("NIL" nil)
     ("the empty string" "")
     ("a lone -" "-")
     ("a number" 42)
     ("a symbol" :name)
     ("a list" '("name")))
  (ok (null (parse-sort-string sort)) what))

(deftest parse-sort-keeps-its-answers
  (let ((columns (cols)))
    (multiple-value-bind (column descending) (parse-sort "-age" columns)
      (ok (eq (second columns) column))
      (ok (eq t descending)))
    (multiple-value-bind (column descending) (parse-sort "name" columns)
      (ok (eq (first columns) column))
      (ok (null descending)))
    (ok (null (parse-sort "nope" columns)))
    (ok (null (parse-sort "-" columns)))
    (ok (null (parse-sort "" columns)))
    (ok (null (parse-sort nil columns)))
    (ok (null (parse-sort 42 columns)))
    ;; a column that is not sortable is still no sort
    (ok (null (parse-sort "name" (list (column "Name" :name :name "name")))))))

;;; canvas-protocol#21: CELL-TEXT, the text TABLE shows in a cell

(deftest cell-text-default-format
  ;; the default format: NIL -> "", a string as is, anything else PRINC-TO-STRING
  (let ((row '(:name "Bo" :age 30 :tag :new :score 2.5 :note nil)))
    (ok (equal "Bo" (cell-text row (column "Name" :name))))
    (ok (equal "30" (cell-text row (column "Age" :age))))
    (ok (equal "NEW" (cell-text row (column "Tag" :tag))))
    (ok (equal "2.5" (cell-text row (column "Score" :score))))
    (ok (equal "" (cell-text row (column "Note" :note))))
    (ok (equal "" (cell-text row (column "Missing" :missing))))
    ;; the text, not HTML: nothing is escaped
    (ok (equal "<i>Cy</i>" (cell-text '(:name "<i>Cy</i>") (column "Name" :name))))))

(deftest cell-text-accessor-and-format
  (let ((row '(:name "Bo" :age 30)))
    ;; an accessor function of the row
    (ok (equal "BO" (cell-text row (column "Name" (lambda (r) (string-upcase (getf r :name)))))))
    ;; the accessor's value goes through the column's format
    (ok (equal "30 y" (cell-text row (column "Age" :age
                                             :format (lambda (v) (format nil "~D y" v))))))
    (ok (equal "-" (cell-text row (column "Note" :note
                                          :format (lambda (v) (or v "-"))))))
    ;; name, sortable and align do not change the text
    (ok (equal "30" (cell-text row (column "Age" :age :name "age" :sortable t :align :end))))
    (ok (stringp (cell-text row (column "Age" :age))))))

(deftest cell-text-is-what-table-shows
  ;; every cell of the support rows: the <td> of TABLE holds the escaped CELL-TEXT
  (let ((columns (cols)))
    (ok (equal '(("Bo" "30") ("Al" "25") ("<i>Cy</i>" "41"))
               (loop for row in *rows*
                     collect (loop for column in columns collect (cell-text row column)))))
    (ok (contains "<td>Bo</td><td data-align=\"end\">30</td>" (html (table *rows* columns))))))
