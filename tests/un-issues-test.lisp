(in-package #:canvas-protocol/tests)

;;; 0.9.0 (UN, cl-stack#1130): canvas-protocol#36 (KEY-CHORD for "+" and " ",
;;; keys above ASCII, KEY-CHORD-P, PARSE-SORT-STRING) and canvas-protocol#21
;;; (CELL-TEXT).

(defun ch (&rest codes)
  "The string of the characters with CODES (the source stays ASCII)."
  (map 'string #'code-char codes))

;;; canvas-protocol#36: KEY-CHORD

(deftest-parametrize key-chord-plus-and-space
    ((expected chord)
     ("Plus" "+")
     ("Space" " ")
     ("Ctrl+Plus" "Ctrl++")
     ("Ctrl+Space" "ctrl+ ")
     ("Alt+Plus" "alt++")
     ("Ctrl+Alt+Plus" "alt+ctrl++")
     ("Ctrl+Alt+Space" "Alt+Control+ ")
     ("Meta+Space" "meta+ "))
  (ok (equal expected (key-chord chord)) (format nil "~S" chord)))

(deftest-parametrize key-chord-above-ascii
    ((expected chord)
     ;; one graphic character above ASCII is a key as itself, in lower case where it has one
     ((ch #xE9) (ch #xE9))                             ; e acute
     ((ch #xE9) (ch #xC9))                             ; E acute -> e acute
     ((s+ "Ctrl+" (ch #xE9)) (s+ "Ctrl+" (ch #xC9)))
     ((s+ "Ctrl+Alt+" (ch #x436)) (s+ "alt+ctrl+" (ch #x416))) ; Cyrillic ZHE -> zhe
     ((ch #xDF) (ch #xDF))                             ; sharp s: already lower case
     ((s+ "Meta+" (ch #x4E2D)) (s+ "meta+" (ch #x4E2D)))) ; a CJK ideograph has no case
  (ok (equal expected (key-chord chord)) (format nil "~S" chord)))

(deftest-parametrize key-chord-still-refuses
    ((what thunk)
     ("empty" (lambda () (key-chord "")))
     ("no key after the modifier" (lambda () (key-chord "Ctrl+")))
     ("two characters above ASCII" (lambda () (key-chord (ch #xE9 #xE9))))
     ("a control character above ASCII (U+0085)" (lambda () (key-chord (ch #x85))))
     ("a control character after a modifier" (lambda () (key-chord (s+ "Ctrl+" (ch #x85)))))
     ("Shift with a digit" (lambda () (key-chord "Shift+1")))
     ("a repeated modifier" (lambda () (key-chord "Ctrl+Ctrl+a")))
     ("an unknown modifier before +" (lambda () (key-chord "Hyper++")))
     ("two ASCII characters" (lambda () (key-chord "ab")))
     ("not a string" (lambda () (key-chord 42))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

(deftest-parametrize key-chord-0.8.1-answers
    ((expected chord)
     ("Ctrl+z" "ctrl+Z")
     ("Ctrl+Alt+Shift+Meta+a" "meta+shift+alt+control+A")
     ("ArrowUp" "arrowup")
     ("Shift+Space" "shift+space")
     ("Plus" "plus")
     ("Ctrl+Plus" "Ctrl+Plus")
     ("?" "?")
     ("F12" "f12"))
  (ok (equal expected (key-chord chord)) (format nil "~S" chord)))

(deftest key-chord-in-hx-keys
  ;; KEYS of HX-GET / HX-POST canonicalizes through KEY-CHORD, so the new spellings work there.
  (ok (equal "Ctrl+Plus Space"
             (getf (hx-get "/x" :keys '("Ctrl++" " ")) :data-canvas-keys)))
  (ok (equal "Plus" (getf (hx-post "/x" :keys "+") :data-canvas-keys))))

;;; canvas-protocol#36: KEY-CHORD-P never signals

(deftest-parametrize key-chord-p-answers
    ((expected object)
     ("Ctrl+z" "ctrl+Z")
     ("ArrowUp" "arrowup")
     ("Plus" "+")
     ("Ctrl+Space" "Ctrl+ ")
     ((s+ "Ctrl+" (ch #xE9)) (s+ "Ctrl+" (ch #xC9)))
     ;; NIL where KEY-CHORD would signal
     (nil "")
     (nil "Ctrl+")
     (nil "Shift+1")
     (nil "Ctrl+Ctrl+a")
     (nil "ab")
     (nil (ch #x85))
     (nil 42)
     (nil nil)
     (nil :ctrl)
     (nil '("Ctrl+a")))
  (ok (equal expected (key-chord-p object)) (format nil "~S" object)))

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
