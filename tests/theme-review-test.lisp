(in-package #:canvas-protocol/tests)

;;; 0.11.0 (canvas-protocol#49): what the independent review of the theme API found.
;;; The contract's own tests are in theme-data-test.lisp.

(defvar *review-sink* nil
  "Keeps a call's value alive so the compiler cannot drop the call.")

(defun %one-token (kind value)
  "A theme of the one token :X."
  (make-theme :tokens (list (make-theme-token :x kind value))))

(defun %css-of (kind value)
  (theme-css-value (%one-token kind value) :x))

;;; 1. The checksum describes the bytes that are served

(deftest theme-review-checksum
  (let ((recorded (cdr (assoc "canvas.css" (recorded-sums) :test #'string=))))
    (testing "a derived theme has its own checksum"
      (let ((*canvas-theme* (derive-theme *default-theme*
                                          :tokens (list (make-theme-token
                                                         :accent :color (parse-theme-color "#ff0000"))))))
        (ok (string= (sha256-hex (asset-bytes "canvas.css")) (asset-sha256 "canvas.css")))
        (ok (string/= recorded (asset-sha256 "canvas.css")))
        (ok (string= (asset-sha256 "canvas.css") (getf (asset-info "canvas.css") :sha256)))
        (ok (string= (cdr (assoc "htmx.min.js" (recorded-sums) :test #'string=))
                     (asset-sha256 "htmx.min.js"))
            "another asset keeps the recorded sum")))
    (testing "any theme with a THEME-STYLESHEET method"
      (let ((*canvas-theme* :test-theme))
        (ok (string= (sha256-hex (theme-stylesheet :test-theme)) (asset-sha256 "canvas.css")))))
    (testing "the default sheet has the recorded one"
      (ok (string= recorded (asset-sha256 "canvas.css")))
      (ok (string= recorded (getf (asset-info "canvas.css") :sha256)))
      (let ((*canvas-theme* *default-theme*))
        (ok (string= recorded (asset-sha256 "canvas.css")))))))

;;; 2. A theme is immutable

(defun %mutable-probe ()
  "A theme with a value of each list kind, states, a mask and facts."
  (make-theme :tokens (list (make-theme-token :pad :insets (list 1 2 3 4))
                            (make-theme-token :font :font-family (list (copy-seq "Alpha") (copy-seq "Beta")))
                            (make-theme-token :shadow :shadow
                                              (list (make-theme-shadow 1 2 3 (make-theme-color 0 0 0))))
                            (make-theme-token :other :length 5))
              :states (list :normal :hover :disabled)
              :masks (list (list :disabled :hover))
              :styles (list (list :c :base :normal :padding :pad)
                            (list :c :base :hover :padding :other))))

(deftest theme-review-constructor-copies
  (let* ((insets (list 1 2 3 4))
         (dark (list 5 5 5 5))
         (family (copy-seq "Alpha"))
         (font (list family "Beta"))
         (layers (list (make-theme-shadow 1 2 3 (make-theme-color 0 0 0))))
         (th (make-theme :tokens (list (make-theme-token :pad :insets insets dark)
                                       (make-theme-token :font :font-family font)
                                       (make-theme-token :shadow :shadow layers)))))
    (setf (first insets) 9
          (first dark) 9
          (second font) "Gamma"
          (char family 0) #\Z
          (first layers) (make-theme-shadow 9 9 9 (make-theme-color 9 9 9)))
    (ok (string= "1px 2px 3px 4px" (theme-css-value th :pad)))
    (ok (string= "5px" (theme-css-value th :pad :scheme :dark)))
    (ok (string= "Alpha, Beta" (theme-css-value th :font)))
    (ok (string= "1px 2px 3px #000000" (theme-css-value th :shadow)))))

(defun %spoil (value)
  "Change the list VALUE, and its first element when that is a string."
  (when (stringp (first value))
    (setf (char (first value) 0) #\Z))
  (setf (first value) (second value)
        (cdr value) nil))

(deftest theme-review-values-are-fresh
  (dolist (name '(:pad :font :shadow))
    (let* ((th (%mutable-probe))
           (css (theme-token-css th)))
      (dolist (scheme '(:light :dark))
        (%spoil (theme-value th name :scheme scheme))
        (ok (string= css (ignore-errors (theme-token-css th))) (format nil "THEME-VALUE ~S ~S" name scheme)))))
  (dolist (name '(:pad :font :shadow))
    (let* ((th (%mutable-probe))
           (css (theme-token-css th)))
      (%spoil (theme-token-light (find-theme-token th name)))
      (%spoil (theme-token-dark (find-theme-token th name)))
      (ok (string= css (ignore-errors (theme-token-css th))) (format nil "the token readers, ~S" name))))
  (testing "the document shares no string with the theme"
    (let* ((th (%mutable-probe))
           (json (theme-json th))
           (tokens (cdr (assoc "tokens" (theme-document th) :test #'string=)))
           (family (elt (cdr (assoc "light" (elt tokens 1) :test #'string=)) 0)))
      (setf (char family 0) #\Q)
      (ok (string= json (theme-json th)))))
  (testing "the default theme and one derived from it"
    (ok (not (eq (theme-value *default-theme* :font)
                 (theme-value (derive-theme *default-theme*) :font))))
    (ok (not (eq (theme-value *default-theme* :pad-card) (theme-value *default-theme* :pad-card))))))

(deftest theme-review-readers-are-fresh
  (let ((hovered '(:padding :other)))
    (let ((th (%mutable-probe)))
      (ok (equal hovered (component-style th :c :states '(:hover))))
      (setf (fifth (second (theme-styles th))) :pad)
      (ok (equal hovered (component-style th :c :states '(:hover))) "the program did not change")
      (setf (first (theme-styles th)) nil)
      (ok (equal '((:c :base :normal :padding :pad) (:c :base :hover :padding :other)) (theme-styles th))))
    (let ((th (%mutable-probe)))
      (setf (cdr (theme-states th)) (list :bogus))
      (ok (equal '(:normal :hover :disabled) (theme-states th)))
      (ok (signals (setf *review-sink* (component-style th :c :states '(:bogus))) 'canvas-theme-error)))
    (let ((th (%mutable-probe)))
      (setf (second (first (theme-masks th))) :normal
            (first (theme-components th)) :bogus
            (first (theme-tokens th)) nil)
      (ok (equal '((:disabled :hover)) (theme-masks th)))
      (ok (equal '(:c) (theme-components th)))
      (ok (typep (first (theme-tokens th)) 'theme-token)))))

;;; 3. Values that would give broken CSS

(defun %non-finite-floats ()
  "Infinities and NaNs; the standard has no portable way to make one."
  #+sbcl
  (let ((infinities (list sb-ext:double-float-positive-infinity sb-ext:double-float-negative-infinity
                          sb-ext:single-float-positive-infinity sb-ext:single-float-negative-infinity)))
    (sb-int:with-float-traps-masked (:invalid)
      (append infinities (mapcar #'- infinities infinities))))
  #-sbcl '())

(deftest theme-review-non-finite
  (loop for value in (%non-finite-floats)
        for black = (make-theme-color 0 0 0)
        for index from 0
        do (testing (format nil "non-finite float ~D" index)
             (dolist (kind '(:length :number :duration :em :weight))
               (ok (signals (setf *review-sink* (make-theme-token :x kind value)) 'type-error)
                   (string kind)))
             (ok (signals (setf *review-sink* (make-theme-token :x :length 1 value)) 'type-error) "dark")
             (ok (signals (setf *review-sink* (make-theme-token :x :insets (list 1 2 value 4))) 'type-error))
             (ok (signals (setf *review-sink* (make-theme-color 0 0 0 value)) 'type-error))
             (ok (signals (setf *review-sink* (make-theme-shadow value 0 0 black)) 'type-error))
             (ok (signals (setf *review-sink* (make-theme-shadow 0 value 0 black)) 'type-error))
             (ok (signals (setf *review-sink* (make-theme-shadow 0 0 value black)) 'type-error)))))

(deftest-parametrize theme-review-family
    ((name expected)
     ("-apple-system" "-apple-system")
     ("system-ui" "system-ui")
     ("Roboto" "Roboto")
     ("a3" "a3")
     ("3d" "\"3d\"")
     ("-" "\"-\"")
     ("--x" "\"--x\"")
     ("-3d" "\"-3d\""))
  (ok (string= expected (%css-of :font-family (list name)))))

;;; 4. The name of a token

(deftest theme-review-token-name
  (dolist (name (list :|a b| :|| :|bg| :|Bg| :|3D| :|-X| :|A_B| :|A}B| (intern (string (code-char 201)) :keyword)))
    (ok (signals (setf *review-sink* (make-theme-token name :length 1)) 'type-error)
        (format nil "~S" name)))
  (dolist (name '(:bg :h1 :pad-button :a- :x))
    (ok (eq name (theme-token-name (make-theme-token name :length 1))) (format nil "~S" name)))
  (testing "in a document it is a CANVAS-THEME-ERROR"
    (let ((json (theme-json (make-theme :tokens (list (make-theme-token :zz :length 1))))))
      (dolist (name '("3d" "-" "-x"))
        (ok (signals (setf *review-sink*
                           (parse-theme-json (%replace-all json "\"zz\"" (format nil "~S" name))))
                'canvas-theme-error)
            name)))))

;;; 5. Number text

(deftest-parametrize theme-review-number-text
    ((number expected)
     (1/3 "0.333333")
     (2/3 "0.666667")
     (-2/3 "-0.666667")
     (4/3 "1.333333")
     (1/30 "0.033333")
     (29999999/30000000 "1")
     (1/30000000 "0")
     (-1/30000000 "0")
     (9/20 "0.45")
     (1/1024 "0.0009765625")
     (1/100000000000000000000 "0.00000000000000000001")
     (1/1000000000000000000000 "0")
     (0.1 "0.1")
     (0.1d0 "0.1")
     (1.5f0 "1.5")
     (-0.0 "0")
     (1d-10 "0.0000000001")
     (1d11 "100000000000")
     (0.3333333333333333d0 "0.333333")
     (1000000000000 "1000000000000")
     (-1000000000000 "-1000000000000"))
  (ok (string= expected (%css-of :number number)))
  (testing "JSON carries the same number, and the text is stable"
    (let* ((json (theme-json (%one-token :number number)))
           (back (parse-theme-json json))
           (light (gethash "light" (elt (gethash "tokens" (stack-json:decode json)) 0))))
      (ok (string= expected (theme-css-value back :x)))
      (ok (string= json (theme-json back)))
      (ok (eq (null (find #\. expected)) (integerp light)) "an integer when integral"))))

(deftest theme-review-number-more-digits-than-a-double
  (let ((json (theme-json (%one-token :number 1234567890123456789/10000000000000000000))))
    (ok (string= "0.1234567890123456789" (%css-of :number 1234567890123456789/10000000000000000000)))
    (ok (string= json (theme-json (parse-theme-json json))))))

(deftest theme-review-rounded-number
  (ok (contains "\"light\":0.333333," (theme-json (%one-token :number 1/3)))))

(deftest theme-review-magnitude
  (dolist (value (list (1+ (expt 10 12)) (- (1+ (expt 10 12))) 1d13 1e13 (+ (expt 10 400) 1/3)))
    (dolist (kind '(:length :number :duration :em))
      (ok (signals (setf *review-sink* (make-theme-token :x kind value)) 'type-error)))
    (ok (signals (setf *review-sink* (make-theme-token :x :insets (list value 0 0 0))) 'type-error))
    (ok (signals (setf *review-sink* (make-theme-shadow value 0 0 (make-theme-color 0 0 0))) 'type-error)))
  (testing "in a document it is a CANVAS-THEME-ERROR"
    (flet ((refused (kind value)
             (let ((json (theme-json (%one-token kind value))))
               (signals (setf *review-sink* (parse-theme-json (%replace-all json "77" "1000000000001")))
                   'canvas-theme-error))))
      (ok (refused :length 77))
      (ok (refused :insets '(77 1 2 3)))
      (ok (refused :shadow (list (make-theme-shadow 77 0 0 (make-theme-color 0 0 0)))))
      (ok (refused :shadow (list (make-theme-shadow 0 0 77 (make-theme-color 0 0 0))))))))

;;; 6. DERIVE-THEME refuses what MAKE-THEME refuses

(deftest theme-review-derive-duplicates
  (flet ((refused (&rest arguments)
           (signals (setf *review-sink* (apply #'derive-theme *default-theme* arguments)) 'canvas-theme-error)))
    (ok (refused :tokens (list (make-theme-token :accent :color (make-theme-color 1 1 1))
                               (make-theme-token :accent :color (make-theme-color 2 2 2))))
        "two tokens that replace one")
    (ok (refused :tokens (list (make-theme-token :brand :length 1) (make-theme-token :brand :length 2)))
        "two new tokens of one name")
    (ok (refused :styles '((:button :base :hover :background :accent)
                           (:button :base :hover :background :line)))
        "two facts that replace one")
    (ok (refused :styles '((:menu :base :hover :background :accent)
                           (:menu :base :hover :background :line)))
        "two new facts of one key")))

;;; 7. The length of a name in a document

(deftest theme-review-long-names
  (let ((json (theme-json (make-theme :name :nn
                                      :tokens (list (make-theme-token :zz :length 1))
                                      :states '(:normal :ss :tt)
                                      :masks '((:ss :tt))
                                      :styles '((:cc :base :ss :pp :zz)))))
        (longest (make-string 64 :initial-element #\q)))
    (loop for (old . letter) in '(("nn" . #\j) ("zz" . #\k) ("ss" . #\v) ("cc" . #\w) ("pp" . #\y))
          for long = (make-string 65 :initial-element letter)
          do (ok (signals (setf *review-sink*
                                (parse-theme-json (%replace-all json (format nil "~S" old) (format nil "~S" long))))
                     'canvas-theme-error)
                 (format nil "65 characters in the place of ~A" old))
             (ok (null (find-symbol (string-upcase long) :keyword)) "and it was not interned"))
    (ok (string-equal longest
                      (theme-name (parse-theme-json (%replace-all json "\"nn\"" (format nil "~S" longest)))))
        "64 characters are read")))

;;; 8. 0.15.0 (canvas-protocol#54): what the review left over

(defun %theme-message (thunk)
  "The report of the CANVAS-THEME-ERROR that THUNK signals, or NIL."
  (handler-case (progn (setf *review-sink* (funcall thunk)) nil)
    (canvas-theme-error (c) (princ-to-string c))))

(defun %long-name (length)
  (intern (make-string length :initial-element #\Q) :keyword))

(deftest theme-writes-what-it-reads
  (dolist (theme (list (make-theme :name (%long-name 65))
                       (make-theme :tokens (list (make-theme-token (%long-name 65) :length 1)))
                       (make-theme :states (list :normal (%long-name 65)))))
    (ok (%theme-message (lambda () (theme-json theme)))
        "a name too long to be read again is not written"))
  (ok (parse-theme-json (theme-json (make-theme :name (%long-name 64))))))

(deftest theme-json-backend-is-the-themes-own
  ;; as for the logic backend: a caller's choice changes no theme
  (let ((text (theme-json *default-theme*))
        (stack-json:*json-backend* (make-instance 'standard-object)))
    (ok (string= text (theme-json *default-theme*)))
    (ok (string= text (theme-json (parse-theme-json text))))))

(deftest theme-json-version-number
  (let ((text (theme-json (make-theme))))
    (flet ((version (number)
             (%replace-all text "\"version\":1" (s+ "\"version\":" number))))
      (ok (typep (parse-theme-json (version "1.0")) 'theme) "1.0 is the number 1")
      (ok (typep (parse-theme-json (version "1e0")) 'theme))
      (dolist (other '("1.5" "2" "\"1\"" "null" "[1]"))
        (ok (%theme-message (lambda () (parse-theme-json (version other)))) other)))))

(deftest theme-sheet-is-built-once
  ;; a theme is immutable, so its sheet and the sum are kept
  (let* ((theme (derive-theme *default-theme*
                              :tokens (list (make-theme-token :radius :length 3))))
         (*canvas-theme* theme)
         (sheet (theme-stylesheet theme)))
    (ok (eq sheet (theme-stylesheet theme)))
    (ok (eq sheet (asset-octets "canvas.css")) "not copied, as ASSET-OCTETS says")
    (ok (eq (asset-sha256 "canvas.css") (asset-sha256 "canvas.css")))
    (ok (string= (sha256-hex sheet) (asset-sha256 "canvas.css")))
    (let ((copy (asset-bytes "canvas.css")))
      (ok (not (eq copy sheet)) "ASSET-BYTES copies")
      (fill copy 0)
      (ok (string= (sha256-hex (asset-bytes "canvas.css")) (asset-sha256 "canvas.css"))))))

(deftest theme-normal-is-never-masked
  ;; :NORMAL is always active
  (dolist (mask '((:on :normal) (:normal :on)))
    (ok (%theme-message (lambda () (make-theme :states '(:normal :on) :masks (list mask))))
        (format nil "~S" mask))))

(deftest theme-tokens-store-value
  ;; STORE-VALUE replaces the argument
  (let ((good (list (make-theme-token :ink :length 1))))
    (flet ((stored (function)
             (handler-bind ((type-error (lambda (c) (store-value good c))))
               (mapcar #'theme-token-name (theme-tokens (funcall function (list 42)))))))
      (ok (equal '(:ink) (stored (lambda (tokens) (make-theme :tokens tokens)))))
      (ok (equal '(:ink) (stored (lambda (tokens) (derive-theme (make-theme) :tokens tokens))))))
    (ok (signals (setf *review-sink* (make-theme :tokens 42)) 'type-error))))

(deftest theme-error-texts
  (let ((json (theme-json (make-theme :tokens (list (make-theme-token :pad :insets '(1 2 3 4)))))))
    (ok (string= "Canvas error: token :PAD: not a value of kind :INSETS: (1 2 3)"
                 (%theme-message
                  (lambda () (parse-theme-json (%replace-all json "[1,2,3,4]" "[1,2,3]")))))))
  (let* ((*print-pretty* t)
         (*print-right-margin* 40)
         (text (%theme-message
                (lambda ()
                  (make-theme :styles '((:component-of-a-long-name :variant-of-a-long-name
                                         :state-of-a-long-name :property-of-a-long-name)))))))
    (ok (and text (null (find #\Newline text))) "a list in a report is on one line")))

(deftest theme-zero-length-has-a-unit
  ;; calc(100% - var(--arrow-inset)) is no valid CSS with a bare 0
  (dolist (zero (list 0 0.0 1/30000000))
    (ok (string= "0px" (%css-of :length zero)))
    (ok (string= "0 1px" (%css-of :insets (list zero 1 zero 1))))))
