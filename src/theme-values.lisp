(in-package #:canvas-protocol)

;;; The theme as data (0.11.0, canvas-protocol#49), 1 of 6: values and tokens.
;;; Contract: cl-stack docs/capabilities/canvas.md, "canvas-protocol 0.11.0".
;;;
;;; A token has a kind; the kind fixes the Lisp shape of its value
;;; (*THEME-KIND-TYPES*), its CSS text (%KIND-CSS) and its JSON form
;;; (theme-json.lisp). The constructors signal TYPE-ERROR for a wrong value.

;;; Numbers as CSS text

(defun %decimal-digits (rational)
  "The number of digits after the point of RATIONAL's exact decimal, or NIL when
it has no finite one: the denominator must be 2^a 5^b, and the answer is max(a, b)."
  (let ((rest (denominator rational)))
    (flet ((power (prime)
             (loop while (zerop (mod rest prime))
                   do (setf rest (floor rest prime))
                   count t)))
      (let ((digits (max (power 2) (power 5))))
        (and (= rest 1) digits)))))

(defun %decimal-value (number)
  "The rational whose decimal stands for NUMBER in CSS and JSON. A float becomes a
rational (RATIONALIZE). A decimal that ends within 20 places is kept exactly; any
other is rounded to 6 places."
  (let* ((exact (rationalize number))
         (digits (%decimal-digits exact)))
    (if (and digits (<= digits 20))
        exact
        (/ (round (* exact 1000000)) 1000000))))

(defun %decimal-text (number)
  "NUMBER as CSS writes it: the decimal of %DECIMAL-VALUE (9/20 -> \"0.45\", 1/3 ->
\"0.333333\"), with integer arithmetic only."
  (let* ((value (%decimal-value number))
         (digits (%decimal-digits value)))
    (multiple-value-bind (whole fraction)
        (floor (* (abs value) (expt 10 digits)) (expt 10 digits))
      (with-standard-io-syntax
          (format nil "~:[~;-~]~D~@[.~A~]" (minusp value) whole
                  (and (plusp digits)
                       (format nil "~V,'0D" digits fraction)))))))

(defun %pixel-text (number)
  (let ((text (%decimal-text number)))
    (if (string= text "0") text (concatenate 'string text "px"))))

(defun %theme-real-p (object)
  "True for a real that a theme can hold: finite, and not above 1e12 in magnitude."
  (and (realp object)
       (let ((magnitude (abs object))
             (limit (if (floatp object) (float 1000000000000 object) 1000000000000)))
         ;; A NaN is neither below the limit nor equal to it; comparing one may trap.
         ;; Not <=, which some compilers turn into (not (> ...)).
         (handler-case (or (< magnitude limit) (= magnitude limit))
           (arithmetic-error () nil)))))

(deftype %theme-real () '(satisfies %theme-real-p))

;;; Colours

(defclass theme-color ()
  ((red :initarg :red :reader theme-color-red :documentation "0-255.")
   (green :initarg :green :reader theme-color-green :documentation "0-255.")
   (blue :initarg :blue :reader theme-color-blue :documentation "0-255.")
   (alpha :initarg :alpha :reader theme-color-alpha :documentation "A real, 0-1."))
  (:documentation "An sRGB colour with an alpha (MAKE-THEME-COLOR). Immutable."))

(defun make-theme-color (red green blue &optional (alpha 1))
  "A THEME-COLOR: channels are integers 0-255, ALPHA a real 0-1; else TYPE-ERROR."
  (check-type red (integer 0 255))
  (check-type green (integer 0 255))
  (check-type blue (integer 0 255))
  ;; Finite first: a NaN can pass for a member of an interval type.
  (check-type alpha %theme-real)
  (check-type alpha (real 0 1))
  (make-instance 'theme-color :red red :green green :blue blue :alpha alpha))

(defun theme-color-hex (color)
  "COLOR as \"#rrggbb\", lower case. The alpha is left out."
  (with-standard-io-syntax
    (format nil "#~(~2,'0X~2,'0X~2,'0X~)"
            (theme-color-red color) (theme-color-green color) (theme-color-blue color))))

(defun parse-theme-color (text &optional (alpha 1))
  "The THEME-COLOR of \"#rrggbb\" (any case) with ALPHA. Any other TEXT signals
CANVAS-THEME-ERROR."
  (unless (and (stringp text) (= (length text) 7) (char= (char text 0) #\#)
               (every (lambda (c) (find c "0123456789abcdefABCDEF")) (subseq text 1)))
    (%theme-error "not a #rrggbb colour: ~S" text))
  (flet ((channel (start) (parse-integer text :start start :end (+ start 2) :radix 16)))
    (make-theme-color (channel 1) (channel 3) (channel 5) alpha)))

(defun %color-text (color)
  (if (= 1 (theme-color-alpha color))
      (theme-color-hex color)
      (format nil "rgba(~A, ~A, ~A, ~A)"
              (%decimal-text (theme-color-red color)) (%decimal-text (theme-color-green color))
              (%decimal-text (theme-color-blue color)) (%decimal-text (theme-color-alpha color)))))

(defmethod print-object ((color theme-color) stream)
  (print-unreadable-object (color stream :type t)
    (write-string (%color-text color) stream)))

;;; Shadows

(defclass theme-shadow ()
  ((x :initarg :x :reader theme-shadow-x :documentation "Offset to the right, CSS pixels.")
   (y :initarg :y :reader theme-shadow-y :documentation "Offset down, CSS pixels.")
   (blur :initarg :blur :reader theme-shadow-blur :documentation "Blur radius, CSS pixels.")
   (color :initarg :color :reader theme-shadow-color :documentation "A THEME-COLOR."))
  (:documentation "One layer of a :SHADOW value (MAKE-THEME-SHADOW). Immutable."))

(defun make-theme-shadow (x y blur color)
  "A THEME-SHADOW layer: X and Y reals, BLUR a real not below 0 (CSS pixels, finite and
at most 1e12 in magnitude), COLOR a THEME-COLOR; else TYPE-ERROR."
  (check-type x %theme-real)
  (check-type y %theme-real)
  (check-type blur %theme-real)
  (check-type blur (real 0))
  (check-type color theme-color)
  (make-instance 'theme-shadow :x x :y y :blur blur :color color))

(defun %shadow-text (layer)
  (format nil "~A ~A ~A ~A" (%pixel-text (theme-shadow-x layer)) (%pixel-text (theme-shadow-y layer))
          (%pixel-text (theme-shadow-blur layer)) (%color-text (theme-shadow-color layer))))

(defmethod print-object ((layer theme-shadow) stream)
  (print-unreadable-object (layer stream :type t)
    (write-string (%shadow-text layer) stream)))

;;; Kinds

(defun %list-of-p (object predicate)
  "True when OBJECT is a proper non-empty list whose elements satisfy PREDICATE."
  (and (consp object)
       (loop for tail = object then (cdr tail)
             while (consp tail)
             always (funcall predicate (car tail))
             finally (return (null tail)))))

(defun %insets-p (object)
  (and (%list-of-p object #'%theme-real-p) (= 4 (length object))))

(defun %font-family-p (object)
  (%list-of-p object (lambda (name) (and (stringp name) (plusp (length name))))))

(defun %shadow-layers-p (object)
  (%list-of-p object (lambda (layer) (typep layer 'theme-shadow))))

(defparameter *theme-kind-types*
  '((:color . theme-color) (:length . %theme-real) (:number . %theme-real)
    (:weight . (integer 1 1000)) (:duration . %theme-real) (:em . %theme-real)
    (:insets . (satisfies %insets-p)) (:font-family . (satisfies %font-family-p))
    (:shadow . (satisfies %shadow-layers-p)))
  "kind -> the type of its value.")

(deftype %theme-kind ()
  '(member :color :length :number :weight :duration :em :insets :font-family :shadow))

(defun %kind-value-p (kind value)
  (typep value (cdr (assoc kind *theme-kind-types*))))

(defgeneric %kind-css (kind value)
  (:documentation "The CSS text of VALUE, a value of KIND."))

(defmethod %kind-css ((kind (eql :color)) value) (%color-text value))
(defmethod %kind-css ((kind (eql :length)) value)
  ;; with the unit when zero too: calc() takes no bare 0 beside a length
  (concatenate 'string (%decimal-text value) "px"))
(defmethod %kind-css ((kind (eql :number)) value) (%decimal-text value))
(defmethod %kind-css ((kind (eql :weight)) value) (%decimal-text value))
(defmethod %kind-css ((kind (eql :duration)) value)
  (concatenate 'string (%decimal-text value) "s"))
(defmethod %kind-css ((kind (eql :em)) value)
  (concatenate 'string (%decimal-text value) "em"))

(defmethod %kind-css ((kind (eql :insets)) value)
  (destructuring-bind (top right bottom left) value
    (format nil "~{~A~^ ~}"
            (mapcar #'%pixel-text
                    (cond ((/= left right) value)
                          ((/= top bottom) (list top right bottom))
                          ((/= top right) (list top right))
                          (t (list top)))))))

(defun %name-char-p (char)
  "True for an ASCII letter, digit or hyphen."
  (or (char<= #\a char #\z) (char<= #\A char #\Z) (char<= #\0 char #\9) (char= char #\-)))

(defun %css-identifier-p (name)
  "True when NAME may stand unquoted: letters, digits and hyphens that start with a
letter, or with one hyphen and a letter."
  (let ((start (if (char= (char name 0) #\-) 1 0)))
    (and (< start (length name))
         (not (find (char name start) "-0123456789"))
         (every #'%name-char-p name))))

(defun %family-text (name)
  "NAME as CSS writes a font family: quoted unless it is a plain identifier. A quote, a
backslash, a control character and \"<\" (the sheet may stand in a <style> element) are
written as hex escapes."
  (if (%css-identifier-p name)
      name
      (with-output-to-string (out)
        (write-char #\" out)
        (loop for char across name
              for code = (char-code char)
              do (if (or (find char "\"\\<") (< code 32) (= code 127))
                     (format out "\\~A " (string-downcase (write-to-string code :base 16 :radix nil)))
                     (write-char char out)))
        (write-char #\" out))))

(defmethod %kind-css ((kind (eql :font-family)) value)
  (format nil "~{~A~^, ~}" (mapcar #'%family-text value)))

(defmethod %kind-css ((kind (eql :shadow)) value)
  (format nil "~{~A~^, ~}" (mapcar #'%shadow-text value)))

;;; Tokens

(defclass theme-token ()
  ((name :initarg :name :reader theme-token-name :documentation "A keyword.")
   (kind :initarg :kind :reader theme-token-kind
         :documentation ":COLOR :LENGTH :NUMBER :WEIGHT :DURATION :EM :INSETS :FONT-FAMILY or :SHADOW.")
   ;; Read without a copy here; THEME-TOKEN-LIGHT and -DARK copy.
   (light :initarg :light :reader %token-light :documentation "The value in the light scheme.")
   (dark :initarg :dark :reader %token-dark :documentation "The value in the dark scheme."))
  (:documentation "A named, typed value of a theme in two schemes (MAKE-THEME-TOKEN). Immutable:
the constructor and the readers copy a value that is a list."))

(defun %copy-value (value)
  "VALUE of a token; a list is fresh, and so are the strings in it."
  (if (listp value)
      (mapcar (lambda (item) (if (stringp item) (copy-seq item) item)) value)
      value))

(defun theme-token-light (token)
  "TOKEN's value in the light scheme; a list is a fresh one."
  (%copy-value (%token-light token)))

(defun theme-token-dark (token)
  "TOKEN's value in the dark scheme; a list is a fresh one."
  (%copy-value (%token-dark token)))

(defun %token-name-p (object)
  "True for a keyword of A-Z, digits and hyphens that starts with a letter."
  (and (keywordp object)
       (let ((name (symbol-name object)))
         (and (plusp (length name))
              (char<= #\A (char name 0) #\Z)
              (every (lambda (char) (and (%name-char-p char) (not (char<= #\a char #\z)))) name)))))

(deftype %token-name () '(satisfies %token-name-p))

(defun make-theme-token (name kind light &optional (dark light))
  "A THEME-TOKEN. NAME is a keyword of A-Z, digits and hyphens that starts with a letter;
KIND fixes the shape of LIGHT and DARK: :COLOR a THEME-COLOR; :LENGTH a real, CSS
pixels; :NUMBER a real; :WEIGHT an integer 1-1000; :DURATION a real, seconds; :EM a
real; :INSETS a list of four reals (top right bottom left, CSS pixels); :FONT-FAMILY a
list of family names; :SHADOW a list of THEME-SHADOW. A real is finite and at most 1e12
in magnitude. Anything else is a TYPE-ERROR. A list is copied."
  (check-type name %token-name)
  (check-type kind %theme-kind)
  (dolist (value (list light dark))
    (unless (%kind-value-p kind value)
      (error 'type-error :datum value :expected-type (cdr (assoc kind *theme-kind-types*)))))
  (make-instance 'theme-token :name name :kind kind
                              :light (%copy-value light) :dark (%copy-value dark)))

(defun theme-token-css-name (token)
  "TOKEN's custom property: \"--\" and its name in lower case."
  (concatenate 'string "--" (string-downcase (theme-token-name token))))

(defun %token-value (token scheme)
  "TOKEN's own value in SCHEME, not a copy."
  (check-type scheme (member :light :dark))
  (if (eq scheme :dark) (%token-dark token) (%token-light token)))

(defun %token-css-value (token scheme)
  (%kind-css (theme-token-kind token) (%token-value token scheme)))

(defmethod print-object ((token theme-token) stream)
  (print-unreadable-object (token stream :type t)
    (format stream "~A ~A" (theme-token-css-name token) (%token-css-value token :light))))
