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

(defun %float-text (float)
  "FLOAT's shortest decimal, without an exponent or a trailing \".0\"."
  (let ((text (with-standard-io-syntax
                (let ((*read-default-float-format*
                        (if (typep float 'double-float) 'double-float 'single-float)))
                  (format nil "~F" float)))))
    (if (find #\. text)
        (string-right-trim "." (string-right-trim "0" text))
        text)))

(defun %decimal-text (number)
  "NUMBER as CSS writes it: a rational exactly (9/20 -> \"0.45\"; through a double
when its decimal does not end), a float as its shortest decimal."
  (cond ((zerop number) "0")
        ((floatp number) (%float-text number))
        (t
         (let ((digits (%decimal-digits number)))
           (cond ((null digits) (%float-text (float number 1d0)))
                 (t
                  (multiple-value-bind (whole fraction)
                      (floor (* (abs number) (expt 10 digits)) (expt 10 digits))
                    (with-standard-io-syntax
                      (format nil "~:[~;-~]~D~@[.~A~]" (minusp number) whole
                              (and (plusp digits)
                                   (format nil "~V,'0D" digits fraction)))))))))))

(defun %pixel-text (number)
  (if (zerop number) "0" (concatenate 'string (%decimal-text number) "px")))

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
  "A THEME-SHADOW layer: X and Y reals, BLUR a real not below 0 (CSS pixels), COLOR a
THEME-COLOR; else TYPE-ERROR."
  (check-type x real)
  (check-type y real)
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
  (and (%list-of-p object #'realp) (= 4 (length object))))

(defun %font-family-p (object)
  (%list-of-p object (lambda (name) (and (stringp name) (plusp (length name))))))

(defun %shadow-layers-p (object)
  (%list-of-p object (lambda (layer) (typep layer 'theme-shadow))))

(defparameter *theme-kind-types*
  '((:color . theme-color) (:length . real) (:number . real) (:weight . (integer 1 1000))
    (:duration . real) (:em . real) (:insets . (satisfies %insets-p))
    (:font-family . (satisfies %font-family-p)) (:shadow . (satisfies %shadow-layers-p)))
  "kind -> the type of its value.")

(deftype %theme-kind ()
  '(member :color :length :number :weight :duration :em :insets :font-family :shadow))

(defun %kind-value-p (kind value)
  (typep value (cdr (assoc kind *theme-kind-types*))))

(defgeneric %kind-css (kind value)
  (:documentation "The CSS text of VALUE, a value of KIND."))

(defmethod %kind-css ((kind (eql :color)) value) (%color-text value))
(defmethod %kind-css ((kind (eql :length)) value) (%pixel-text value))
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

(defun %family-text (name)
  "NAME as CSS writes a font family. A quote, a backslash, a control character and
\"<\" (the sheet may stand in a <style> element) are written as hex escapes."
  (if (every #'%name-char-p name)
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
   (light :initarg :light :reader theme-token-light :documentation "The value in the light scheme.")
   (dark :initarg :dark :reader theme-token-dark :documentation "The value in the dark scheme."))
  (:documentation "A named, typed value of a theme in two schemes (MAKE-THEME-TOKEN). Immutable."))

(defun make-theme-token (name kind light &optional (dark light))
  "A THEME-TOKEN. NAME is a keyword; KIND fixes the shape of LIGHT and DARK:
:COLOR a THEME-COLOR; :LENGTH a real, CSS pixels; :NUMBER a real; :WEIGHT an integer
1-1000; :DURATION a real, seconds; :EM a real; :INSETS a list of four reals (top right
bottom left, CSS pixels); :FONT-FAMILY a list of family names; :SHADOW a list of
THEME-SHADOW. Anything else is a TYPE-ERROR."
  (check-type name keyword)
  (check-type kind %theme-kind)
  (dolist (value (list light dark))
    (unless (%kind-value-p kind value)
      (error 'type-error :datum value :expected-type (cdr (assoc kind *theme-kind-types*)))))
  (make-instance 'theme-token :name name :kind kind :light light :dark dark))

(defun theme-token-css-name (token)
  "TOKEN's custom property: \"--\" and its name in lower case."
  (concatenate 'string "--" (string-downcase (theme-token-name token))))

(defun %token-value (token scheme)
  (check-type scheme (member :light :dark))
  (if (eq scheme :dark) (theme-token-dark token) (theme-token-light token)))

(defun %token-css-value (token scheme)
  (%kind-css (theme-token-kind token) (%token-value token scheme)))

(defmethod print-object ((token theme-token) stream)
  (print-unreadable-object (token stream :type t)
    (format stream "~A ~A" (theme-token-css-name token) (%token-css-value token :light))))
