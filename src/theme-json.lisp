(in-package #:canvas-protocol)

;;; The theme as data (0.11.0, canvas-protocol#49), 6 of 6: the JSON form.
;;;
;;; {"format":"canvas-theme","version":1,"name":...,"tokens":[...],"states":[...],
;;;  "masks":[[...]],"styles":[[...]]}. Names are keywords in lower case. Trees for
;;; json-protocol: objects are alists, arrays are vectors (NIL would be false).

(defparameter +theme-format+ "canvas-theme")
(defparameter +theme-format-version+ 1)

(defparameter +theme-name-limit+ 64
  "The most characters a name in a document may have: names become keywords, for good.")

;; Named, so a caller's *JSON-BACKEND* cannot change what a theme is written or read as.
(defparameter *theme-json-backend* (json-backend-jzon:make-jzon-backend))

;;; Writing

(defun %theme-name-text-p (text)
  "True for a non-empty string of lower-case ASCII letters, digits and hyphens."
  (and (stringp text) (plusp (length text))
       (every (lambda (char) (and (%name-char-p char) (not (char<= #\A char #\Z)))) text)))

(defun %name-document (name)
  (let ((text (string-downcase name)))
    (unless (and (%theme-name-text-p text) (string= (string-upcase text) name)
                 (<= (length text) +theme-name-limit+))
      (%theme-error "the name ~S cannot be written: letters, digits and hyphens only, at most ~D"
                    name +theme-name-limit+))
    text))

(defun %number-document (number)
  "%DECIMAL-VALUE of NUMBER: an integer as it is, else the nearest double. json-protocol
has no public way to write a decimal text of our own; its shortest text of the double is
the CSS decimal up to about 15 digits (with an exponent when it is large or small)."
  (let ((value (%decimal-value number)))
    (if (integerp value) value (float value 1d0))))

(defun %color-document (color)
  (list (cons "hex" (theme-color-hex color))
        (cons "alpha" (%number-document (theme-color-alpha color)))))

(defun %shadow-document (layer)
  (list (cons "x" (%number-document (theme-shadow-x layer)))
        (cons "y" (%number-document (theme-shadow-y layer)))
        (cons "blur" (%number-document (theme-shadow-blur layer)))
        (cons "color" (%color-document (theme-shadow-color layer)))))

(defgeneric %kind-document (kind value)
  (:documentation "VALUE of KIND as a tree for json-protocol, sharing nothing with VALUE.")
  (:method (kind value) (declare (ignore kind)) (%number-document value))
  (:method ((kind (eql :color)) value) (%color-document value))
  (:method ((kind (eql :insets)) value) (map 'vector #'%number-document value))
  (:method ((kind (eql :font-family)) value) (map 'vector #'copy-seq value))
  (:method ((kind (eql :shadow)) value) (map 'vector #'%shadow-document value)))

(defun %token-document (token)
  (let ((kind (theme-token-kind token)))
    (list (cons "name" (%name-document (theme-token-name token)))
          (cons "kind" (%name-document kind))
          (cons "light" (%kind-document kind (%token-value token :light)))
          (cons "dark" (%kind-document kind (%token-value token :dark))))))

(defun %names-document (names)
  (map 'vector #'%name-document names))

(defun theme-document (theme)
  "THEME as a tree for json-protocol: alists and vectors, members in a fixed order. A
name that is not letters, digits and hyphens signals CANVAS-THEME-ERROR."
  (list (cons "format" +theme-format+)
        (cons "version" +theme-format-version+)
        (cons "name" (%name-document (theme-name theme)))
        (cons "tokens" (map 'vector #'%token-document (%theme-tokens theme)))
        (cons "states" (%names-document (%theme-states theme)))
        (cons "masks" (map 'vector #'%names-document (%theme-masks theme)))
        (cons "styles" (map 'vector #'%names-document (%theme-styles theme)))))

(defun theme-json (theme)
  "THEME-DOCUMENT as compact JSON text; the same theme always gives the same text."
  (let ((stack-json:*json-backend* *theme-json-backend*))
    (stack-json:encode (theme-document theme))))

;;; Reading

(defun %member (object name)
  "The member NAME of the decoded JSON OBJECT; CANVAS-THEME-ERROR when there is none."
  (unless (hash-table-p object)
    (%theme-error "not a JSON object where member ~S is read" name))
  (multiple-value-bind (value found) (gethash name object)
    (unless found (%theme-error "member ~S is missing" name))
    value))

(defun %items (array what)
  "The elements of the decoded JSON ARRAY as a list."
  (unless (and (vectorp array) (not (stringp array)))
    (%theme-error "~A must be a JSON array" what))
  (coerce array 'list))

(defun %read-name (text)
  "The keyword for TEXT, which is checked before it is interned."
  (when (and (stringp text) (> (length text) +theme-name-limit+))
    (%theme-error "a name of ~D characters, more than ~D" (length text) +theme-name-limit+))
  (unless (%theme-name-text-p text)
    (%theme-error "not a name of lower-case letters, digits and hyphens: ~S" text))
  (intern (string-upcase text) :keyword))

(defun %read-names (array what)
  (mapcar #'%read-name (%items array what)))

(defun %exact-number (number)
  "The rational that the decoded JSON NUMBER stands for: RATIONALIZE's when its decimal
ends within 20 places, else the shortest decimal that reads as the same float (1d-20 ->
1/10^20), so that writing it again gives the same text."
  (let ((exact (rationalize number)))
    (if (= exact (%decimal-value exact))
        exact
        (or (loop for places from 1 to 20
                  for scale = (expt 10 places)
                  for candidate = (/ (round (* (rational number) scale)) scale)
                  when (= (float candidate number) number)
                    return candidate)
            exact))))

(defun %read-number (number &optional (type 'real))
  "The decoded JSON NUMBER, exact; CANVAS-THEME-ERROR unless a theme can hold it and it
is one of TYPE."
  (let ((exact (and (%theme-real-p number) (%exact-number number))))
    (unless (and exact (typep exact type))
      (%theme-error "not a number of the right range: ~S" number))
    exact))

(defun %read-color (object)
  (parse-theme-color (%member object "hex") (%read-number (%member object "alpha") '(real 0 1))))

(defun %read-shadow (object)
  (make-theme-shadow (%read-number (%member object "x"))
                     (%read-number (%member object "y"))
                     (%read-number (%member object "blur") '(real 0))
                     (%read-color (%member object "color"))))

(defgeneric %read-kind-value (kind json)
  (:documentation "The Lisp value of KIND that the decoded JSON stands for.")
  (:method (kind json) (declare (ignore kind)) (%read-number json))
  (:method ((kind (eql :color)) json) (%read-color json))
  (:method ((kind (eql :insets)) json) (mapcar #'%read-number (%items json "insets")))
  (:method ((kind (eql :font-family)) json) (%items json "a font family"))
  (:method ((kind (eql :shadow)) json) (mapcar #'%read-shadow (%items json "a shadow"))))

(defun %read-token (object)
  (let* ((name (%read-name (%member object "name")))
         (kind-name (%member object "kind"))
         (kind (car (find kind-name *theme-kind-types*
                          :test #'equal :key (lambda (row) (string-downcase (car row)))))))
    (unless (%token-name-p name) (%theme-error "the name of a token starts with a letter: ~S" name))
    (unless kind (%theme-error "token ~S has an unknown kind: ~S" name kind-name))
    (flet ((value (scheme)
             (let ((value (%read-kind-value kind (%member object scheme))))
               (unless (%kind-value-p kind value)
                 (%theme-error "token ~S: not a value of kind ~S: ~S" name kind value))
               value)))
      (make-theme-token name kind (value "light") (value "dark")))))

(defun parse-theme-json (source)
  "The THEME that SOURCE (as json-protocol:decode takes it) describes, numbers exact. A
document that is not a theme of format canvas-theme, version 1, signals
CANVAS-THEME-ERROR; malformed JSON signals json-protocol's condition."
  (let ((document (let ((stack-json:*json-backend* *theme-json-backend*))
                    (stack-json:decode source))))
    (unless (equal (%member document "format") +theme-format+)
      (%theme-error "not a ~A document: format ~S" +theme-format+ (%member document "format")))
    (unless (let ((version (%member document "version")))
              ;; JSON has one kind of number: 1.0 is 1
              (and (realp version) (= version +theme-format-version+)))
      (%theme-error "version ~S of the format is not read here, only ~D"
                    (%member document "version") +theme-format-version+))
    (flet ((rows (name)
             (mapcar (lambda (row) (%read-names row name)) (%items (%member document name) name))))
      (make-theme :name (%read-name (%member document "name"))
                  :tokens (mapcar #'%read-token (%items (%member document "tokens") "tokens"))
                  :states (%read-names (%member document "states") "states")
                  :masks (rows "masks")
                  :styles (rows "styles")))))
