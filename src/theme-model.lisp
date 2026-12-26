(in-package #:canvas-protocol)

;;; The theme as data (0.11.0, canvas-protocol#49), 3 of 6: the theme object.
;;;
;;; A THEME is immutable and checked when made. Its style program is built then
;;; too, so many threads may read one theme.

(defclass theme ()
  ((name :initarg :name :reader theme-name :documentation "A keyword.")
   ;; The %-readers give the theme's own lists; the exported ones below copy.
   (tokens :initarg :tokens :reader %theme-tokens :documentation "The THEME-TOKENs, in order.")
   (states :initarg :states :reader %theme-states
           :documentation "The state names, weakest first; the first is :NORMAL, always active.")
   (masks :initarg :masks :reader %theme-masks
          :documentation "Pairs (MASKER MASKED): while MASKER is active, MASKED says nothing.")
   (styles :initarg :styles :reader %theme-styles
           :documentation "The facts (COMPONENT VARIANT STATE PROPERTY TOKEN), in order.")
   (components :initarg :components :reader %theme-components
               :documentation "The components of the facts, in first-appearance order.")
   (program :initarg :program :reader %theme-program
            :documentation "The logic-protocol program that decides which token applies.")
   (sheet :initform nil :accessor %theme-sheet
          :documentation "What THEME-STYLESHEET keeps: NIL or (canvas.css octets sha256)."))
  (:documentation "Design tokens and the facts that give them to components (MAKE-THEME,
DERIVE-THEME). Immutable: the readers return fresh lists. As *CANVAS-THEME* it is served
as canvas.css."))

(defun theme-tokens (theme)
  "THEME's THEME-TOKENs in order, a fresh list."
  (copy-list (%theme-tokens theme)))

(defun theme-states (theme)
  "THEME's state names, weakest first, a fresh list. The first is :NORMAL, always active."
  (copy-list (%theme-states theme)))

(defun theme-masks (theme)
  "Pairs (MASKER MASKED), fresh: while MASKER is active, MASKED says nothing."
  (copy-tree (%theme-masks theme)))

(defun theme-styles (theme)
  "THEME's facts (COMPONENT VARIANT STATE PROPERTY TOKEN) in order, fresh lists."
  (copy-tree (%theme-styles theme)))

(defun theme-components (theme)
  "The components of THEME's facts in first-appearance order, a fresh list."
  (copy-list (%theme-components theme)))

(defun theme-style-program (theme)
  "The logic-protocol program that decides which token applies. Query it with
THEME-STYLE-ASSUMPTIONS as :ASSUME. This is THEME's live program, not a copy: a fact or
rule added to it changes THEME, so add yours to a LOGIC-PROTOCOL:COPY-PROGRAM of it."
  (%theme-program theme))

(defmethod print-object ((theme theme) stream)
  (print-unreadable-object (theme stream :type t)
    (format stream "~S ~D tokens, ~D styles" (theme-name theme)
            (length (%theme-tokens theme)) (length (%theme-styles theme)))))

(defun %keywords-p (object length)
  (and (%list-of-p object #'keywordp) (= length (length object))))

(defun %first-duplicate (list &key (key #'identity) (test #'eq))
  (loop for (item . rest) on list
        when (member (funcall key item) rest :key key :test test)
          return item))

(defun %style-key (fact)
  "What a style fact is about: its component, variant, state and property."
  (subseq fact 0 4))

(defun %theme-tokens-p (object)
  (or (null object) (%list-of-p object (lambda (token) (typep token 'theme-token)))))

(deftype %theme-token-list () '(satisfies %theme-tokens-p))

(defun %check-token-names (tokens)
  (let ((twice (%first-duplicate tokens :key #'theme-token-name)))
    (when twice (%theme-error "two tokens are named ~S" (theme-token-name twice)))))

(defun %check-style-keys (styles)
  "STYLES are well-formed facts, no two of one component, variant, state and property."
  (dolist (fact styles)
    (unless (%keywords-p fact 5)
      (%theme-error "a style fact is five keywords (component variant state property token): ~S" fact)))
  (let ((twice (%first-duplicate styles :key #'%style-key :test #'equal)))
    (when twice
      (%theme-error "two style facts for ~S" (%style-key twice)))))

(defun %check-states (states)
  (unless (and (%list-of-p states #'keywordp) (eq (first states) :normal))
    (%theme-error "states must be keywords, the first of them :NORMAL: ~S" states))
  (let ((twice (%first-duplicate states)))
    (when twice (%theme-error "state ~S is given twice" twice))))

(defun %check-masks (masks states)
  (dolist (mask masks)
    (unless (%keywords-p mask 2)
      (%theme-error "a mask is a list of two states: ~S" mask))
    (when (member :normal mask)
      (%theme-error "mask ~S names :NORMAL, which is always active" mask))
    (dolist (state mask)
      (unless (member state states)
        (%theme-error "mask ~S names state ~S, which the theme does not have" mask state)))))

(defun %check-styles (styles states tokens)
  (%check-style-keys styles)
  (dolist (fact styles)
    (unless (member (third fact) states)
      (%theme-error "style ~S names state ~S, which the theme does not have" fact (third fact)))
    (unless (member (fifth fact) tokens :key #'theme-token-name)
      (%theme-error "style ~S names token ~S, which the theme does not have" fact (fifth fact)))))

(defun make-theme (&key (name :custom) tokens (states '(:normal)) masks styles)
  "A THEME of TOKENS (THEME-TOKENs), STATES (weakest first), MASKS and STYLES (see the
readers). CANVAS-THEME-ERROR for two tokens of one name, states that do not begin with
:NORMAL or repeat one, a mask or fact that is malformed or names a state the theme
lacks, a mask that names :NORMAL, a fact that names a token it lacks, and two facts for
one component, variant, state and property."
  (check-type name keyword)
  (check-type tokens %theme-token-list)
  (%check-token-names tokens)
  (%check-states states)
  (%check-masks masks states)
  (%check-styles styles states tokens)
  (let ((states (copy-list states))
        (masks (copy-tree masks))
        (styles (copy-tree styles)))
    (make-instance 'theme
                   :name name :tokens (copy-list tokens) :states states :masks masks :styles styles
                   :components (remove-duplicates (mapcar #'first styles) :from-end t)
                   :program (%make-style-program states masks styles))))

;;; Reading tokens

(defun find-theme-token (theme name)
  "THEME's token named NAME (a keyword), or NIL."
  (find name (%theme-tokens theme) :key #'theme-token-name))

(defun %call-with-token (function theme name)
  "FUNCTION's value for THEME's token NAME; with no such token CANVAS-UNKNOWN-TOKEN,
whose USE-VALUE restart gives the value instead."
  (let ((token (find-theme-token theme name)))
    (if token
        (funcall function token)
        (restart-case (error 'canvas-unknown-token :name name)
          (use-value (value)
            :report "Return a value in place of the token's."
            :interactive (lambda ()
                           (format *query-io* "Value (not evaluated): ")
                           (force-output *query-io*)
                           (list (read *query-io*)))
            value)))))

(defun theme-value (theme name &key (scheme :light))
  "The Lisp value of THEME's token NAME in SCHEME (:LIGHT or :DARK); a list is a fresh
one. An unknown NAME signals CANVAS-UNKNOWN-TOKEN (restart USE-VALUE)."
  (%call-with-token (lambda (token) (%copy-value (%token-value token scheme))) theme name))

(defun theme-css-value (theme name &key (scheme :light))
  "The CSS text of THEME's token NAME in SCHEME (:LIGHT or :DARK). An unknown NAME
signals CANVAS-UNKNOWN-TOKEN (restart USE-VALUE, whose value is returned as given)."
  (%call-with-token (lambda (token) (%token-css-value token scheme)) theme name))

;;; A consumer's theme

(defun %merge-by-key (base new key test)
  "BASE with each item of NEW in the place of the item with the same KEY, else at the end."
  (let ((items (copy-list base)))
    (dolist (item new items)
      (let ((place (member (funcall key item) items :key key :test test)))
        (if place
            (setf (car place) item)
            (setf items (append items (list item))))))))

(defun derive-theme (base &key (name :custom) tokens styles)
  "A new theme from BASE, which does not change. A token of TOKENS replaces BASE's token
of the same name in place, or goes last; a fact of STYLES does the same by component,
variant, state and property. States and masks are BASE's. CANVAS-THEME-ERROR when a
token would change its kind, when TOKENS or STYLES themselves hold two of one name or
key, and as MAKE-THEME."
  (check-type tokens %theme-token-list)
  (dolist (token tokens)
    (let ((old (find-theme-token base (theme-token-name token))))
      (when (and old (not (eq (theme-token-kind old) (theme-token-kind token))))
        (%theme-error "token ~S is a ~S and cannot become a ~S" (theme-token-name token)
                      (theme-token-kind old) (theme-token-kind token)))))
  (%check-token-names tokens)
  (%check-style-keys styles)
  (make-theme :name name
              :tokens (%merge-by-key (%theme-tokens base) tokens #'theme-token-name #'eq)
              :states (%theme-states base)
              :masks (%theme-masks base)
              :styles (%merge-by-key (%theme-styles base) styles #'%style-key #'equal)))

;;; Which token applies (the rules are in theme-rules.lisp)

(defun theme-style-assumptions (theme component &key states (variant :base))
  "The facts to pass as :ASSUME with THEME-STYLE-PROGRAM: COMPONENT in VARIANT with the
active STATES. A state THEME lacks signals CANVAS-THEME-ERROR."
  (dolist (state states)
    (unless (member state (%theme-states theme))
      (%theme-error "theme ~S has no state ~S" (theme-name theme) state)))
  (cons (list :component component variant)
        (loop for state in states collect (list :active state))))

(defun component-style (theme component &key states (variant :base))
  "A plist of property and token name: what THEME says of COMPONENT in VARIANT while
STATES (in any order) are active. Properties come in the order of the theme's facts.
An unknown component gives NIL, an unknown variant the base's style; a state THEME
lacks signals CANVAS-THEME-ERROR."
  (let ((answers (logic-protocol:query
                  (%theme-program theme) (list :applies component '?property '?token)
                  :assume (theme-style-assumptions theme component :states states :variant variant)))
        (properties (remove-duplicates (loop for fact in (%theme-styles theme)
                                             when (eq (first fact) component)
                                               collect (fourth fact))
                                       :from-end t)))
    (loop for property in properties
          for answer = (find property answers :key (lambda (answer) (cdr (assoc '?property answer))))
          when answer
            append (list property (cdr (assoc '?token answer))))))
