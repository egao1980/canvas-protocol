(in-package #:canvas-protocol/tests)

;;; 0.4.0: every exported symbol names something. A function, macro or
;;; generic function; a class (components, conditions, structs); a variable or
;;; constant; or one of the restart names below, which name no function.

(defparameter +restart-names+
  '(canvas-protocol:use-default canvas-protocol:strip-violations
    canvas-protocol:use-placeholder
    ;; 0.12.0; unqualified so that this file reads before the name is exported
    skip-operation)
  "Exported restart names (established by RESTART-CASE, not functions).")

(defun exported-symbols ()
  (let ((symbols '()))
    (do-external-symbols (symbol '#:canvas-protocol)
      (push symbol symbols))
    (sort symbols #'string< :key #'symbol-name)))

(defun names-something-p (symbol)
  (or (fboundp symbol)
      (find-class symbol nil)
      (boundp symbol)
      (member symbol +restart-names+)))

(deftest every-export-names-something
  (let ((dangling (remove-if #'names-something-p (exported-symbols))))
    (ok (null dangling)
        (format nil "exported symbols that name nothing: ~S" dangling))))

(deftest slot-readers-exported
  ;; The readers ui-protocol reads props through (0.4.0) are external and fbound.
  (dolist (name '("VALIDATE-COMPONENT" "COMPONENT-CHILDREN" "CARD-TITLE" "CARD-FOOTER"
                  "DETAILS-SUMMARY" "DETAILS-OPEN-P" "FIELDSET-LEGEND" "STACK-DIRECTION"
                  "LAYOUT-GAP" "GRID-COLUMNS" "TABS-TABS" "TABS-ACTIVE" "TABS-CONTENT"
                  "CODE-BLOCK-TEXT" "CODE-BLOCK-LANGUAGE" "KV-LIST-PAIRS" "BADGE-TEXT"
                  "BADGE-STATUS" "TABLE-ROWS" "TABLE-COLUMNS" "TABLE-SORT" "TABLE-PAGE"
                  "TABLE-PAGE-SIZE" "TABLE-CAPTION" "INPUT-NAME" "INPUT-LABEL"
                  "INPUT-VALUE" "INPUT-CHECKED-P" "INPUT-OPTIONS" "SUBMIT-LABEL"))
    (multiple-value-bind (symbol status) (find-symbol name '#:canvas-protocol)
      (ok (and (eq status :external) (fboundp symbol))
          (format nil "~A is an external function" name)))))

(deftest readers-read-constructed-components
  (let ((c (card (list "body") :title "T" :footer "F")))
    (ok (equal "T" (card-title c)))
    (ok (equal "F" (card-footer c)))
    (ok (equal '("body") (component-children c))))
  (let ((i (text-input "name" :label "Name" :value "Bob" :placeholder "who")))
    (ok (equal "name" (input-name i)))
    (ok (equal "Name" (input-label i)))
    (ok (equal "Bob" (input-value i)))
    (ok (equal "who" (input-placeholder i))))
  (let ((s (stack nil :direction :horizontal :gap :s)))
    (ok (eq :horizontal (stack-direction s)))
    (ok (eq :s (layout-gap s))))
  (ok (eq :ok (badge-status (badge "up" :status :ok))))
  (ok (signals (validate-component (make-instance 'stack :gap :huge)) 'canvas-error)))
