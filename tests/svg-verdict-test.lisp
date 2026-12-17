(in-package #:canvas-protocol/tests)

;;; #33 (0.8.1): a rule id's violation kind did not depend on which keywords
;;; the image had interned. This file names the kinds as strings only, so in a
;;; fresh image loading it alone (the other test files name the keywords)
;;; shows the old failure: CANVAS-ERROR "unknown policy verdict".

(defun %first-violation-kind (inner)
  "The :kind of the first violation SVG-FRAGMENT reports for <svg> holding INNER."
  (handler-case
      (progn (svg-fragment (concatenate 'string
                                        "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">"
                                        inner "</svg>"))
             nil)
    (unsafe-svg (c) (getf (first (csp-error-violations c)) :kind))))

(deftest-parametrize svg-verdict-kinds-by-name
    ((inner name)
     ("<script>x</script>" "INLINE-SCRIPT")
     ("<foreignObject/>" "FOREIGN-OBJECT")
     ("<image href=\"#a\"/>" "ELEMENT")
     ("<g onclick=\"x\"/>" "EVENT-HANDLER")
     ("<g hx-get=\"/a\"/>" "HTMX-ATTRIBUTE")
     ("<g bogus=\"1\"/>" "ATTRIBUTE")
     ("<use href=\"http://x/#a\"/>" "EXTERNAL-HREF")
     ("<use xlink:href=\"http://x\"/>" "EXTERNAL-HREF")
     ("<g fill=\"url(http://x)\"/>" "CSS-URL"))
  (let ((kind (%first-violation-kind inner))) ; before INTERN below makes the keyword
    (ok (eq (intern name "KEYWORD") kind)
        (format nil "~A is reported as :~A" inner name))))
