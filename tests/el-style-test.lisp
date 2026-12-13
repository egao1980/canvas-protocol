(in-package #:canvas-protocol/tests)

;;; 0.8.0 (canvas-protocol#30): EL refuses a <style> element the CSP blocks,
;;; as it refuses a style= attribute; *CANVAS-CSP* (the server's CSP header
;;; text) lets a nonced or hashed <style> through, in EL, CSP-VIOLATIONS and PAGE.

(defun csp-error-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (canvas-csp-error (c) c)))

(deftest el-refuses-style-elements
  (dolist (tag '(:style "STYLE" "style"))
    (let ((c (csp-error-of (lambda () (el tag nil "p{color:red}")))))
      (ok (typep c 'canvas-csp-error) (format nil "tag ~S" tag))
      (ok (equal '((:kind :inline-style-element :element "style" :attribute nil))
                 (and c (csp-error-violations c))))))
  (ok (signals (el :style nil) 'canvas-csp-error) "empty too")
  (ok (signals (el :style '(:nonce "n1") "p{}") 'canvas-csp-error)
      "a nonce the policy does not list"))

(deftest el-style-under-canvas-csp
  (ok (null *canvas-csp*) "default: +canvas-csp+")
  (let ((*canvas-csp* "style-src 'self' 'nonce-n1'"))
    (ok (search "p{}" (to-html (el :style '(:nonce "n1") "p{}"))) "listed nonce")
    (ok (signals (el :style '(:nonce "n2") "p{}") 'canvas-csp-error) "other nonce")
    (ok (signals (el :style nil "p{}") 'canvas-csp-error) "no nonce")
    (ok (signals (el :p '(:style "color:red")) 'canvas-csp-error) "no nonces on attributes"))
  (let ((*canvas-csp* "style-src 'unsafe-inline'"))
    (ok (el :style nil "p{}"))
    (ok (el :p '(:style "color:red")) "the attribute follows the same policy"))
  (let ((*canvas-csp* "script-src 'unsafe-inline'; style-src 'unsafe-inline'"))
    (ok (signals (el :script nil "x()") 'canvas-csp-error) "script kinds stay fixed")
    (ok (signals (el :p '(:onclick "x()")) 'canvas-csp-error))))

(deftest canvas-csp-is-the-default-policy
  (let ((body (el :p nil "x" (raw "style" '(("nonce" . "n1")) "p{}"))))
    (ok (equal '(:inline-style-element) (kinds body)))
    (let ((*canvas-csp* "style-src 'nonce-n1'"))
      (ok (null (kinds body)) "csp-violations")
      (ok (search "p{}" (with-fake () (to-html (page body)))) "page"))
    (let ((*canvas-csp* "style-src 'nonce-n1'"))
      (ok (equal '(:inline-style-element) (mapcar (lambda (v) (getf v :kind))
                                                  (csp-violations body :policy +canvas-csp+)))
          "an explicit :policy wins"))))

(deftest components-follow-canvas-csp
  (ok (signals (card (list "x") :attrs '(:style "color:red")) 'canvas-csp-error))
  (let ((*canvas-csp* "style-src 'unsafe-inline'"))
    (ok (card (list "x") :attrs '(:style "color:red")))))
