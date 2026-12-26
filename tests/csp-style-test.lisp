(in-package #:canvas-protocol/tests)

;;; style-src (CSP Level 3) in CSP-VIOLATIONS and PAGE (canvas-protocol#8).
;;; Reference: headless Chrome's securitypolicyviolation events on the pages
;;; of tests/fixtures/csp-style/cases-input.sexp, frozen by generate.lisp
;;; into cases.sexp.

(defun csp-cases (fixture)
  (with-open-file (in (asdf:system-relative-pathname
                       "canvas-protocol" (format nil "tests/fixtures/~A/cases.sexp" fixture))
                      :external-format :utf-8)
    (with-standard-io-syntax
        (let ((*read-eval* nil) (*package* (find-package :cl-user)))
          (read in)))))

(defun spec-node (spec)
  "A fixture body entry (tag attributes . children) -> raw html-protocol nodes."
  (if (stringp spec)
      spec
      (destructuring-bind (tag attributes &rest children) spec
        (apply #'raw tag attributes (mapcar #'spec-node children)))))

(defun style-directive (violation)
  "The directive Chrome names for a style VIOLATION plist."
  (ecase (getf violation :kind)
    (:inline-style-element "style-src-elem")
    (:inline-style "style-src-attr")))

(deftest csp-style-element-default-policy
  (ok (equal '((:kind :inline-style-element :element "style" :attribute nil))
             (csp-violations (raw "style" nil "p{color:red}")))
      "style-src 'self' blocks a <style> element")
  (ok (equal '(:inline-style-element) (kinds (raw "style" nil))) "an empty one too")
  (ok (equal '(:inline-style-element)
             (kinds (raw "svg" nil (raw "style" nil "path{stroke:currentColor}"))))
      "an SVG <style> too")
  (ok (equal '(:inline-style-element) (kinds (raw "STYLE" nil "b{}"))) "any case")
  (ok (equal '(:inline-style-element)
             (kinds (raw "style" '(("nonce" . "abc")) "b{}")))
      "a nonce matches nothing in the default policy")
  (ok (equal '(:inline-style :inline-style-element)
             (kinds (raw "div" '(("style" . "color:red")) (raw "style" nil "b{}"))))
      "document order"))

(deftest csp-style-chrome-parity
  (let* ((fixture (csp-cases "csp-style"))
         (body (mapcar #'spec-node (getf fixture :body)))
         (cases (getf fixture :cases))
         (agree 0))
    (ok (= 31 (length cases)))
    (dolist (case cases)
      (let ((got (mapcar (lambda (v) (list :element (getf v :element)
                                           :directive (style-directive v)))
                         (csp-violations body :policy (getf case :policy)))))
        (when (equal got (getf case :expected)) (incf agree))
        (ok (equal got (getf case :expected))
            (format nil "~A: ~S" (getf case :name) (getf case :policy)))))
    (ok (= agree (length cases))
        (format nil "~D of ~D agree with Chrome" agree (length cases)))))

(defun kinds-under (policy tree)
  (mapcar (lambda (v) (getf v :kind)) (csp-violations tree :policy policy)))

(deftest csp-policy-scope
  (let ((tree (list (raw "script" nil "x") (raw "style" nil "b{}")
                    (raw "p" '(("style" . "color:red") ("onclick" . "x")))
                    (raw "a" '(("href" . "javascript:x"))))))
    (ok (equal '() (kinds-under "script-src 'unsafe-inline'; style-src 'unsafe-inline'" tree)))
    (ok (equal '(:inline-style-element :inline-style)
               (kinds-under "script-src 'unsafe-inline'; style-src 'self'" tree)))
    (ok (equal '(:inline-script :event-handler :javascript-url)
               (kinds-under "script-src 'self'; style-src 'unsafe-inline'" tree))
        "0.15.0 (#29): the script kinds read the policy too"))
  (ok (equal '(:hx-on :js-vals :eval-trigger :embed)
             (kinds-under "script-src 'unsafe-inline' 'unsafe-eval'"
                          (list (raw "p" '(("hx-on:click" . "x") ("hx-vals" . "js:{}")
                                           ("hx-trigger" . "click[x]")))
                                (raw "iframe" nil))))
      "htmx's own eval is off whatever the policy says")
  (ok (equal '(:inline-style-element) (kinds-under nil (raw "style" nil "b{}")))
      "policy NIL is the canvas policy, style-src 'self'"))

(deftest csp-script-chrome-parity
  ;; Chrome checks a javascript: URL when the link is followed, after the page is
  ;; loaded, and names the document instead of the <a>.
  (let* ((fixture (csp-cases "csp-script"))
         (body (mapcar #'spec-node (getf fixture :body)))
         (cases (getf fixture :cases)))
    (ok (= 36 (length cases)))
    (dolist (case cases)
      (let ((got (loop for v in (csp-violations body :policy (getf case :policy))
                       for kind = (getf v :kind)
                       collect (list :element (if (eq kind :javascript-url)
                                                  "#document"
                                                  (getf v :element))
                                     :directive (if (eq kind :event-handler)
                                                    "script-src-attr"
                                                    "script-src-elem")))))
        (ok (equal (stable-sort got #'< :key (lambda (v)
                                               (if (equal "#document" (getf v :element)) 1 0)))
                   (getf case :expected))
            (format nil "~A: ~S" (getf case :name) (getf case :policy)))))))

(deftest page-and-el-with-a-script-policy
  (let ((body (list (raw "script" '(("nonce" . "n1")) "ok()") (raw "script" nil "bad()"))))
    (let ((html (with-fake ()
                  (to-html (handler-bind ((canvas-csp-error
                                            (lambda (c)
                                              (invoke-restart
                                               (find-restart 'strip-violations c)))))
                             (page body :csp "script-src 'nonce-n1'"))))))
      (ok (contains "ok()" html))
      (ok (not (contains "bad()" html)))))
  (let ((*canvas-csp* "script-src 'nonce-n1'"))
    (ok (signals (el :script '(:nonce "n1") "ok()") 'canvas-csp-error)
        "EL makes no inline script under any policy")
    (ok (not (contains "ok()" (freeze (lambda () (raw "script" '(("nonce" . "n1")) "ok()")))))
        "a frozen file has no policy")))

(deftest csp-style-policy-type
  (ok (signals (csp-violations (raw "p" nil) :policy 'x) 'canvas-error))
  (ok (signals (csp-violations (raw "p" nil) :policy '("style-src 'self'")) 'canvas-error)))

(deftest csp-style-policy-object
  (ok (string= "script-src 'self'; style-src 'self'" +canvas-csp+))
  (flet ((effect (action context)
           (stack-policy:decision-effect
            (stack-policy:evaluate-policy *csp-inline-policy*
                                          (list :action action :resource "inline"
                                                :context context)))))
    (ok (eq :permit (effect "style-src-elem" '(("nonce-match")))))
    (ok (eq :forbid (effect "style-src-attr" '(("nonce-match")))) "no nonces on attributes")
    (ok (eq :forbid (effect "style-src-attr" '(("hash-match")))) "hash needs unsafe-hashes")
    (ok (eq :permit (effect "style-src-attr" '(("hash-match") ("unsafe-hashes")))))
    (ok (eq :forbid (effect "style-src-elem" '())))))

(deftest page-refuses-style-elements
  (let ((body (list (el :p nil "ok") (raw "style" nil "p{color:red}")
                    (raw "svg" nil (raw "style" '(("nonce" . "n1")) "g{}") (raw "path" nil)))))
    (let ((c (handler-case (with-fake () (page body)) (canvas-csp-error (c) c))))
      (ok (typep c 'canvas-csp-error))
      (ok (equal '(:inline-style-element :inline-style-element)
                 (mapcar (lambda (v) (getf v :kind)) (csp-error-violations c)))))
    (let ((out (with-fake ()
                 (handler-bind ((canvas-csp-error (lambda (c) (declare (ignore c))
                                                    (invoke-restart 'strip-violations))))
                   (to-html (page body :stylesheet :link))))))
      (ok (not (contains "color:red" out)) "strip-violations removes <style>")
      (ok (not (contains "g{}" out)))
      (ok (contains "<path" out) "its siblings stay"))
    (let ((out (with-fake () (to-html (page (third body) :csp "style-src 'nonce-n1'")))))
      (ok (contains "g{}" out) "the nonced <style> passes the server's policy"))
    (let ((c (handler-case (with-fake () (page body :csp "style-src 'nonce-n1'"))
               (canvas-csp-error (c) c))))
      (ok (equal '((:kind :inline-style-element :element "style" :attribute nil))
                 (csp-error-violations c))
          "the plain one does not"))
    (ok (signals (with-fake () (page body :csp 42)) 'canvas-error))))
