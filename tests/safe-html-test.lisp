(in-package #:canvas-protocol/tests)

;;; 0.15.0 (canvas-protocol#26): html-protocol's SAFE-HTML values in a canvas.

(defparameter *template-output* (stack-html:safe-html "<b class=\"x\">1 &lt; 2</b>&nbsp;ok"))
(defparameter *template-with-script*
  (stack-html:safe-html "<p onclick=\"go()\">a</p><script>go()</script><i>b</i>"))

(deftest safe-html-is-written-verbatim
  (let ((markup (stack-html:safe-html-string *template-output*)))
    (ok (string= markup (to-html *template-output*)))
    (ok (string= (s+ "<p>" markup "a&lt;b</p>") (to-html (el :p nil *template-output* "a<b")))
        "beside text that is escaped")
    (ok (contains markup (to-html (card (list *template-output*) :title "T"))))
    (ok (contains markup (with-fake () (to-html (page (list *template-output*))))))))

(deftest safe-html-is-scanned
  (ok (null (csp-violations (el :div nil *template-output*))))
  (ok (equal '((:kind :event-handler :element "p" :attribute "onclick")
               (:kind :inline-script :element "script" :attribute nil))
             (csp-violations (el :div nil *template-with-script*))))
  (with-fake ()
    (ok (signals (page (list *template-with-script*)) 'canvas-csp-error))
    (let ((html (to-html (handler-bind ((canvas-csp-error
                                          (lambda (c) (invoke-restart (find-restart 'strip-violations c)))))
                           (page (list *template-with-script*))))))
      (ok (contains "<body><p>a</p><i>b</i></body>" html)))))

(deftest safe-html-is-neutralized
  (ok (string= "<div><p>a</p><i>b</i></div>"
               (to-html (neutralize (el :div nil *template-with-script*)))))
  (ok (string= "<div></div>"
               (to-html (neutralize (el :div nil (stack-html:safe-html "<script>go()</script>"))))))
  (ok (contains "<p>a</p><i>b</i></body>" (freeze (lambda () *template-with-script*)))
      "a frozen file has no CSP to stop a script")
  (ok (string= "&nbsp;" (to-html (neutralize (stack-html:safe-html "&nbsp;"))))))

(deftest safe-html-without-a-parser
  (let ((stack-html:*html-backend* nil))
    (ok (signals (csp-violations *template-output*) 'stack-html:html-error)
        "nothing goes out unread")
    (ok (signals (freeze (lambda () *template-output*)) 'stack-html:html-error))
    (ok (null (csp-violations (stack-html:safe-html "1 &lt; 2"))) "no element, no parser")
    (ok (to-html *template-output*) "writing it needs none")))
