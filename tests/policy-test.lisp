(in-package #:canvas-protocol/tests)

;;; #10 (0.5.0): the SVG allowlist and accept matching run on policy-protocol.
;;; One table of cases, each with the verdict the 0.4.0 code gave: the kept
;;; output (stripped) and the violation kinds. Then the explanations.

(defun svg-outcome (inner)
  "(stripped-html violation-kinds) for <svg> holding INNER."
  (let ((source (svg* inner)))
    (list (svg-stripped source)
          (let ((vs (svg-violations source)))
            (if (eq vs :none) '() (mapcar (lambda (v) (getf v :kind)) vs))))))

(deftest-parametrize svg-policy-table
    ((inner html kinds)
     ;; elements
     ("<rect x=\"1\"/>" "<rect x=\"1\"></rect>" ())
     ("<style>a{}</style><metadata/>" "" ())
     ("<script>x</script>" "" '(:inline-script))
     ("<foreignObject><div/></foreignObject>" "" '(:foreign-object))
     ("<image href=\"#a\"/>" "" '(:element))
     ("<h:div xmlns:h=\"http://www.w3.org/1999/xhtml\"/>" "" '(:element))
     ("<h:rect xmlns:h=\"urn:x\"/>" "" '(:element))
     ;; no-namespace attributes
     ("<g onclick=\"x\" ONload=\"y\"/>" "<g></g>" '(:event-handler :event-handler))
     ("<g hx-get=\"/a\" DATA-HX-post=\"/b\" data-canvas-key=\"k\"/>" "<g></g>"
      '(:htmx-attribute :htmx-attribute :htmx-attribute))
     ("<g style=\"x\" version=\"1\"/>" "<g></g>" ())
     ("<g aria-label=\"a\" data-x-1=\"b\" aria-X=\"c\"/>" "<g aria-label=\"a\" data-x-1=\"b\"></g>"
      '(:attribute))
     ("<g bogus=\"1\" fill=\"red\"/>" "<g fill=\"red\"></g>" '(:attribute))
     ("<g bogus=\"url(http://x)\"/>" "<g></g>" '(:attribute))
     ("<use href=\"#a\"/>" "<use href=\"#a\"></use>" ())
     ("<use href=\"http://x/#a\"/>" "<use></use>" '(:external-href))
     ("<use href=\"#a b\"/>" "<use></use>" '(:external-href))
     ("<use href=\"#url(x\"/>" "<use></use>" '(:css-url))
     ("<g fill=\"url(#a)\" stroke=\" URL(#b) \"/>" "<g fill=\"url(#a)\" stroke=\" URL(#b) \"></g>" ())
     ("<g fill=\"url(http://x)\" clip-path=\"url('#a')\"/>" "<g></g>" '(:css-url :css-url))
     ("<g data-a=\"url(x)\"/>" "<g></g>" '(:css-url))
     ;; #11: URLs named without a literal url(: CSS escapes, image functions
     ("<g fill=\"u\\72l(http://x)\" stroke=\"\\75 rl(#a)\"/>" "<g></g>" '(:css-url :css-url))
     ("<g mask=\"image-set(&quot;x.png&quot; 1x)\"/>" "<g></g>" '(:css-url))
     ("<g fill=\"-WebKit-Image-Set('x.png' 1x)\" stroke=\"IMAGE('x.png')\"/>" "<g></g>" '(:css-url :css-url))
     ("<g fill=\"src('x.png')\" aria-label=\"a\\b\"/>" "<g></g>" '(:css-url :css-url))
     ("<g font-family=\"'Image Sans', serif\" fill=\"url(#image)\"/>"
      "<g font-family=\"'Image Sans', serif\" fill=\"url(#image)\"></g>" ())
     ;; namespaces
     ("<g xml:space=\"preserve\" xml:lang=\"en\" xml:base=\"/\"/>"
      "<g xml:space=\"preserve\" xml:lang=\"en\"></g>" ())
     ("<g xml:lang=\"url(x)\"/>" "<g></g>" '(:css-url))
     ("<use xlink:href=\"#a\" xlink:title=\"t\"/>" "<use href=\"#a\"></use>" ())
     ("<use xlink:href=\"http://x\"/>" "<use></use>" '(:external-href))
     ("<use href=\"#a\" xlink:href=\"#b\"/>" "<use href=\"#a\"></use>" ())
     ("<use href=\"#a\" xlink:href=\"http://b\"/>" "<use href=\"#a\"></use>" '(:external-href))
     ("<g xmlns:i=\"urn:i\" i:label=\"x\" xmlns=\"http://www.w3.org/2000/svg\"/>" "<g></g>" ()))
  (ok (equal (list html kinds)
             (let ((out (svg-outcome inner)))
               ;; Compare the inner part only.
               (list (subseq (first out) (length "<svg>") (- (length (first out)) (length "</svg>")))
                     (second out))))
      inner))

(deftest svg-violation-explained
  (let ((c (handler-case (progn (svg-fragment (svg* "<g><script>x</script></g><g onclick=\"y\"/>"))
                                nil)
             (unsafe-svg (c) c))))
    (ok c)
    (ok (= 2 (length (unsafe-svg-decisions c))))
    (destructuring-bind (script onclick) (unsafe-svg-decisions c)
      (ok (eq :forbid (stack-policy:decision-effect script)))
      (ok (string= "inline-script"
                   (stack-policy:policy-rule-id (stack-policy:decision-rule script))))
      (let ((why (stack-policy:policy-proof-text script)))
        (ok (search "inline-script" why) why))
      (let ((why (stack-policy:policy-proof-text onclick)))
        (ok (search "event-handler" why) why)
        (ok (search "event-name" why) why)))))

(deftest accept-decision-explained
  (let* ((file (make-uploaded-file :filename "Score.SVG" :media-type "image/png"
                                   :size 1 :octets (octets 1)))
         (yes (accept-decision file '("image/jpeg" ".svg")))
         (no (accept-decision file '("image/jpeg" ".png"))))
    (ok (eq :permit (stack-policy:decision-effect yes)))
    (ok (string= "accept/.svg" (stack-policy:policy-rule-id (stack-policy:decision-rule yes))))
    (ok (eq :forbid (stack-policy:decision-effect no)))
    (ok (stack-policy:decision-default-p no))
    (ok (accept-decision file '("IMAGE/*")) "type/*, any case")
    (ok (eq :permit (stack-policy:decision-effect (accept-decision file '("IMAGE/*")))))))
