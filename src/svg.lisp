(in-package #:canvas-protocol)

;;; Engine-generated SVG (0.2.0, HX2). A third-party renderer (an engraver, a
;;; diagram layout engine) hands over SVG text. SVG-FRAGMENT turns it into an
;;; html-protocol tree through an allowlist, so RENDER, CSP-VIOLATIONS,
;;; NEUTRALIZE and FREEZE treat it like any other tree. There is no raw-string
;;; escape hatch: nothing reaches the page without passing these rules.
;;;
;;; SVG-FRAGMENT source &key attrs -> one html-protocol element named "svg".
;;;
;;; SOURCE
;;; - a string or an (unsigned-byte 8) vector (UTF-8): parsed with
;;;   (STACK-XML:DECODE source) under the current STACK-XML:*XML-BACKEND*
;;;   (xml-backend-native, a dependency, installs itself when loaded);
;;; - a STACK-XML:XML-DOCUMENT: its root element (DOCUMENT-ROOT-ELEMENT);
;;; - a STACK-XML:XML-ELEMENT: used as is (never modified);
;;; - anything else -> CANVAS-ERROR.
;;; Parse errors are xml-protocol's own conditions (STACK-XML:XML-PARSE-ERROR
;;; and its subclasses), not wrapped. SVG-FRAGMENT establishes no handler and
;;; no restart around the parse. xml-backend-native fetches nothing: a
;;; DOCTYPE with an external identifier (PUBLIC or SYSTEM) and an external
;;; entity declaration signal STACK-XML:XML-ENTITY-ERROR (the backend's
;;; CONTINUE restart only records the identifiers), and a reference to any
;;; entity other than the five predefined ones signals XML-ENTITY-ERROR too: no
;;; entity is ever expanded, so there are no external entities and no
;;; expansion bombs. A DOCTYPE without an external identifier is ignored.
;;; A character reference outside XML 1.0 Char (&#1;, &#7;, ...) signals
;;; STACK-XML:XML-WELL-FORMED-ERROR (xml-backend-native >= 0.1.1).
;;;
;;; ROOT: an element with local name "svg" in +SVG-NAMESPACE+ or in no
;;; namespace (a namespace URI of NIL or ""); otherwise CANVAS-ERROR. Every
;;; element below it must be in the root's namespace (NIL and "" count as the
;;; same); one in any other namespace (an XHTML <div>, an editor's private
;;; element, a no-namespace element under an SVG-namespace root) is a
;;; violation of kind :element.
;;;
;;; ELEMENTS, in document order:
;;; - local name in +SVG-ELEMENTS+ (compared case-sensitively, as XML names
;;;   are) -> kept, named by STACK-HTML:CANONICAL-ELEMENT-NAME, so clipPath,
;;;   linearGradient, textPath keep their case;
;;; - local name in +SVG-DROPPED-ELEMENTS+ ("style" "metadata") -> dropped
;;;   with its subtree, no violation. Decision: a <style> element has no effect
;;;   on a canvas page (the CSP's style-src 'self' ignores it, and NEUTRALIZE
;;;   removes it from frozen files), so dropping it changes nothing the viewer
;;;   sees; style engine output through class and the page stylesheet;
;;; - anything else -> a violation, and nothing inside it is examined:
;;;   "script" :inline-script, "foreignObject" :foreign-object, every other
;;;   name (a, image, animate, set, filter and fe*, iframe, switch, font, ...)
;;;   :element.
;;;
;;; ATTRIBUTES of a kept element, in source order:
;;; - namespace declarations (xmlns, xmlns:*) -> dropped, no violation;
;;; - XML namespace: xml:space and xml:lang kept, under those names; any other
;;;   (xml:base) dropped;
;;; - XLink namespace: xlink:href is checked by the HREF rule and kept under
;;;   the name "href" (SVG 2), so the result needs no xlink declaration; any
;;;   other xlink:* attribute dropped. An element with both href and xlink:href
;;;   keeps href and drops xlink:href (SVG 2 precedence); both are checked;
;;; - any other namespace (an editor's inkscape:*, sodipodi:*) -> dropped;
;;; - no namespace, first rule that applies:
;;;     name starts with "on", any case                 -> :event-handler
;;;     name starts with hx- data-hx- sse- data-sse-
;;;       or data-canvas-, any case (htmx would act on them) -> :htmx-attribute
;;;     in +SVG-DROPPED-ATTRIBUTES+ (style, version, ...) -> dropped, no
;;;       violation (style for the reason <style> is; the rest are inert)
;;;     "href"                                          -> the HREF rule
;;;     in +SVG-ATTRIBUTES+ (case-sensitive), or matching aria-[a-z]+ or
;;;       data-[A-Za-z0-9-]+                            -> kept
;;;     otherwise                                       -> :attribute
;;; - HREF rule: the value is a same-document reference, "#" followed by one or
;;;   more characters none of which is whitespace or a control character;
;;;   otherwise :external-href.
;;; - URL rule, for every value about to be kept: a value with a backslash
;;;   (a CSS escape can spell u\72l( and so on) or with "image(",
;;;   "image-set(" or "src(" (any case, prefixed too: -webkit-image-set(),
;;;   functions that take a URL as a string) -> :css-url (#11). Otherwise,
;;;   when it contains "url(" (any case), the whole value, trimmed of space,
;;;   tab, CR and LF, must be "url(#ID)" ("url(" in any case) with ID as in
;;;   the HREF rule and without ")"; otherwise :css-url. The value is kept as
;;;   given. So fill="url(#grad)", fill="URL(#grad)" and clip-path=" url(#c1) "
;;;   stay; fill="url(https://...)", "url('#a')", "url(#a) red",
;;;   mask="image-set('x.png' 1x)" and aria-label="a\b" do not.
;;; Kept attribute names go through STACK-HTML:CANONICAL-ATTRIBUTE-NAME
;;; (viewBox, preserveAspectRatio, gradientUnits, refX keep their case).
;;; Values are kept as given, except that control characters other than tab,
;;; LF and CR are removed.
;;;
;;; CHILDREN: elements as above; text and CDATA -> html-text, escaped on output
;;; by html-protocol, control characters other than tab, LF and CR removed;
;;; comments and processing instructions dropped (html-protocol writes comment
;;; data raw).
;;;
;;; VIOLATIONS: a list in document order of
;;;   (:kind KIND :element LOCAL-NAME :attribute QNAME-or-NIL)
;;; the CSP-VIOLATIONS shape; for an attribute violation :element is the
;;; element's local name, for an element violation :attribute is NIL. QNAME is
;;; the attribute's name as written in the source ("onclick", "xlink:href").
;;; A non-empty list -> UNSAFE-SVG (a CANVAS-CSP-ERROR; CSP-ERROR-VIOLATIONS
;;; is the list) signalled with ERROR inside the restart STRIP-VIOLATIONS,
;;; which returns the result without the offending elements (with their
;;; subtrees) and attributes.
;;;
;;; ATTRS: a plist with EL's rules (names, values, CSP refusals), applied to
;;; the root after the rules above: a name already on the root gets the new
;;; value in place, a new name is appended, and a NIL value removes the
;;; attribute (so (:width nil :height nil) leaves only viewBox for sizing).
;;;
;;; The result: an html-protocol element tree that CSP-VIOLATIONS finds no
;;; violation in and that NEUTRALIZE keeps unchanged (only "#" references).
;;; Its TO-HTML text is well-formed XML without namespace declarations, and
;;; SVG-FRAGMENT of that text has the same TO-HTML text again, provided no
;;; attribute value holds a tab, LF or CR (an XML parser may normalize those
;;; to spaces). Same input -> same tree.

(defparameter +svg-namespace+ "http://www.w3.org/2000/svg")
(defparameter +xlink-namespace+ "http://www.w3.org/1999/xlink")

(defparameter +svg-elements+
  '("svg" "g" "defs" "symbol" "use" "path" "rect" "circle" "ellipse" "line"
    "polyline" "polygon" "text" "tspan" "textPath" "title" "desc" "clipPath"
    "mask" "marker" "pattern" "linearGradient" "radialGradient" "stop")
  "SVG elements SVG-FRAGMENT keeps: structure, shapes, text, paint servers, clipping.")

(defparameter +svg-dropped-elements+ '("style" "metadata")
  "Elements SVG-FRAGMENT drops (with their subtrees) without a violation.")

(defparameter +svg-attributes+
  '(;; core
    "id" "class" "lang" "role"
    ;; geometry, text layout, coordinate systems
    "x" "y" "x1" "y1" "x2" "y2" "cx" "cy" "r" "rx" "ry" "fx" "fy" "fr"
    "width" "height" "d" "points" "pathLength" "dx" "dy" "rotate"
    "textLength" "lengthAdjust" "startOffset" "method" "spacing" "side" "offset"
    "viewBox" "preserveAspectRatio" "transform"
    "gradientTransform" "gradientUnits" "spreadMethod"
    "patternUnits" "patternContentUnits" "patternTransform"
    "clipPathUnits" "maskUnits" "maskContentUnits"
    "markerWidth" "markerHeight" "markerUnits" "refX" "refY" "orient"
    ;; presentation attributes
    "alignment-baseline" "baseline-shift" "clip" "clip-path" "clip-rule" "color"
    "color-interpolation" "color-rendering" "direction" "display"
    "dominant-baseline" "fill" "fill-opacity" "fill-rule" "font-family"
    "font-size" "font-size-adjust" "font-stretch" "font-style" "font-variant"
    "font-weight" "image-rendering" "letter-spacing" "marker-start" "marker-mid"
    "marker-end" "mask" "opacity" "overflow" "paint-order" "pointer-events"
    "shape-rendering" "stop-color" "stop-opacity" "stroke" "stroke-dasharray"
    "stroke-dashoffset" "stroke-linecap" "stroke-linejoin" "stroke-miterlimit"
    "stroke-opacity" "stroke-width" "text-anchor" "text-decoration"
    "text-rendering" "transform-origin" "unicode-bidi" "vector-effect"
    "visibility" "word-spacing" "writing-mode")
  "No-namespace attributes SVG-FRAGMENT keeps (besides href, aria-* and data-*),
spelled as SVG spells them.")

(defparameter +svg-dropped-attributes+
  '("style" "version" "baseProfile" "zoomAndPan" "contentScriptType"
    "contentStyleType" "enable-background")
  "No-namespace attributes SVG-FRAGMENT drops without a violation.")

;;; Implementation. One parse, then one walk that builds the clean tree and
;;; collects the violations together; STRIP-VIOLATIONS returns that tree. The
;;; allow/deny decisions are made in exactly two places, %SVG-ELEMENT-VERDICT
;;; and %SVG-ATTRIBUTE-VERDICT, through the policies built from the tables
;;; above (THE POLICIES); the walker
;;; only carries them out. Nothing from the input is interned, and output
;;; names come only from the tables, "href", "xml:space" / "xml:lang", or the
;;; aria-* / data-* patterns.

(defparameter +xml-namespace+ "http://www.w3.org/XML/1998/namespace")
(defparameter +xmlns-namespace+ "http://www.w3.org/2000/xmlns/")

(defparameter +svg-htmx-prefixes+ '("hx-" "data-hx-" "sse-" "data-sse-" "data-canvas-")
  "No-namespace attribute prefixes (any case) htmx or canvas-keys.js would act on.")

(defparameter +svg-kept-controls+ (coerce '(#\Tab #\Newline #\Return) 'string)
  "The control characters kept in SVG text and attribute values.")

(defun %svg-ns (uri)
  "URI with \"\" folded to NIL: both mean no namespace."
  (and uri (plusp (length uri)) uri))

(defun %white-space-char-p (char)
  "CHAR is Unicode White_Space."
  (let ((code (char-code char)))
    (or (<= 9 code 13) (= code 32) (= code 133) (= code 160) (= code 5760)
        (<= 8192 code 8202) (= code 8232) (= code 8233) (= code 8239) (= code 8287)
        (= code 12288))))

(defun %svg-fragment-ref-p (value &optional (start 0) (end (length value)))
  "The HREF rule on VALUE[START,END): \"#\" followed by one or more characters,
none of them whitespace or a control character."
  (and (> (- end start) 1)
       (char= (char value start) #\#)
       (loop for i from (1+ start) below end
             never (let ((c (char value i)))
                     (or (%control-char-p c) (%white-space-char-p c))))))

(defparameter +svg-url-functions+ '("image(" "image-set(" "src(")
  "CSS functions (any case, also under a prefix such as -webkit-) that name a
URL with a string, no url( needed: a value holding one fails the URL rule.")

(defun %svg-url-ok-p (value)
  "The URL rule: VALUE has no backslash and none of +SVG-URL-FUNCTIONS+ (any
case), and either no \"url(\" (any case) or, trimmed of space, tab, CR and LF,
is url(#ID), ID as in the HREF rule and without \")\"."
  (and (not (find #\\ value))
       (notany (lambda (f) (search f value :test #'char-equal)) +svg-url-functions+)
       (or (null (search "url(" value :test #'char-equal))
           (let* ((v (string-trim '(#\Space #\Tab #\Return #\Newline) value))
                  (close (1- (length v))))
             (and (> close 4)
                  (%prefix-p "url(" v)
                  (char= (char v close) #\))
                  (%svg-fragment-ref-p v 4 close)
                  (not (find #\) v :start 4 :end close)))))))

(defun %svg-name-p (name prefix rest-ok)
  "NAME is PREFIX (case-sensitive) followed by one or more characters satisfying REST-OK."
  (let ((n (length prefix)))
    (and (> (length name) n)
         (string= prefix name :end2 n)
         (loop for i from n below (length name)
               always (funcall rest-ok (char name i))))))

(defun %svg-data-char-p (char)
  (or (%ascii-alnum-p char) (char= char #\-)))

;;; THE POLICIES (0.5.0, #10). Both decisions above are policy-protocol
;;; policies (rule rules-and-logic), built from the tables when this file
;;; loads, so a change to a table needs a reload. Both are :LAST-MATCH: the
;;; last rule (policy order) that applies decides, so the rules run from the
;;; general case to the specific one. A rule id names the verdict: "keep/..."
;;; keeps, "drop/..." drops without a violation, and any other id is the
;;; violation kind up to its first "/" ("inline-script" -> :INLINE-SCRIPT,
;;; "external-href/xlink" -> :EXTERNAL-HREF). When no rule applies the named
;;; default decides: a forbid with id "element" or "attribute".
;;;
;;; *SVG-ELEMENT-POLICY*: action "element", resource the local name, context
;;;   (foreign-namespace) when the element is not in the root's namespace.
;;; *SVG-ATTRIBUTE-POLICY*: action "attribute", resource the local name
;;;   (the qualified name for xmlns and other-namespace attributes), context:
;;;   (namespace K)  K one of none, xmlns, xml, xlink, other (the first that
;;;                  fits, in the order of the ATTRIBUTES list above);
;;;   (event-name) (htmx-name)    the no-namespace name prefixes above;
;;;   (aria-name) (data-name)     the aria-* / data-* patterns;
;;;   (href-ok)                   the value passes the HREF rule;
;;;   (url-ok)                    it passes the URL rule, as parsed and as kept;
;;;   (plain-href)                the element also has a no-namespace href.
;;;   Each keep rule has a "css-url/..." twin with the same pattern and
;;;   (not (url-ok)): the URL rule applies to every value about to be kept.
;;; UNSAFE-SVG-DECISIONS: the policy-protocol DECISION of each violation, in
;;; the VIOLATIONS order; POLICY-PROOF-TEXT of one says why.

(defun %svg-keep-rules (id resource condition)
  "A keep rule and its css-url twin."
  (list `(permit :id ,(%str "keep/" id) :action "attribute" :resource ,resource
                 :when ,condition)
        `(forbid :id ,(%str "css-url/" id) :action "attribute" :resource ,resource
                 :when (and ,condition (not ("url-ok"))))))

(defun %make-svg-element-policy ()
  (stack-policy:make-policy
   :name "svg-elements" :combining :last-match
   :default '(forbid :id "element")
   :rules (append
           (loop for name in +svg-elements+
                 collect `(permit :id ,(%str "keep/" name) :action "element"
                                  :resource (:exact ,name)))
           (loop for name in +svg-dropped-elements+
                 collect `(forbid :id ,(%str "drop/" name) :action "element"
                                  :resource (:exact ,name)))
           '((forbid :id "inline-script" :action "element" :resource (:exact "script"))
             (forbid :id "foreign-object" :action "element"
                     :resource (:exact "foreignObject"))
             (forbid :id "element/namespace" :action "element"
                     :when ("foreign-namespace"))))))

(defun %make-svg-attribute-policy ()
  (flet ((ns (k) `("namespace" ,k)))
    (stack-policy:make-policy
     :name "svg-attributes" :combining :last-match
     :default '(forbid :id "attribute")
     :rules
     (append
      ;; no namespace
      (loop for name in +svg-attributes+
            append (%svg-keep-rules name `(:exact ,name) (ns "none")))
      (%svg-keep-rules "aria" "*" `(and ,(ns "none") ("aria-name")))
      (%svg-keep-rules "data" "*" `(and ,(ns "none") ("data-name")))
      (%svg-keep-rules "href" '(:exact "href") (ns "none"))
      `((forbid :id "external-href" :action "attribute" :resource (:exact "href")
                :when (and ,(ns "none") (not ("href-ok")))))
      (loop for name in +svg-dropped-attributes+
            collect `(forbid :id ,(%str "drop/" name) :action "attribute"
                             :resource (:exact ,name) :when ,(ns "none")))
      `((forbid :id "htmx-attribute" :action "attribute"
                :when (and ,(ns "none") ("htmx-name")))
        (forbid :id "event-handler" :action "attribute"
                :when (and ,(ns "none") ("event-name")))
        ;; XML namespace
        (forbid :id "drop/xml" :action "attribute" :when ,(ns "xml")))
      (%svg-keep-rules "xml-space" '(:exact "space") (ns "xml"))
      (%svg-keep-rules "xml-lang" '(:exact "lang") (ns "xml"))
      ;; XLink: checked, then a plain href wins (SVG 2)
      `((forbid :id "drop/xlink" :action "attribute" :when ,(ns "xlink")))
      (%svg-keep-rules "xlink-href" '(:exact "href") (ns "xlink"))
      `((forbid :id "drop/xlink-href-shadowed" :action "attribute" :resource (:exact "href")
                :when (and ,(ns "xlink") ("plain-href")))
        (forbid :id "external-href/xlink" :action "attribute" :resource (:exact "href")
                :when (and ,(ns "xlink") (not ("href-ok"))))
        ;; namespace declarations, other namespaces
        (forbid :id "drop/xmlns" :action "attribute" :when ,(ns "xmlns"))
        (forbid :id "drop/other-namespace" :action "attribute" :when ,(ns "other")))))))

(defparameter *svg-element-policy* (%make-svg-element-policy)
  "The element allowlist as a policy-protocol policy (THE POLICIES above).")

(defparameter *svg-attribute-policy* (%make-svg-attribute-policy)
  "The attribute allowlist as a policy-protocol policy (THE POLICIES above).")

(defparameter +svg-violation-kinds+
  '(("inline-script" . :inline-script)
    ("foreign-object" . :foreign-object)
    ("element" . :element)
    ("event-handler" . :event-handler)
    ("htmx-attribute" . :htmx-attribute)
    ("attribute" . :attribute)
    ("external-href" . :external-href)
    ("css-url" . :css-url))
  "Rule-id head -> violation kind (UNSAFE-SVG). A fixed table: nothing is
interned or looked up by name, so the verdict does not depend on what the
image has interned (#33).")

(defun %svg-decision-verdict (decision)
  "DECISION's verdict: :keep, :drop or the violation kind its rule id names."
  (let* ((id (stack-policy:policy-rule-id (stack-policy:decision-rule decision)))
         (head (subseq id 0 (position #\/ id))))
    (cond ((string= head "keep") :keep)
          ((string= head "drop") :drop)
          (t (or (cdr (assoc head +svg-violation-kinds+ :test #'string=))
                 (%canvas-error "svg-fragment: unknown policy verdict ~S" id))))))

(defun %svg-decide (policy action resource context cache)
  "POLICY's decision for one request, remembered in CACHE (one SVG-FRAGMENT call)."
  (let ((key (list* action resource context)))
    (or (gethash key cache)
        (setf (gethash key cache)
              (stack-policy:evaluate-policy
               policy (list :action action :resource resource :context context))))))

(defun %svg-element-verdict (element root-ns cache)
  "The allowlist's decision on the xml-element ELEMENT below a root in ROOT-NS:
(values VERDICT DECISION), VERDICT :keep, :drop (with its subtree, no
violation) or a violation kind."
  (let ((decision (%svg-decide
                   *svg-element-policy* "element"
                   (stack-xml:xml-element-local-name element)
                   (unless (equal (%svg-ns (stack-xml:xml-element-namespace-uri element))
                                  root-ns)
                     '(("foreign-namespace")))
                   cache)))
    (values (%svg-decision-verdict decision) decision)))

(defun %svg-plain-href-p (attribute)
  "ATTRIBUTE is a no-namespace href."
  (and (null (%svg-ns (stack-xml:xml-attribute-namespace-uri attribute)))
       (string= (stack-xml:xml-qname attribute) "href")))

(defun %svg-attribute-namespace (ns prefix local)
  "The (namespace K) fact's K for an attribute (THE POLICIES)."
  (cond ((or (equal ns +xmlns-namespace+) (equal prefix "xmlns")
             (and (null prefix) (equal local "xmlns")))
         "xmlns")
        ((or (equal ns +xml-namespace+) (equal prefix "xml")) "xml")
        ((equal ns +xlink-namespace+) "xlink")
        (ns "other")
        (t "none")))

(defun %svg-attribute-verdict (attribute plain-href-p cache)
  "The allowlist's decision on ATTRIBUTE (an xml-attribute of a kept element):
(values VERDICT OUTPUT-NAME OUTPUT-VALUE DECISION), VERDICT :keep, :drop (no
violation) or a violation kind; the name and value only for :keep.
PLAIN-HREF-P: the element also has a no-namespace href."
  (let* ((ns (%svg-ns (stack-xml:xml-attribute-namespace-uri attribute)))
         (prefix (stack-xml:xml-attribute-prefix attribute))
         (local (stack-xml:xml-attribute-local-name attribute))
         (qname (stack-xml:xml-qname attribute))
         (value (stack-xml:xml-attribute-value attribute)))
    (unless (stringp value)
      (%canvas-error "svg-fragment: the value of ~A must be a string, not ~S" qname value))
    (let* ((kind (%svg-attribute-namespace ns prefix local))
           (kept (%remove-controls value +svg-kept-controls+))
           (context
             (remove nil
                     (list (list "namespace" kind)
                           (and (%prefix-p "on" qname) '("event-name"))
                           (and (some (lambda (p) (%prefix-p p qname)) +svg-htmx-prefixes+)
                                '("htmx-name"))
                           (and (%svg-name-p qname "aria-" #'%ascii-lower-p) '("aria-name"))
                           (and (%svg-name-p qname "data-" #'%svg-data-char-p) '("data-name"))
                           (and (%svg-fragment-ref-p value) '("href-ok"))
                           (and (%svg-url-ok-p value)
                                (or (eq kept value) (%svg-url-ok-p kept))
                                '("url-ok"))
                           (and plain-href-p '("plain-href")))))
           (decision (%svg-decide *svg-attribute-policy* "attribute"
                                  (if (member kind '("xml" "xlink") :test #'string=)
                                      local
                                      qname)
                                  context cache))
           (verdict (%svg-decision-verdict decision)))
      (if (eq verdict :keep)
          (values :keep
                  (cond ((string= kind "xml") (%str "xml:" local))
                        ((string= kind "xlink") "href")
                        (t qname))
                  kept
                  decision)
          (values verdict nil nil decision)))))

(defun %svg-text (string)
  (%text (%remove-controls string +svg-kept-controls+)))

(defun %svg-attrs (attrs)
  "ATTRS with EL's rules -> list of (name . string-or-NIL); NIL means remove.
Not %ATTR-ALIST, which drops NIL values."
  (unless (%plist-p attrs)
    (%canvas-error "svg-fragment :attrs must be a plist: ~S" attrs))
  (loop for (key value) on attrs by #'cddr
        for name = (%attr-name key)
        for string = (%attr-value name value)
        do (let ((kind (and string (%attribute-violation name string))))
             (when kind (%csp-error kind "svg" name)))
        collect (cons name string)))

(defun %svg-apply-attrs (pairs attrs)
  "PAIRS (fresh conses) with ATTRS applied: an existing name gets the new value in
place, a new name is appended, a NIL value removes the attribute."
  (dolist (attr attrs pairs)
    (destructuring-bind (name . value) attr
      (let ((cell (assoc name pairs :test #'string-equal)))
        (cond ((null value) (setf pairs (remove name pairs :key #'car :test #'string-equal)))
              (cell (setf (cdr cell) value))
              (t (setf pairs (append pairs (list (cons name value))))))))))

(defun %svg-convert (root attrs)
  "ROOT (the checked <svg> xml-element) -> (values html-element violations decisions), in one
walk in document order. ATTRS (from %SVG-ATTRS) are applied to the root."
  (let ((root-ns (%svg-ns (stack-xml:xml-element-namespace-uri root)))
        (found '())
        (decisions '())
        (cache (make-hash-table :test #'equal)))
    (labels ((violation (kind element attribute decision)
               (push (list :kind kind :element element :attribute attribute) found)
               (push decision decisions))
             (kept-attributes (node element)
               (let* ((attributes (stack-xml:xml-element-attributes node))
                      (plain-href-p (some #'%svg-plain-href-p attributes))
                      (kept '()))
                 (dolist (a attributes (nreverse kept))
                   (multiple-value-bind (verdict name value decision)
                       (%svg-attribute-verdict a plain-href-p cache)
                     (case verdict
                       (:keep (let ((name (stack-html:canonical-attribute-name name)))
                                ;; Equal after canonicalization (data-a, data-A): the
                                ;; first wins, so the output stays well-formed.
                                (unless (assoc name kept :test #'string=)
                                  (push (cons name value) kept))))
                       (:drop)
                       (t (violation verdict element (stack-xml:xml-qname a) decision)))))))
             (element (node ops)
               (let ((name (stack-xml:xml-element-local-name node)))
                 ;; Arguments evaluate left to right: attributes before children.
                 (stack-html:make-html-element
                  name
                  :attributes (%svg-apply-attrs (kept-attributes node name) ops)
                  :children (children node))))
             (child (node)
               (typecase node
                 (stack-xml:xml-element
                  (multiple-value-bind (verdict decision) (%svg-element-verdict node root-ns cache)
                    (case verdict
                      (:keep (element node nil))
                      (:drop nil)
                      (t (violation verdict (stack-xml:xml-element-local-name node) nil decision)
                         nil))))          ; the subtree is not examined
                 (stack-xml:xml-text (%svg-text (stack-xml:xml-text-data node)))
                 (stack-xml:xml-cdata (%svg-text (stack-xml:xml-cdata-data node)))
                 ((or stack-xml:xml-comment stack-xml:xml-pi) nil)
                 (t (%canvas-error "svg-fragment: unsupported XML node ~(~A~)" (type-of node)))))
             (children (node)
               (loop for c in (stack-xml:xml-element-children node)
                     for out = (child c)
                     when out collect out)))
      (let ((tree (element root attrs)))
        (values tree (nreverse found) (nreverse decisions))))))

(defun %svg-root (source)
  "SOURCE -> its <svg> root xml-element, checked. Strings and octets are parsed
with no handler around STACK-XML:DECODE."
  (let ((root (typecase source
                ((or string (vector (unsigned-byte 8)))
                 (stack-xml:document-root-element (stack-xml:decode source)))
                (stack-xml:xml-document (stack-xml:document-root-element source))
                (stack-xml:xml-element source)
                (t (%canvas-error "svg-fragment needs SVG text, UTF-8 octets, an xml-document or an xml-element, not a ~(~A~)"
                                  (type-of source))))))
    (unless (and (stack-xml:xml-element-p root)
                 (equal (stack-xml:xml-element-local-name root) "svg")
                 (member (%svg-ns (stack-xml:xml-element-namespace-uri root))
                         (list nil +svg-namespace+) :test #'equal))
      (%canvas-error "svg-fragment: the root must be an <svg> element in the SVG namespace or in none"))
    root))

(defun svg-fragment (source &key attrs)
  "SOURCE (SVG text, UTF-8 octets, or an xml-protocol document / element) ->
an html-protocol <svg> element through the allowlist. See the file header."
  (let* ((attrs (%svg-attrs attrs))     ; before the parse, the expensive step
         (root (%svg-root source)))
    (multiple-value-bind (tree violations decisions) (%svg-convert root attrs)
      (if violations
          (restart-case
              (error 'unsafe-svg
                     :violations violations
                     :decisions decisions
                     :message (destructuring-bind (&key kind element attribute) (first violations)
                                (format nil "~D SVG allowlist violation~:P, the first ~(~A~) in <~A>~@[ attribute ~A~]"
                                        (length violations) kind element attribute)))
            (strip-violations ()
              :report "Drop the offending SVG elements and attributes and go on."
              tree))
          tree))))
