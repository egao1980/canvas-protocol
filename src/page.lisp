(in-package #:canvas-protocol)

;;; Page, CSP scan, neutralize, freeze.
;;;
;;; PAGE body &key (title "canvas") (lang "en") (stylesheet :link) (htmx t)
;;; -> html-document:
;;;   <!DOCTYPE html><html lang="LANG"><head><meta charset="utf-8">
;;;   <meta name="viewport" content="width=device-width, initial-scale=1">
;;;   [<meta name="htmx-config" content="JSON of +HTMX-CONFIG+">]       (htmx t)
;;;   <title>TITLE</title>
;;;   [<link rel="stylesheet" href="(resolve-asset-url r "canvas.css")">] (:link)
;;;   [<style>(canvas-stylesheet)</style>]                                (:inline)
;;;   [<script src="...htmx.min.js"></script><script src="...htmx-ext-sse.min.js"></script>] (htmx t)
;;;   </head><body>BODY</body></html>
;;; STYLESHEET :link, :inline or NIL. Asset URLs from *CANVAS-RESOLVER*
;;; (NIL resolver -> CANVAS-NO-RESOLVER). The rendered BODY is scanned first:
;;; any CSP-VIOLATIONS -> CANVAS-CSP-ERROR (violations) with restart
;;; STRIP-VIOLATIONS (remove offending elements / attributes and go on).
;;; 0.7.0 (#8): PAGE &key (csp nil): the server's CSP header text, passed to
;;; CSP-VIOLATIONS as :policy (NIL: +CANVAS-CSP+), so a <style nonce> or a
;;; hashed <style> the server allows passes. :stylesheet :inline writes a
;;; head <style> that the body scan does not see; it needs 'unsafe-inline',
;;; a nonce or its hash in the server's style-src.
;;;
;;; 0.2.0 (HX2): PAGE &key (keys nil). KEYS T adds
;;;   <script src="(resolve-asset-url r "canvas-keys.js")"></script>
;;; right after the SSE extension's script (so the head ends with the three
;;; scripts htmx, htmx-ext-sse, canvas-keys). KEYS T with HTMX NIL ->
;;; CANVAS-ERROR (the bindings only make htmx requests); KEYS other than T or
;;; NIL -> CANVAS-ERROR. KEYS NIL leaves the document exactly as in 0.1.
;;; Decision: opt-in, not detected from BODY, because key-bound elements often
;;; arrive later in swapped fragments; an element bound without the script
;;; sends nothing (no "canvas:key" event), so forgetting it fails safe.
;;;
;;; +HTMX-CONFIG+ is an alist in output order in json-protocol's value mapping
;;; (T -> true, NIL -> false, integers). The meta content is
;;; (stack-json:encode +htmx-config+); no JSON encoder of our own
;;; (json-protocol 0.2.2 guarantees alist key order, nested alists included).
;;;
;;; CSP-VIOLATIONS tree &key policy -> list, in document order (TREE is
;;; RENDERed first; a document is scanned whole), of
;;;   (:kind KIND :element "tag" :attribute "name-or-NIL")
;;; KIND: :inline-script (a <script> with text content or without src),
;;; :embed (<iframe> <object> <embed>), :event-handler (on* attribute),
;;; :hx-on (hx-on* / data-hx-on* attribute), :javascript-url (a URL attribute
;;; starting javascript:), :inline-style (style attribute), :eval-trigger
;;; (hx-trigger / data-hx-trigger containing "["), :js-vals (hx-vals starting
;;; "js:", or hx-vars). A <script src> with no content is fine.
;;; 0.7.0 (#8): :inline-style-element (a <style> element, attribute NIL).
;;; POLICY (CSP header text, default +CANVAS-CSP+) decides the style kinds and,
;;; from 0.15.0 (#29), :inline-script, :event-handler and :javascript-url as a
;;; browser does: INLINE CHECKS below. A page's own head <style>
;;; (PAGE :stylesheet :inline, FREEZE) is reported too when a whole document
;;; is scanned: under style-src 'self' the browser blocks it.
;;;
;;; NEUTRALIZE tree -> a fresh tree (the input is not modified) without:
;;; hx-* / data-hx-* / sse-* attributes; <script> <link> <iframe> <object>
;;; <embed> <style> elements; on* and style attributes; src href action
;;; formaction srcset poster xlink:href values unless they start "#" or "data:".
;;; 0.2.0 (HX2): also without data-canvas-keys attributes (a frozen file loads
;;; no script, so the bindings are dead weight).
;;;
;;; FREEZE fn &key args title -> string. FN an fbound symbol or a function
;;; (else CANVAS-ERROR); ARGS a plist (odd -> CANVAS-ERROR). Calls FN with ARGS
;;; under a FREEZE-RESOLVER, renders, NEUTRALIZEs, and returns
;;;   <!DOCTYPE html><html lang="en"><head><meta charset="utf-8">
;;;   <meta name="viewport" content="width=device-width, initial-scale=1">
;;;   <title>TITLE</title><style>(canvas-stylesheet)</style></head>
;;;   <body data-canvas-frozen="">...</body></html>
;;; TITLE default: the lowercased symbol name, or "canvas" for a function object.
;;; htmx is dropped, not disabled (decision: a frozen file has no server).
;;; Byte-deterministic for the same function, args and image state.
;;;
;;; Scripts (0.3.0, canvas-protocol#15). PAGE &key (scripts nil): a list of
;;; entries, each an asset name (ASSET-NAMES: built-in or REGISTER-ASSET) or
;;; (name &key module defer). Each becomes
;;;   <script src="(resolve-asset-url r name)"[ type="module"][ defer=""]></script>
;;; at the end of <head>, after the built-in scripts (htmx, htmx-ext-sse,
;;; canvas-keys), in the given order; written with :htmx nil too (an app
;;; script need not use htmx). A resolver giving NIL for a name skips it, as
;;; for the built-ins. An unknown name -> CANVAS-ASSET-NOT-FOUND; an asset
;;; whose content type is not text/javascript or application/javascript (a
;;; .wasm is fetched by its loader script, never a <script>), a name loaded
;;; twice (built-ins included), a malformed entry or an unknown option ->
;;; CANVAS-ERROR. All checked before the body is rendered. :scripts nil leaves
;;; the document byte-identical to 0.2. Every script is same-origin with src
;;; and no text, so the CSP stays script-src 'self' (a WASM toolkit also needs
;;; 'wasm-unsafe-eval' in the server's policy to compile its module).
;;;
;;; FREEZE &key (scripts nil): decision: opt-in. The same entries, checked the
;;; same way, become <script src="NAME"...></script> after the <style>, NAME
;;; as a relative URL: for a frozen page served as a static file next to its
;;; assets (copy each ASSET-BYTES to that relative path). The body is still
;;; NEUTRALIZEd (no htmx, no URLs, no data-canvas-keys); the scripts work on
;;; the static DOM. :scripts nil -> byte-identical to 0.2: frozen pages run no
;;; script unless asked.

(defparameter +htmx-config+
  '(("allowEval" . nil)
    ("allowScriptTags" . nil)
    ("historyCacheSize" . 0)
    ("includeIndicatorStyles" . nil)
    ("refreshOnHistoryMiss" . t)
    ("selfRequestsOnly" . t))
  "htmx.config for CSP (no eval, no inline styles) and privacy (no history snapshots).")

;;; Tree walking. %COPY-TREE rebuilds a fresh tree (the input is never
;;; modified); ELEMENT-FILTER gets each html-element and returns
;;; (values keep-p attribute-alist).

;;; SAFE-HTML (0.15.0, canvas-protocol#26). A STACK-HTML:SAFE-HTML value, such as what
;;; template-backend-html renders, is an html-node: RENDER passes it on and TO-HTML writes
;;; its markup verbatim. Its maker vouches for the text, not for the CSP, so what scans or
;;; rebuilds a tree (CSP-VIOLATIONS, PAGE, STRIP-VIOLATIONS, NEUTRALIZE, FREEZE) reads the
;;; markup with STACK-HTML:PARSE and treats what it finds as any other node. That needs an
;;; html-protocol backend (html-backend-plump): without one the parser's HTML-ERROR says so,
;;; and nothing goes out unread. Markup with no "<" holds no element and needs none.

(defun %markup-element-p (node)
  "NODE is a SAFE-HTML whose markup may hold an element."
  (and (stack-html:safe-html-p node)
       (find #\< (stack-html:safe-html-string node))))

(defun %markup-nodes (node)
  "The nodes that the markup of the SAFE-HTML NODE stands for."
  (stack-html:html-document-children (stack-html:parse (stack-html:safe-html-string node))))

(defun %copy-tree (tree element-filter &key (keep-comments t))
  (labels ((copy (node)
             (cond ((listp node) (loop for n in node
                                       for c = (copy n)
                                       ;; a SAFE-HTML becomes a list
                                       append (if (listp c) c (list c))))
                   ((stack-html:html-document-p node)
                    (stack-html:make-html-document
                     :children (copy (stack-html:html-document-children node))))
                   ((stack-html:html-element-p node)
                    (multiple-value-bind (keep attributes) (funcall element-filter node)
                      (when keep
                        ;; MAKE-HTML-ELEMENT canonicalises the name (SVG camelCase kept).
                        (stack-html:make-html-element
                         (stack-html:html-element-name node)
                         :attributes attributes
                         :children (copy (stack-html:html-element-children node))))))
                   ((%markup-element-p node) (copy (%markup-nodes node)))
                   ((stack-html:html-text-p node) (%text (stack-html:html-text-data node)))
                   ((stack-html:html-comment-p node)
                    (when keep-comments
                      (make-instance 'stack-html:html-comment
                                     :data (stack-html:html-comment-data node))))
                   ((stack-html:html-doctype-p node)
                    (make-instance 'stack-html:html-doctype
                                   :name (stack-html:html-doctype-name node)))
                   (t node))))
    (copy tree)))

(defun %attribute-pairs (element)
  "ELEMENT's attributes as fresh (name . string) pairs, NAME as
STACK-HTML:CANONICAL-ATTRIBUTE-NAME: lowercased, except SVG camelCase names
(viewBox, preserveAspectRatio, ...), which keep their case. Every CSP and URL
check folds case itself."
  (loop for (name . value) in (stack-html:html-element-attributes element)
        collect (cons (stack-html:canonical-attribute-name name)
                      (if (stringp value) value (princ-to-string value)))))

;;; INLINE CHECKS (0.7.0 styles, #8; 0.15.0 scripts, #29) follow CSP Level 3
;;; (https://www.w3.org/TR/CSP3/), checked against headless Chrome
;;; (tests/fixtures/csp-style, csp-script). POLICY is header text: policies split
;;; at ",", directives at ";", tokens at ASCII whitespace; directive names fold
;;; case and the first of a repeated directive wins. NIL means +CANVAS-CSP+.
;;; What is checked, and by which directive:
;;;   a <style> element (any namespace, empty too)    style-src-elem
;;;   a style attribute                               style-src-attr
;;;   :inline-script                                  script-src-elem
;;;   :event-handler, an on* attribute                script-src-attr
;;;   :javascript-url                                 script-src-elem
;;; Each falls back to style-src / script-src, then default-src; no such directive
;;; allows it. Every policy must allow it (a comma list is several enforced
;;; policies). Source list:
;;;   'unsafe-inline' allows all, unless the list also has a nonce or hash, or for
;;;     scripts 'strict-dynamic';
;;;   'nonce-V' allows an element whose nonce attribute is V (never an attribute;
;;;     never a <script> with "<script" or "<style" in an attribute);
;;;   'sha256-V' / 'sha384-V' / 'sha512-V' (algorithm in any case) allow an
;;;     element whose text content (UTF-8) has that digest, and an attribute
;;;     value or a whole javascript: URL only when the list also has
;;;     'unsafe-hashes'. V is base64 or base64url, padding optional (Chrome
;;;     accepts both);
;;;   anything else ('self', 'none', hosts, unknown keywords) allows nothing inline.
;;; Keywords fold case. The decision is *CSP-INLINE-POLICY* (policy-protocol,
;;; rule rules-and-logic): action the directive or "javascript-url", context facts
;;; (no-directive) (allow-all-inline) (nonce-match) (hash-match) (unsafe-hashes).
;;; POLICY does not decide the other kinds:
;;; - :hx-on, :js-vals, :eval-trigger need eval, which +HTMX-CONFIG+ turns off
;;;   whatever the server's policy says;
;;; - :embed, and where a <script src> may come from.
;;; Two reports are stricter than a browser, as before: a <script> with neither src
;;; nor text, and one with a data type (application/json), count as inline scripts.
;;; 0.8.0 (#30): *CANVAS-CSP* (nodes.lisp) is the default POLICY of
;;; CSP-VIOLATIONS and :csp of PAGE; EL decides <style> elements and style
;;; attributes by it at construction (%CANVAS-CSP-CHECK). EL refuses the script
;;; kinds under every policy.

(defparameter +canvas-csp+ "script-src 'self'; style-src 'self'"
  "The H8d-1 policy CSP-VIOLATIONS and PAGE check style against by default.")

(defun %csp-tokens (string)
  (remove "" (let ((s (substitute-if #\Space (lambda (c) (member c '(#\Tab #\Newline #\Page #\Return)))
                                     string)))
               (%split s #\Space))
          :test #'string=))

(defun %parse-csp (policy)
  "Header text POLICY -> a list of policies, each an alist (directive . tokens)."
  (unless (stringp policy)
    (%canvas-error "a CSP policy must be a string or NIL, not ~S" policy))
  (loop for text in (%split policy #\,)
        collect (let ((directives '()))
                  (dolist (part (%split text #\;) (nreverse directives))
                    (let* ((tokens (%csp-tokens part))
                           (name (and tokens (string-downcase (first tokens)))))
                      (when (and name (not (assoc name directives :test #'string=)))
                        (push (cons name (rest tokens)) directives)))))))

(defun %csp-base64-value-p (value)
  "VALUE is a CSP base64-value: [A-Za-z0-9+/_-]+ then at most two \"=\"."
  (let ((end (length (string-right-trim "=" value))))
    (and (plusp end)
         (<= (- (length value) end) 2)
         (every (lambda (c) (or (%ascii-alnum-p c) (find c "+/-_"))) (subseq value 0 end)))))

(defun %csp-source (token)
  "(values TYPE VALUE) of a source expression: TYPE :unsafe-inline,
:unsafe-hashes, :strict-dynamic, :nonce, :sha256, :sha384, :sha512 or NIL."
  (let ((n (length token)))
    (cond ((string-equal token "'unsafe-inline'") :unsafe-inline)
          ((string-equal token "'unsafe-hashes'") :unsafe-hashes)
          ((string-equal token "'strict-dynamic'") :strict-dynamic)
          ((and (> n 2) (char= #\' (char token 0) (char token (1- n))))
           (let* ((inner (subseq token 1 (1- n)))
                  (dash (position #\- inner))
                  (type (and dash (cdr (assoc (subseq inner 0 dash)
                                              '(("nonce" . :nonce) ("sha256" . :sha256)
                                                ("sha384" . :sha384) ("sha512" . :sha512))
                                              :test #'string-equal))))
                  (value (and type (subseq inner (1+ dash)))))
             (when (and type (%csp-base64-value-p value))
               (values type value)))))))

(defun %csp-digest= (algorithm value source)
  "VALUE (base64 or base64url, padding optional) is the ALGORITHM digest of SOURCE."
  (flet ((norm (s) (substitute #\/ #\_ (substitute #\+ #\- (string-right-trim "=" s)))))
    (string= (norm value)
             (norm (stack-encoding:encode
                    (stack-crypto:digest (stack-encoding:encode-to-octets source :encoding :utf-8)
                                         :algorithm algorithm :backend (%crypto-backend))
                    :encoding :base64)))))

(defun %inline-facts (tokens source nonce script-p)
  "The context facts of one inline check against the source list TOKENS (INLINE CHECKS)."
  (let* ((sources (mapcar (lambda (token) (multiple-value-list (%csp-source token))) tokens))
         (hashes (remove-if-not (lambda (s) (member (first s) '(:sha256 :sha384 :sha512)))
                                sources)))
    (remove nil
            (list (and (assoc :unsafe-inline sources)
                       (not (assoc :nonce sources))
                       (null hashes)
                       (not (and script-p (assoc :strict-dynamic sources)))
                       '("allow-all-inline"))
                  (and (assoc :unsafe-hashes sources) '("unsafe-hashes"))
                  (and nonce
                       (find-if (lambda (s) (and (eq (first s) :nonce) (string= (second s) nonce)))
                                sources)
                       '("nonce-match"))
                  (and (find-if (lambda (s) (%csp-digest= (first s) (second s) source)) hashes)
                       '("hash-match"))))))

(defun %make-csp-inline-policy ()
  (stack-policy:make-policy
   :name "csp-inline" :combining :last-match
   :default '(forbid :id "blocked")
   :rules '((permit :id "no-directive" :when ("no-directive"))
            (permit :id "unsafe-inline" :when ("allow-all-inline"))
            (permit :id "style-nonce" :action "style-src-elem" :when ("nonce-match"))
            (permit :id "style-hash" :action "style-src-elem" :when ("hash-match"))
            (permit :id "style-attribute-hash" :action "style-src-attr"
                    :when (and ("hash-match") ("unsafe-hashes")))
            (permit :id "script-nonce" :action "script-src-elem" :when ("nonce-match"))
            (permit :id "script-hash" :action "script-src-elem" :when ("hash-match"))
            (permit :id "handler-hash" :action "script-src-attr"
                    :when (and ("hash-match") ("unsafe-hashes")))
            (permit :id "url-hash" :action "javascript-url"
                    :when (and ("hash-match") ("unsafe-hashes"))))))

(defparameter *csp-inline-policy* (%make-csp-inline-policy)
  "The decision on an inline style or script as a policy-protocol policy (INLINE CHECKS above).")

(defparameter +csp-inline-directives+
  '(("style-src-elem" "style-src-elem" "style-src" "default-src")
    ("style-src-attr" "style-src-attr" "style-src" "default-src")
    ("script-src-elem" "script-src-elem" "script-src" "default-src")
    ("script-src-attr" "script-src-attr" "script-src" "default-src")
    ("javascript-url" "script-src-elem" "script-src" "default-src"))
  "Action of an inline check -> the CSP3 directives that decide it, the first present one wins.")

(defun %inline-checker (policy)
  "POLICY (header text or NIL) -> a function (action source nonce) -> true when
every policy allows that inline style or script (INLINE CHECKS above)."
  (let ((policies (%parse-csp (or policy +canvas-csp+)))
        (cache (make-hash-table :test #'equal)))
    (lambda (action source nonce)
      (loop with script-p = (not (%prefix-p "style" action))
            for directives in policies
            for tokens = (loop for name in (rest (assoc action +csp-inline-directives+
                                                        :test #'string=))
                                 thereis (assoc name directives :test #'string=))
            for context = (if tokens
                              (%inline-facts (cdr tokens) source nonce script-p)
                              '(("no-directive")))
            always (eq :permit
                       (stack-policy:decision-effect
                        (let ((key (cons action context)))
                          (or (gethash key cache)
                              (setf (gethash key cache)
                                    (stack-policy:evaluate-policy
                                     *csp-inline-policy*
                                     (list :action action :resource "inline"
                                           :context context)))))))))))

(defun %text-content (element)
  "The data of ELEMENT's text children, joined (a <style>'s child text content)."
  (apply #'concatenate 'string
         (loop for child in (stack-html:html-element-children element)
               when (stack-html:html-text-p child)
                 collect (stack-html:html-text-data child))))

(defun %element-nonce (element)
  "ELEMENT's nonce. NIL for a <script> with \"<script\" or \"<style\" in an attribute: CSP3 takes
that for a nonce stolen by unclosed markup before it."
  (unless (and (string= "script" (%node-name (stack-html:html-element-name element)))
               (loop for (name . value) in (%attribute-pairs element)
                       thereis (some (lambda (text)
                                       (or (search "<script" text :test #'char-equal)
                                           (search "<style" text :test #'char-equal)))
                                     (list name value))))
    (stack-html:element-attr element "nonce")))

(defun %csp-element-kind (element check)
  "CSP violation KIND of ELEMENT itself under the inline CHECK, or NIL."
  (flet ((allowed-p (action)
           (funcall check action (%text-content element) (%element-nonce element))))
    (let ((kind (%element-violation element)))
      (cond ((eq kind :inline-script) (if (allowed-p "script-src-elem") nil kind))
            (kind)
            ((and (string= "style" (%node-name (stack-html:html-element-name element)))
                  (not (allowed-p "style-src-elem")))
             :inline-style-element)))))

(defun %csp-attribute-kind (name value check)
  "CSP violation KIND of the attribute NAME = VALUE under the inline CHECK, or NIL."
  (let* ((kind (%attribute-violation name value))
         (action (case kind
                   (:inline-style "style-src-attr")
                   (:event-handler "script-src-attr")
                   (:javascript-url "javascript-url"))))
    (if (and action (funcall check action value nil))
        nil
        kind)))

(defun %canvas-csp-check (action source nonce)
  "The inline check of *CANVAS-CSP* for EL, which makes no inline script under any
policy. Parses the policy per call: EL only asks about a style it would otherwise refuse."
  (and (%prefix-p "style" action)
       (funcall (%inline-checker *canvas-csp*) action source nonce)))

(defun csp-violations (tree &key (policy *canvas-csp*))
  (let ((check (%inline-checker policy))
        (found '()))
    (labels ((walk (node)
               (cond ((listp node) (mapc #'walk node))
                     ((%markup-element-p node) (walk (%markup-nodes node)))
                     ((stack-html:html-document-p node)
                      (mapc #'walk (stack-html:html-document-children node)))
                     ((stack-html:html-element-p node)
                      (let ((name (%node-name (stack-html:html-element-name node)))
                            (kind (%csp-element-kind node check)))
                        (when kind
                          (push (list :kind kind :element name :attribute nil) found))
                        (loop for (attribute . value) in (%attribute-pairs node)
                              for k = (%csp-attribute-kind attribute value check)
                              when k
                                do (push (list :kind k :element name :attribute attribute) found))
                        (mapc #'walk (stack-html:html-element-children node)))))))
      (walk (render tree)))
    (nreverse found)))

(defun %strip-violations (tree &optional policy)
  "Fresh TREE without the elements and attributes CSP-VIOLATIONS reports."
  (let ((check (%inline-checker policy)))
    (%copy-tree tree
                (lambda (element)
                  (if (%csp-element-kind element check)
                      nil
                      (values t (remove-if (lambda (pair)
                                             (%csp-attribute-kind (car pair) (cdr pair) check))
                                           (%attribute-pairs element))))))))

(defparameter +neutralized-elements+ '("script" "link" "iframe" "object" "embed" "style"))

(defparameter +neutralized-url-attributes+
  '("src" "href" "action" "formaction" "srcset" "poster" "xlink:href"))

(defun %offline-url-p (value)
  "A URL a frozen file may keep: a fragment, or a raster-image data: URL."
  (let ((v (%url-scheme-text value)))
    (or (and (plusp (length v)) (char= (char v 0) #\#))
        (some (lambda (prefix)
                (and (%prefix-p prefix v)
                     (> (length v) (length prefix))
                     (find (char v (length prefix)) ";,")))
              '("data:image/png" "data:image/jpeg" "data:image/gif" "data:image/webp")))))

(defun %neutralized-attribute-p (name value)
  (let ((name (string-downcase name)))
    (or (%prefix-p "hx-" name)
        (%prefix-p "data-hx-" name)
        (%prefix-p "sse-" name)
        (%prefix-p "data-sse-" name)
        (string= name "data-canvas-keys")
        (%attribute-violation name value)
        (and (member name +neutralized-url-attributes+ :test #'string=)
             (not (%offline-url-p value))))))

(defun neutralize (tree)
  (%copy-tree (render tree)
              (lambda (element)
                (if (or (member (%node-name (stack-html:html-element-name element))
                                +neutralized-elements+ :test #'string=)
                        (%element-violation element))
                    nil
                    (values t (remove-if (lambda (pair)
                                           (%neutralized-attribute-p (car pair) (cdr pair)))
                                         (%attribute-pairs element)))))
              ;; Comment data is written raw: a frozen file keeps none.
              :keep-comments nil))

;;; Document skeleton shared by PAGE and FREEZE.

(defun %element (name attributes &rest children)
  "A head element built directly (EL refuses <script>; these are our own)."
  (stack-html:make-html-element name :attributes attributes :children children))

(defun %style-element ()
  (let ((css (canvas-stylesheet)))
    ;; <style> text is written raw by html-protocol: refuse a theme that would close it.
    (when (search "</style" css :test #'char-equal)
      (%canvas-error "theme stylesheet ~S contains \"</style\"" *canvas-theme*))
    (%element "style" nil (%text css))))

(defun %document (lang head body &key body-attributes)
  (unless (stringp lang)
    (%canvas-error "lang must be a string: ~S" lang))
  (stack-html:make-html-document
   :children (list (make-instance 'stack-html:html-doctype)
                   (%element "html" (list (cons "lang" lang))
                             (stack-html:make-html-element "head" :children head)
                             (stack-html:make-html-element "body" :attributes body-attributes
                                                                  :children body)))))

(defun %head-start ()
  (list (%element "meta" '(("charset" . "utf-8")))
        (%element "meta" '(("name" . "viewport")
                           ("content" . "width=device-width, initial-scale=1")))))

(defun %keys-script (keys htmx)
  "PAGE's KEYS option -> the list of extra asset names after the SSE script.
See the file header."
  (unless (eq keys t)
    (%canvas-error "page :keys must be T or NIL, not ~S" keys))
  (unless htmx
    (%canvas-error "page :keys t needs :htmx t (the key bindings only send htmx requests)"))
  (list "canvas-keys.js"))

(defun %script-entry (entry)
  "One :scripts entry -> (name module defer). See the file header (Scripts)."
  (multiple-value-bind (name options)
      (cond ((stringp entry) (values entry nil))
            ((and (consp entry) (stringp (car entry)) (%plist-p (cdr entry)))
             (values (car entry) (cdr entry)))
            (t (%canvas-error ":scripts entry must be an asset name or (name &key module defer), not ~S"
                              entry)))
    (loop for (key) on options by #'cddr
          unless (member key '(:module :defer))
            do (%canvas-error ":scripts entry ~S: unknown option ~S (:module, :defer)" entry key))
    (unless (%asset-entry name)
      (error 'canvas-asset-not-found :name name))
    (let ((type (asset-content-type name)))
      (unless (or (%prefix-p "text/javascript" type) (%prefix-p "application/javascript" type))
        (%canvas-error ":scripts asset ~S is ~A, not JavaScript" name type)))
    (list name (and (getf options :module) t) (and (getf options :defer) t))))

(defun %script-entries (scripts loaded)
  "PAGE / FREEZE :scripts -> a list of (name module defer). LOADED: the names
the head already loads (a repeat -> CANVAS-ERROR)."
  (unless (and (listp scripts) (null (cdr (last scripts))))
    (%canvas-error ":scripts must be a list of asset names, not ~S" scripts))
  (let ((entries (mapcar #'%script-entry scripts)))
    (loop for (entry . rest) on entries
          for name = (first entry)
          when (or (member name loaded :test #'string=)
                   (member name rest :key #'first :test #'string=))
            do (%canvas-error ":scripts loads ~S twice" name))
    entries))

(defun %script-element (url module defer)
  (%element "script" (append (list (cons "src" url))
                             (when module (list (cons "type" "module")))
                             (when defer (list (cons "defer" ""))))))

(defun page (body &key (title "canvas") (lang "en") (stylesheet :link) (htmx t) keys scripts
                    (csp *canvas-csp*))
  (let* ((resolver (%resolver))
         (extra-scripts (and keys (%keys-script keys htmx)))
         (app-scripts (and scripts
                           (%script-entries scripts
                                            (and htmx (append '("htmx.min.js" "htmx-ext-sse.min.js")
                                                              extra-scripts))))))
    (unless (member stylesheet '(:link :inline nil))
      (%canvas-error "stylesheet must be :link, :inline or NIL, not ~S" stylesheet))
    (let* ((nodes (%nodes (render body)))
           (violations (csp-violations nodes :policy csp)))
      (when violations
        (restart-case (error 'canvas-csp-error
                             :violations violations
                             :message (format nil "~D CSP violation~:P in the page body"
                                              (length violations)))
          (strip-violations ()
            :report "Remove the offending elements and attributes and go on."
            (setf nodes (%strip-violations nodes csp)))))
      (flet ((asset-element (name make)
               (let ((url (resolve-asset-url resolver name)))
                 (when url (list (funcall make url))))))
        (%document
         lang
         (append (%head-start)
                 (when htmx
                   (list (%element "meta" (list (cons "name" "htmx-config")
                                                (cons "content" (stack-json:encode +htmx-config+))))))
                 (list (el :title nil title))
                 (when (eq stylesheet :link)
                   (asset-element "canvas.css"
                                  (lambda (url)
                                    (%element "link" (list (cons "rel" "stylesheet")
                                                           (cons "href" url))))))
                 (when (eq stylesheet :inline)
                   (list (%style-element)))
                 (when htmx
                   (loop for name in (append '("htmx.min.js" "htmx-ext-sse.min.js")
                                             extra-scripts)
                         append (asset-element name
                                               (lambda (url)
                                                 (%element "script" (list (cons "src" url)))))))
                 (loop for (name module defer) in app-scripts
                       append (asset-element name
                                             (lambda (url) (%script-element url module defer)))))
         nodes)))))

(defun freeze (fn &key args title scripts)
  (unless (or (functionp fn)
              (and fn (symbolp fn) (fboundp fn)
                   (not (macro-function fn)) (not (special-operator-p fn))))
    (%canvas-error "freeze needs a function or an fbound function name: ~S" fn))
  (unless (%plist-p args)
    (%canvas-error "freeze :args must be a plist: ~S" args))
  (let ((title (or title (if (symbolp fn) (string-downcase (symbol-name fn)) "canvas")))
        (app-scripts (and scripts (%script-entries scripts nil)))
        (*canvas-resolver* (make-freeze-resolver)))
    (to-html (%document "en"
                        (append (%head-start)
                                (list (el :title nil title) (%style-element))
                                ;; Relative src = the asset name (FREEZE :scripts, file header).
                                (loop for (name module defer) in app-scripts
                                      collect (%script-element name module defer)))
                        (%nodes (neutralize (apply fn args)))
                        :body-attributes '(("data-canvas-frozen" . ""))))))
