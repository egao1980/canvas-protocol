(in-package #:canvas-protocol/tests)

;;; 0.9.0 (UN, cl-stack#1130): the leaves and containers of the wider
;;; vocabulary. Exact HTML through TO-HTML and every constructor check.
;;; Attribute order everywhere: id, the component's own attributes, :attrs.

(defvar *un-sink* nil
  "Receives a constructor's value inside SIGNALS, so the call cannot be dropped as unused.")

(defun dq (string)
  "STRING with every ' turned into \": expected HTML is written with single quotes."
  (substitute #\" #\' string))

(defun inert (object)
  "TO-HTML under the freeze resolver: every canvas and asset URL resolves to NIL."
  (let ((*canvas-resolver* (make-freeze-resolver)))
    (to-html object)))

(defmacro html= (expected object)
  "OBJECT's HTML under the fake resolver is EXPECTED (written with single quotes)."
  `(let ((actual (html ,object)))
     (ok (string= (dq ,expected) actual) actual)))

;;; Leaves

(deftest-parametrize heading-html
    ((expected component)
     ("<h2>Title</h2>" (heading "Title"))
     ("<h1 id='top' lang='en'>A &amp; B</h1>"
      (heading "A & B" :level 1 :id "top" :attrs '(:lang "en")))
     ("<h3>x</h3>" (heading "x" :level 3))
     ("<h6>x</h6>" (heading "x" :level 6)))
  (html= expected component))

(deftest-parametrize separator-html
    ((expected component)
     ("<hr>" (separator))
     ("<hr lang='en'>" (separator :orientation :horizontal :attrs '(:lang "en")))
     ("<hr id='sep' aria-orientation='vertical'>" (separator :orientation :vertical :id "sep")))
  (html= expected component))

(deftest-parametrize progress-html
    ((expected component)
     ;; no VALUE: indeterminate; MAX 1 is not printed
     ("<progress></progress>" (progress))
     ("<progress max='10'></progress>" (progress :max 10))
     ("<progress value='0'></progress>" (progress :value 0))
     ("<progress value='1'></progress>" (progress :value 1))
     ;; numbers as NUMBER-INPUT prints them
     ("<progress value='0.5'></progress>" (progress :value 0.5))
     ("<progress value='0.25'></progress>" (progress :value 1/4))
     ("<progress value='2.5' max='2.5'></progress>" (progress :value 2.5 :max 2.5))
     ("<progress id='p' value='3' max='10' aria-label='Load' lang='en'></progress>"
      (progress :value 3 :max 10 :label "Load" :id "p" :attrs '(:lang "en"))))
  (html= expected component))

(deftest-parametrize progress-max-one-is-not-printed
    ((expected component)
     ;; MAX is printed unless (= max 1): 1.0 and 1 alike
     ("<progress></progress>" (progress :max 1.0))
     ("<progress value='0.5'></progress>" (progress :value 0.5 :max 1.0))
     ("<progress value='1.0'></progress>" (progress :value 1.0 :max 1.0d0))
     ("<progress value='1' max='2.0'></progress>" (progress :value 1 :max 2.0)))
  (html= expected component))

(deftest-parametrize image-html
    ((expected component)
     ;; an asset name goes through RESOLVE-ASSET-URL (the fake: /a/<name>)
     ("<img src='/a/logo.png' alt='Logo'>" (image "logo.png" :alt "Logo"))
     ("<img id='i' src='/a/logo.png' alt='' width='32' height='16' lang='en'>"
      (image "logo.png" :alt "" :width 32 :height 16 :id "i" :attrs '(:lang "en")))
     ;; a canvas-link goes through LINK-URL
     ("<img src='/t/CANVAS-PROTOCOL/TESTS::PEOPLE?sort=age' alt='A &lt; B'>"
      (image (canvas-link 'people :sort "age") :alt "A < B")))
  (html= expected component))

(deftest image-source-is-any-asset-name
  ;; a string SOURCE is an asset name as given: any non-empty string, with no
  ;; ASSET-NAME-P check (ICON has that check, IMAGE does not)
  (ok (not (asset-name-p "a b.png")))
  (ok (string= (dq "<img src='/a/a b.png' alt=''>") (html (image "a b.png" :alt ""))))
  (ok (string= (dq "<img src='/a/img/logo.png' alt='Logo'>")
               (html (image "img/logo.png" :alt "Logo"))))
  ;; a NIL URL from the resolver leaves src out
  (ok (string= (dq "<img alt=''>") (inert (image "a b.png" :alt ""))))
  ;; the empty string is no asset name
  (ok (signals (setf *un-sink* (image "" :alt "")) 'canvas-error)))

(deftest-parametrize icon-html
    ((expected component)
     ("<img data-icon='star.svg' src='/a/star.svg' alt='' aria-hidden='true'>" (icon "star.svg"))
     ("<img id='i' data-icon='star.svg' src='/a/star.svg' alt='Starred' lang='en'>"
      (icon "star.svg" :label "Starred" :id "i" :attrs '(:lang "en"))))
  (html= expected component))

(deftest-parametrize link-html
    ((expected component)
     ("<a href='/home'>Home</a>" (link "Home" "/home"))
     ("<a id='l' href='#top' rel='next'>A&lt;B</a>"
      (link "A<B" "#top" :id "l" :attrs '(:rel "next")))
     ("<a href='https://example.org/a?b=1&amp;c=2'>x</a>" (link "x" "https://example.org/a?b=1&c=2"))
     ("<a href='http://example.org/'>x</a>" (link "x" "http://example.org/"))
     ("<a href='mailto:a@example.org'>x</a>" (link "x" "mailto:a@example.org"))
     ("<a href='/t/CANVAS-PROTOCOL/TESTS::PEOPLE?sort=age'>People</a>"
      (link "People" (canvas-link 'people :sort "age"))))
  (html= expected component))

(deftest-parametrize item-list-html
    ((expected component)
     ("<ul></ul>" (item-list nil))
     ("<ul><li>a</li><li>b &amp; c</li></ul>" (item-list '("a" "b & c")))
     ("<ol id='steps' lang='en'><li>a</li><li>2</li></ol>"
      (item-list '("a" 2) :ordered t :id "steps" :attrs '(:lang "en")))
     ;; each item is anything RENDER accepts and gets its own <li>: a node,
     ;; a component, a list (one <li> for the whole list)
     ("<ul><li><p>a</p></li><li><span data-badge='ok'>up</span></li><li>x<b>y</b></li></ul>"
      (item-list (list (el :p nil "a") (badge "up" :status :ok) (list "x" (el :b nil "y")))))
     ("<ul><li>top<ul><li>nested</li></ul></li></ul>"
      (item-list (list (list "top" (item-list '("nested")))))))
  (html= expected component))

(deftest leaves-without-a-url
  ;; A URL that resolves to NIL leaves the attribute out; the element stays.
  (ok (string= (dq "<img alt='Logo'>") (inert (image "logo.png" :alt "Logo"))))
  (ok (string= (dq "<img alt='Chart' width='32'>")
               (inert (image (canvas-link 'people) :alt "Chart" :width 32))))
  (ok (string= (dq "<img data-icon='star.svg' alt='' aria-hidden='true'>") (inert (icon "star.svg"))))
  (ok (string= (dq "<img data-icon='star.svg' alt='Starred'>")
               (inert (icon "star.svg" :label "Starred"))))
  (ok (string= "<a>People</a>" (inert (link "People" (canvas-link 'people)))))
  ;; a string target is not resolved: it is the href as given
  (ok (string= (dq "<a href='/home'>Home</a>") (inert (link "Home" "/home")))))

(deftest-parametrize leaf-checks
    ((what thunk)
     ("heading level 0" (lambda () (heading "x" :level 0)))
     ("heading level 7" (lambda () (heading "x" :level 7)))
     ("heading level 2.0" (lambda () (heading "x" :level 2.0)))
     ("heading level \"2\"" (lambda () (heading "x" :level "2")))
     ("heading level NIL" (lambda () (heading "x" :level nil)))
     ("heading id not a string" (lambda () (heading "x" :id 42)))
     ("separator orientation" (lambda () (separator :orientation :diagonal)))
     ("progress value below 0" (lambda () (progress :value -1)))
     ("progress value above the default max" (lambda () (progress :value 2)))
     ("progress value above max" (lambda () (progress :value 11 :max 10)))
     ("progress value not a real" (lambda () (progress :value "1")))
     ("progress max 0" (lambda () (progress :max 0)))
     ("progress max negative" (lambda () (progress :max -1)))
     ("progress max not a real" (lambda () (progress :max "10")))
     ("progress max NIL" (lambda () (progress :max nil)))
     ("image without alt" (lambda () (image "logo.png")))
     ("image alt not a string" (lambda () (image "logo.png" :alt 42)))
     ("image source a number" (lambda () (image 42 :alt "")))
     ("image source NIL" (lambda () (image nil :alt "")))
     ("image width 0" (lambda () (image "logo.png" :alt "" :width 0)))
     ("image width 1.5" (lambda () (image "logo.png" :alt "" :width 1.5)))
     ("image height negative" (lambda () (image "logo.png" :alt "" :height -1)))
     ("image height a string" (lambda () (image "logo.png" :alt "" :height "16")))
     ("icon name with a space" (lambda () (icon "a b")))
     ("icon name with .." (lambda () (icon "../x")))
     ("icon name empty" (lambda () (icon "")))
     ("icon name a number" (lambda () (icon 42)))
     ("icon name NIL" (lambda () (icon nil)))
     ("link javascript:" (lambda () (link "x" "javascript:alert(1)")))
     ("link JavaScript:" (lambda () (link "x" "JavaScript:alert(1)")))
     ("link other scheme" (lambda () (link "x" "ftp://example.org/")))
     ("link data:" (lambda () (link "x" "data:text/html,x")))
     ("link relative path" (lambda () (link "x" "home")))
     ("link empty" (lambda () (link "x" "")))
     ("link a number" (lambda () (link "x" 42)))
     ("link NIL" (lambda () (link "x" nil)))
     ("item-list items a string" (lambda () (item-list "ab")))
     ("item-list items a number" (lambda () (item-list 42))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

(deftest leaf-attrs-follow-el
  ;; :attrs follow EL's rules at construction, as on every component.
  (ok (signals (setf *un-sink* (heading "x" :attrs '(:onclick "x"))) 'canvas-csp-error))
  (ok (signals (setf *un-sink* (link "x" "/home" :attrs '(:style "color:red"))) 'canvas-csp-error))
  (ok (signals (setf *un-sink* (image "logo.png" :alt "" :attrs '(:onerror "x"))) 'canvas-csp-error)))

(deftest leaves-with-a-missing-option
  ;; 0.15.0 (#39): the checks of what was given, apart from what is missing
  (let ((image (make-instance 'image :source "a.png" :width 3))
        (link (make-instance 'link :label "L" :target nil)))
    (ok (eq image (validate-component image)))
    (ok (eq link (validate-component link)))
    (ok (equal '(:alt) (component-missing-options image)))
    (ok (equal '(:target) (component-missing-options link)))
    (ok (string= (dq "<img src='/a/a.png' width='3'>") (html image)))
    (ok (string= "<a>L</a>" (html link))))
  (ok (null (component-missing-options (image "a.png" :alt ""))))
  (ok (null (component-missing-options (heading "H"))))
  (dolist (bad (list (make-instance 'image :source "a" :width "x")
                     (make-instance 'image :source "a" :alt 42)
                     (make-instance 'link :label "L" :target nil :id 5)))
    (ok (signals (validate-component bad) 'canvas-error)))
  (ok (equal '("Canvas error: image needs :ALT" "Canvas error: link needs :TARGET")
             (mapcar (lambda (make) (handler-case (funcall make)
                                      (canvas-error (c) (princ-to-string c))))
                     (list (lambda () (image "a.png")) (lambda () (link "L" nil)))))))

(deftest link-to-another-host
  ;; 0.15.0 (#39): "/" is a path of this site
  (dolist (target (list "//host/x" "/\\host" "//" (format nil "/~C/host" #\Tab)
                        (format nil "/~C/host" #\Newline) " /x"))
    (ok (signals (setf *un-sink* (link "x" target)) 'canvas-error) (format nil "~S" target)))
  (dolist (target '("/" "/a//b" "/a\\b" "#//" "https://host//x"))
    (ok (link "x" target) target)))

(deftest empty-description
  ;; 0.15.0 (#39)
  (ok (string= (html (text-input "n")) (html (text-input "n" :description "")))))

(deftest leaf-readers
  (let ((h (heading "T")))
    (ok (typep h 'component))
    (ok (equal "T" (heading-text h)))
    (ok (eql 2 (heading-level h))))
  (ok (eq :horizontal (separator-orientation (separator))))
  (ok (eq :vertical (separator-orientation (separator :orientation :vertical))))
  (let ((p (progress :value 3 :max 10 :label "Load")))
    (ok (eql 3 (progress-value p)))
    (ok (eql 10 (progress-max p)))
    (ok (equal "Load" (progress-label p))))
  (ok (null (progress-value (progress))))
  (ok (eql 1 (progress-max (progress))))
  (let ((i (image "logo.png" :alt "Logo" :width 32 :height 16)))
    (ok (equal "logo.png" (image-source i)))
    (ok (equal "Logo" (image-alt i)))
    (ok (eql 32 (image-width i)))
    (ok (eql 16 (image-height i))))
  (let ((i (icon "star.svg" :label "Starred")))
    (ok (equal "star.svg" (icon-name i)))
    (ok (equal "Starred" (icon-label i))))
  (let ((l (link "Home" "/home")))
    (ok (equal "Home" (link-label l)))
    (ok (equal "/home" (link-target l))))
  (let ((l (item-list '("a" "b") :ordered t)))
    (ok (equal '("a" "b") (item-list-items l)))
    (ok (item-list-ordered-p l)))
  (ok (not (item-list-ordered-p (item-list nil)))))

;;; Containers

(deftest-parametrize toolbar-html
    ((expected component)
     ("<div role='toolbar'><p>a</p><p>b</p></div>" (toolbar (two-ps)))
     ("<div role='toolbar'>x</div>" (toolbar "x" :orientation :horizontal))
     ("<div role='toolbar'></div>" (toolbar nil))
     ("<div id='tb' role='toolbar' aria-label='Tools' aria-orientation='vertical' lang='en'><p>a</p><p>b</p></div>"
      (toolbar (two-ps) :label "Tools" :orientation :vertical :id "tb" :attrs '(:lang "en")))
     ("<div role='toolbar' aria-label='Edit'><button type='submit'>Save</button><hr aria-orientation='vertical'></div>"
      (toolbar (list (submit-button "Save") (separator :orientation :vertical)) :label "Edit")))
  (html= expected component))

(deftest-parametrize status-bar-html
    ((expected component)
     ("<footer role='status'>Ready</footer>" (status-bar "Ready"))
     ("<footer id='sb' role='status' lang='en'><p>a</p><p>b</p></footer>"
      (status-bar (two-ps) :id "sb" :attrs '(:lang "en"))))
  (html= expected component))

(deftest-parametrize scroll-html
    ((expected component)
     ("<div data-scroll='vertical' tabindex='0'><p>a</p><p>b</p></div>" (scroll (two-ps)))
     ("<div data-scroll='horizontal' tabindex='0'>x</div>" (scroll "x" :direction :horizontal))
     ;; a LABEL makes it a named region
     ("<div id='log' data-scroll='both' tabindex='0' role='region' aria-label='Log' lang='en'>x</div>"
      (scroll "x" :direction :both :label "Log" :id "log" :attrs '(:lang "en"))))
  (html= expected component))

(deftest-parametrize split-html
    ((expected component)
     ("<div data-split='horizontal'><div data-pane=''><p>a</p></div><div data-pane=''><p>b</p></div></div>"
      (split (two-ps)))
     ("<div id='sp' data-split='vertical' data-position='30' lang='en'><div data-pane=''>a</div><div data-pane=''>b</div><div data-pane=''>c</div></div>"
      (split '("a" "b" "c") :direction :vertical :position 30 :id "sp" :attrs '(:lang "en")))
     ;; each element of CHILDREN is one pane; an element that is a list is that pane's children
     ("<div data-split='horizontal'><div data-pane=''><p>a</p><p>b</p></div><div data-pane=''>c</div></div>"
      (split (list (two-ps) "c")))
     ("<div data-split='horizontal' data-position='1'><div data-pane=''>a</div><div data-pane=''>b</div></div>"
      (split '("a" "b") :position 1))
     ("<div data-split='horizontal' data-position='99'><div data-pane=''>a</div><div data-pane=''>b</div></div>"
      (split '("a" "b") :position 99)))
  (html= expected component))

(deftest-parametrize container-checks
    ((what thunk)
     ("toolbar orientation" (lambda () (toolbar nil :orientation :diagonal)))
     ("toolbar id not a string" (lambda () (toolbar nil :id 42)))
     ("scroll direction" (lambda () (scroll nil :direction :diagonal)))
     ("split with one pane" (lambda () (split '("a"))))
     ("split with no pane" (lambda () (split nil)))
     ("split children not a list" (lambda () (split "ab")))
     ("split direction" (lambda () (split '("a" "b") :direction :both)))
     ("split position 0" (lambda () (split '("a" "b") :position 0)))
     ("split position 100" (lambda () (split '("a" "b") :position 100)))
     ("split position 1.5" (lambda () (split '("a" "b") :position 1.5)))
     ("split position a string" (lambda () (split '("a" "b") :position "30"))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

(deftest containers-are-container-components
  (let ((children (two-ps)))
    (dolist (c (list (toolbar children) (status-bar children) (scroll children) (split children)))
      (ok (typep c 'container-component) (format nil "~A" (type-of c)))
      (ok (eq children (component-children c)))))
  (let ((tb (toolbar nil :label "Tools" :orientation :vertical)))
    (ok (equal "Tools" (toolbar-label tb)))
    (ok (eq :vertical (toolbar-orientation tb))))
  (ok (eq :horizontal (toolbar-orientation (toolbar nil))))
  (let ((s (scroll nil :direction :both :label "Log")))
    (ok (eq :both (scroll-direction s)))
    (ok (equal "Log" (scroll-label s))))
  (ok (eq :vertical (scroll-direction (scroll nil))))
  (let ((s (split '("a" "b") :direction :vertical :position 30)))
    (ok (eq :vertical (split-direction s)))
    (ok (eql 30 (split-position s))))
  (ok (eq :horizontal (split-direction (split '("a" "b")))))
  (ok (null (split-position (split '("a" "b")))))
  (ok (signals (setf *un-sink* (scroll nil :attrs '(:onscroll "x"))) 'canvas-csp-error)))
