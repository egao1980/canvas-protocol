(in-package #:canvas-protocol/tests)

;;; 0.9.0 (UN, cl-stack#1130): a gallery of every new component through
;;; CSP-VIOLATIONS, PAGE and FREEZE (the 0.9.0 rows of csp-test and
;;; freeze-test; GALLERY in support.lisp holds the 0.8.1 components).

(defun un-gallery ()
  "Every 0.9.0 component and field state, once."
  (stack
   (list
    (heading "Gallery" :level 1)
    (toolbar (list (link "Home" "/home")
                   (separator :orientation :vertical)
                   (link "Site" "https://example.org/")
                   (link "Mail" "mailto:a@example.org")
                   (link "Top" "#top")
                   (link "People" (canvas-link 'people))
                   (icon "star.svg")
                   (icon "star.svg" :label "Starred"))
             :label "Tools")
    (split (list (scroll (tree (list (tree-item "src" :open t
                                                      :children (list (tree-item "a.lisp" :selected t)
                                                                      (tree-item "b.lisp")))
                                     (tree-item "README.md"))
                               :label "Files" :multiple t)
                         :label "Files")
                 (list (image "logo.png" :alt "Logo" :width 32 :height 32)
                       (image (canvas-link 'people) :alt "")
                       (progress :value 3 :max 10 :label "Load")
                       (progress)
                       (separator)
                       (item-list (list "one" (el :b nil "two")))
                       (item-list '("first" "second") :ordered t)))
           :position 30)
    (form (list (slider "vol" :label "Volume" :value 5 :min 0 :max 10 :step 1)
                (switch "dark" :label "Dark" :checked t)
                (radio-group "size" '(("s" . "Small") ("m" . "Medium")) :legend "Size" :value "m"
                                    :error (field-error "size" "Pick a size"))
                (listbox "c" '("r" "g" "b") :label "Colours" :multiple t :value '("r" "b"))
                (combobox "city" '("Oslo" ("ber" . "Bergen")) :label "City" :placeholder "Pick")
                (text-input "q" :label "Query" :read-only t :description "Free text")
                (select-input "k" '("x") :read-only t)
                (checkbox "all" :label "All" :checked :mixed)
                (submit-button "Save"))
          :link (canvas-link 'save) :id "f")
    (status-bar "Ready"))))

(defun data-attribute-names (tree)
  (remove-if-not (lambda (n) (and (> (length n) 5) (string= "data-" n :end2 5)))
                 (attribute-names tree)))

(deftest un-gallery-csp-clean
  (let* ((doc (with-fake () (page (un-gallery))))
         (names (attribute-names doc)))
    (ok (null (csp-violations doc)))
    (ok (null (with-fake () (csp-violations (un-gallery)))) "the component tree itself")
    (ok (notany (lambda (n) (and (>= (length n) 2) (string= "on" n :end2 2))) names) "no on*")
    (ok (notany (lambda (n) (search "hx-on" n)) names))
    (ok (not (member "style" names :test #'string=)) "no style attributes")
    (ok (not (member "class" names :test #'string=)) "classless")
    (ok (= 2 (count "script" (element-names doc) :test #'string=)) "only htmx and its SSE extension")))

(deftest un-gallery-data-vocabulary
  (let ((data (data-attribute-names (with-fake () (page (un-gallery))))))
    ;; the closed vocabulary: the 0.8.1 names and the five 0.9.0 adds
    (ok (subsetp data '("data-layout" "data-gap" "data-columns" "data-align" "data-badge"
                        "data-language" "data-chart" "data-canvas-frozen"
                        "data-scroll" "data-split" "data-pane" "data-position" "data-icon")
                 :test #'string=)
        (format nil "~S" (remove-duplicates data :test #'string=)))
    (dolist (name '("data-scroll" "data-split" "data-pane" "data-position" "data-icon"))
      (ok (member name data :test #'string=) name))))

(deftest un-gallery-page-html
  ;; the pieces a served page carries (URLs from the fake resolver)
  (let ((out (with-fake () (to-html (page (un-gallery))))))
    (dolist (piece '("<h1>Gallery</h1>"
                     "<div role='toolbar' aria-label='Tools'><a href='/home'>Home</a><hr aria-orientation='vertical'>"
                     "<a href='https://example.org/'>Site</a><a href='mailto:a@example.org'>Mail</a><a href='#top'>Top</a>"
                     "<a href='/t/CANVAS-PROTOCOL/TESTS::PEOPLE'>People</a>"
                     "<img data-icon='star.svg' src='/a/star.svg' alt='' aria-hidden='true'><img data-icon='star.svg' src='/a/star.svg' alt='Starred'></div>"
                     "<div data-split='horizontal' data-position='30'><div data-pane=''><div data-scroll='vertical' tabindex='0' role='region' aria-label='Files'><ul role='tree' aria-label='Files' aria-multiselectable='true'>"
                     "<img src='/a/logo.png' alt='Logo' width='32' height='32'><img src='/t/CANVAS-PROTOCOL/TESTS::PEOPLE' alt=''>"
                     "<progress value='3' max='10' aria-label='Load'></progress><progress></progress><hr>"
                     "<ul><li>one</li><li><b>two</b></li></ul><ol><li>first</li><li>second</li></ol>"
                     "<small id='size-error' role='alert'>Pick a size</small></fieldset>"
                     "<footer role='status'>Ready</footer>"))
      (ok (contains (dq piece) out) piece))))

(deftest un-gallery-freezes
  (let ((out (freeze 'un-gallery)))
    ;; no URL is left: IMAGE and ICON lose their src, LINK its href
    (dolist (bad '("http:" "https:" "mailto:" "\"//" "<script" "<link" " hx-" " sse-" "src="
                   "href=\"/" "href=\"h" "href=\"m" "url(" "@import" "/home" "example.org"))
      (ok (not (contains bad out)) (format nil "no ~A" bad)))
    (ok (contains "<body data-canvas-frozen=\"\">" out))
    ;; the elements stay, inert
    (dolist (piece '("<img data-icon='star.svg' alt='' aria-hidden='true'><img data-icon='star.svg' alt='Starred'>"
                     "<img alt='Logo' width='32' height='32'><img alt=''>"
                     "<a>People</a>"
                     "<a href='#top'>Top</a>"
                     "<h1>Gallery</h1>"
                     "<ul role='tree' aria-label='Files' aria-multiselectable='true'><li role='treeitem' aria-expanded='true'><details open=''><summary>src</summary>"
                     "<div data-split='horizontal' data-position='30'><div data-pane=''>"
                     "<input type='range' name='vol' value='5' min='0' max='10' step='1'>"
                     "<input type='checkbox' role='switch' name='dark' value='on' checked=''>"
                     "<datalist id='city-options'><option value='Oslo'>Oslo</option><option value='ber'>Bergen</option></datalist>"
                     "<input type='checkbox' name='all' value='on' aria-checked='mixed'>"
                     "<footer role='status'>Ready</footer>"))
      (ok (contains (dq piece) out) piece))
    (ok (string= out (freeze 'un-gallery)) "deterministic")))
