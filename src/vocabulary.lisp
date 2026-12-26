(in-package #:canvas-protocol)

;;; The wider vocabulary (0.9.0, cl-stack#1130): leaves, containers, the tree.
;;; The rules of components.lisp hold: classless semantic HTML, attribute order
;;; id, own attributes, component-attrs; every check is made in the constructor
;;; (VALIDATE-COMPONENT) and signals CANVAS-ERROR. A LABEL that becomes an
;;; attribute (progress, icon, toolbar, scroll, tree) is NIL or a string.
;;; URLs are resolved by RENDER, not by the constructor; one that resolves to
;;; NIL leaves src / href out and the element stays.
;;;
;;; Leaves
;;; heading   <hN>text</hN>; LEVEL an integer 1..6, default 2
;;; separator <hr [aria-orientation="vertical"]>; ORIENTATION :horizontal
;;;           (default) or :vertical
;;; progress  <progress [value="V"] [max="M"] [aria-label="L"]></progress>;
;;;           VALUE NIL (indeterminate) or a real in 0..MAX; MAX a positive real,
;;;           default 1, not printed when (= MAX 1); numbers print as
;;;           NUMBER-INPUT prints them
;;; image     <img [src="URL"] alt="ALT" [width] [height]>; SOURCE an asset name
;;;           (any non-empty string, RESOLVE-ASSET-URL) or a CANVAS-LINK
;;;           (LINK-URL); ALT a string, required ("" for decoration); WIDTH and
;;;           HEIGHT NIL or positive integers
;;; icon      <img data-icon="NAME" [src="URL"] alt="LABEL">, without a LABEL
;;;           alt="" aria-hidden="true"; NAME satisfies ASSET-NAME-P
;;; link      <a [href="URL"]>label</a>; TARGET a CANVAS-LINK, or a string (the
;;;           href as given) that *LINK-TARGET-POLICY* permits: it starts with
;;;           "http://", "https://", "mailto:", "/" or "#" (case-sensitive), and
;;;           not with "//" or "/\" (another host), with no tab, newline or leading
;;;           blank; anything else, "javascript:" too -> CANVAS-ERROR
;;; item-list <ul><li>item</li>...</ul>, <ol> when ORDERED; ITEMS a list, each
;;;           item anything RENDER accepts (an item that is a list is one <li>)
;;;
;;; Containers
;;; toolbar    <div role="toolbar" [aria-label="L"] [aria-orientation="vertical"]>
;;;            children</div>; ORIENTATION as for separator
;;; status-bar <footer role="status">children</footer>
;;; scroll     <div data-scroll="vertical|horizontal|both" tabindex="0"
;;;            [role="region" aria-label="L"]>children</div>; DIRECTION :vertical
;;;            (default), :horizontal or :both
;;; split      <div data-split="horizontal|vertical" [data-position="P"]>
;;;              <div data-pane="">child</div>...</div>; CHILDREN a list of at
;;;            least two, each element one pane (a list is that pane's children);
;;;            DIRECTION :horizontal (default) or :vertical; POSITION NIL or an
;;;            integer 1..99, the first pane's share in percent, for a view that
;;;            can resize; without a script the stylesheet sizes the panes
;;;
;;; Tree (ITEMS and CHILDREN are lists of TREE-ITEMs, else CANVAS-ERROR)
;;; tree      <ul role="tree" [aria-label="L"] [aria-multiselectable="true"]>items</ul>
;;; tree-item a leaf: <li role="treeitem" [aria-selected="true"]>label</li>, OPEN
;;;           is ignored; with CHILDREN:
;;;           <li role="treeitem" aria-expanded="true|false" [aria-selected="true"]>
;;;             <details [open=""]><summary>label</summary>
;;;             <ul role="group">children</ul></details></li>
;;;           <details> opens and closes without a script.

;;; Checks shared by several components

(defun %check-one-of (what value allowed)
  (unless (member value allowed)
    (%canvas-error "~A must be one of ~{~S~^, ~}, not ~S" what allowed value)))

(defun %check-integer (what value min &optional max)
  "CANVAS-ERROR unless VALUE is an integer from MIN to MAX (NIL: no upper bound)."
  (unless (and (integerp value) (<= min value) (or (null max) (<= value max)))
    (%canvas-error "~A must be an integer from ~D~@[ to ~D~], not ~S" what min max value)))

(defun %check-label (what label)
  (unless (or (null label) (stringp label))
    (%canvas-error "~A label must be a string: ~S" what label)))

(defun %check-orientation (what orientation)
  (%check-one-of (%str what " orientation") orientation '(:horizontal :vertical)))

(defun %orientation-attr (orientation)
  "aria-orientation's value; NIL for :horizontal, the default."
  (and (eq orientation :vertical) "vertical"))

(defun %keyword-attr (keyword)
  (string-downcase (symbol-name keyword)))

;;; Leaves

(defclass heading (component)
  ((text :initarg :text :reader heading-text)
   (level :initarg :level :initform 2 :reader heading-level)))

(defun heading (text &key (level 2) id attrs)
  (%make 'heading :text text :level level :id id :attrs attrs))

(defmethod validate-component ((c heading))
  (%check-integer "heading level" (heading-level c) 1 6)
  (call-next-method))

(defmethod render ((c heading))
  (el (format nil "h~D" (heading-level c)) (%own c) (heading-text c)))

(defclass separator (component)
  ((orientation :initarg :orientation :initform :horizontal :reader separator-orientation)))

(defun separator (&key (orientation :horizontal) id attrs)
  (%make 'separator :orientation orientation :id id :attrs attrs))

(defmethod validate-component ((c separator))
  (%check-orientation "separator" (separator-orientation c))
  (call-next-method))

(defmethod render ((c separator))
  (el :hr (%own c :aria-orientation (%orientation-attr (separator-orientation c)))))

(defclass progress (component)
  ((value :initarg :value :initform nil :reader progress-value)
   (max :initarg :max :initform 1 :reader progress-max)
   (label :initarg :label :initform nil :reader progress-label)))

(defun progress (&key value (max 1) label id attrs)
  (%make 'progress :value value :max max :label label :id id :attrs attrs))

(defmethod validate-component ((c progress))
  (let ((value (progress-value c)) (max (progress-max c)))
    (unless (and (realp max) (plusp max))
      (%canvas-error "progress :max must be a positive number: ~S" max))
    (unless (or (null value) (and (realp value) (<= 0 value max)))
      (%canvas-error "progress :value must be NIL or a number from 0 to ~A: ~S" max value)))
  (%check-label "progress" (progress-label c))
  (call-next-method))

(defmethod render ((c progress))
  (let ((max (progress-max c)))
    (el :progress (%own c :value (%number-attr (progress-value c))
                          :max (unless (= max 1) (%number-attr max))
                          :aria-label (progress-label c)))))

(defclass image (component)
  ((source :initarg :source :reader image-source)
   (alt :initarg :alt :initform nil :reader image-alt)
   (width :initarg :width :initform nil :reader image-width)
   (height :initarg :height :initform nil :reader image-height)))

(defun image (source &key alt width height id attrs)
  (%make 'image :source source :alt alt :width width :height height :id id :attrs attrs))

(defmethod validate-component ((c image))
  (let ((source (image-source c)))
    (unless (or (canvas-link-p source) (and (stringp source) (plusp (length source))))
      (%canvas-error "image source must be an asset name or a canvas-link: ~S" source)))
  (unless (or (null (image-alt c)) (stringp (image-alt c)))
    (%canvas-error "image :alt must be a string (\"\" for decoration), not ~S" (image-alt c)))
  (when (image-width c) (%check-integer "image width" (image-width c) 1))
  (when (image-height c) (%check-integer "image height" (image-height c) 1))
  (call-next-method))

(defmethod component-missing-options ((c image))
  (unless (image-alt c) '(:alt)))

(defmethod render ((c image))
  (let ((source (image-source c)))
    (el :img (%own c :src (if (canvas-link-p source)
                              (link-url source)
                              (resolve-asset-url (%resolver) source))
                     :alt (image-alt c)
                     :width (image-width c)
                     :height (image-height c)))))

(defclass icon (component)
  ((name :initarg :name :reader icon-name)
   (label :initarg :label :initform nil :reader icon-label)))

(defun icon (name &key label id attrs)
  (%make 'icon :name name :label label :id id :attrs attrs))

(defmethod validate-component ((c icon))
  (unless (asset-name-p (icon-name c))
    (%canvas-error "icon name must be an asset name: ~S" (icon-name c)))
  (%check-label "icon" (icon-label c))
  (call-next-method))

(defmethod render ((c icon))
  (let ((name (icon-name c)) (label (icon-label c)))
    (el :img (%own c :data-icon name
                     :src (resolve-asset-url (%resolver) name)
                     :alt (or label "")
                     :aria-hidden (unless label "true")))))

(defclass link (component)
  ((label :initarg :label :reader link-label)
   (target :initarg :target :reader link-target)))

(defun link (label target &key id attrs)
  (%make 'link :label label :target target :id id :attrs attrs))

(defparameter *link-target-policy*
  (flet ((rules (effect id prefixes)
           (loop for prefix in prefixes
                 collect `(,effect :id ,(%str id prefix)
                           :action "href"
                           :resource (:glob ,(%str prefix "*"))))))
    (stack-policy:make-policy
     :name "link-target" :combining :forbid-overrides
     :default '(forbid :id "link-target")
     :rules (append (rules 'permit "link-target/" '("http://" "https://" "mailto:" "/" "#"))
                    ;; 0.15.0 (#39): "/" stays on the site, and these name a host
                    (rules 'forbid "link-target/host" '("//" "/\\")))))
  "What a LINK's string target may be: one permit per prefix (case-sensitive) and a forbid
for \"//\" and \"/\\\", else the named default forbid.")

(defun %link-target-permitted-p (target)
  "*LINK-TARGET-POLICY* permits the string TARGET as an href, and a browser reads it as it is
written: it drops tabs, newlines and leading blanks, which could hide a \"//\"."
  (and (string= target (%url-scheme-text target))
       (eq :permit (stack-policy:decision-effect
                    (stack-policy:evaluate-policy
                     *link-target-policy* (list :action "href" :resource target))))))

(defmethod validate-component ((c link))
  (let ((target (link-target c)))
    (unless (or (null target)
                (canvas-link-p target)
                (and (stringp target) (%link-target-permitted-p target)))
      (%canvas-error "link target must be a canvas-link or start with one of ~{~S~^, ~}, not with \"//\": ~S"
                     '("http://" "https://" "mailto:" "/" "#") target)))
  (call-next-method))

(defmethod component-missing-options ((c link))
  (unless (link-target c) '(:target)))

(defmethod render ((c link))
  (let ((target (link-target c)))
    (el :a (%own c :href (if (canvas-link-p target) (link-url target) target))
        (link-label c))))

(defclass item-list (component)
  ((items :initarg :items :initform nil :reader item-list-items)
   (ordered :initarg :ordered :initform nil :reader item-list-ordered-p)))

(defun item-list (items &key ordered id attrs)
  (%make 'item-list :items items :ordered ordered :id id :attrs attrs))

(defmethod validate-component ((c item-list))
  (unless (%proper-list-p (item-list-items c))
    (%canvas-error "item-list items must be a list: ~S" (item-list-items c)))
  (call-next-method))

(defmethod render ((c item-list))
  (el (if (item-list-ordered-p c) :ol :ul) (%own c)
      (loop for item in (item-list-items c) collect (el :li nil item))))

;;; Containers (COMPONENT-CHILDREN)

(defclass toolbar (container-component)
  ((label :initarg :label :initform nil :reader toolbar-label)
   (orientation :initarg :orientation :initform :horizontal :reader toolbar-orientation)))

(defun toolbar (children &key label (orientation :horizontal) id attrs)
  (%make 'toolbar :children children :label label :orientation orientation :id id :attrs attrs))

(defmethod validate-component ((c toolbar))
  (%check-orientation "toolbar" (toolbar-orientation c))
  (%check-label "toolbar" (toolbar-label c))
  (call-next-method))

(defmethod render ((c toolbar))
  (el :div (%own c :role "toolbar"
                   :aria-label (toolbar-label c)
                   :aria-orientation (%orientation-attr (toolbar-orientation c)))
      (component-children c)))

(defclass status-bar (container-component) ())

(defun status-bar (children &key id attrs)
  (%make 'status-bar :children children :id id :attrs attrs))

(defmethod render ((c status-bar))
  (el :footer (%own c :role "status") (component-children c)))

(defclass scroll (container-component)
  ((direction :initarg :direction :initform :vertical :reader scroll-direction)
   (label :initarg :label :initform nil :reader scroll-label)))

(defun scroll (children &key (direction :vertical) label id attrs)
  (%make 'scroll :children children :direction direction :label label :id id :attrs attrs))

(defmethod validate-component ((c scroll))
  (%check-one-of "scroll direction" (scroll-direction c) '(:vertical :horizontal :both))
  (%check-label "scroll" (scroll-label c))
  (call-next-method))

(defmethod render ((c scroll))
  (el :div (%own c :data-scroll (%keyword-attr (scroll-direction c))
                   :tabindex 0
                   :role (and (scroll-label c) "region")
                   :aria-label (scroll-label c))
      (component-children c)))

(defclass split (container-component)
  ((direction :initarg :direction :initform :horizontal :reader split-direction)
   (position :initarg :position :initform nil :reader split-position)))

(defun split (children &key (direction :horizontal) position id attrs)
  (%make 'split :children children :direction direction :position position :id id :attrs attrs))

(defmethod validate-component ((c split))
  (let ((children (component-children c)))
    (unless (and (%proper-list-p children) (>= (length children) 2))
      (%canvas-error "split children must be a list of at least two panes: ~S" children)))
  (%check-one-of "split direction" (split-direction c) '(:horizontal :vertical))
  (when (split-position c) (%check-integer "split position" (split-position c) 1 99))
  (call-next-method))

(defmethod render ((c split))
  (el :div (%own c :data-split (%keyword-attr (split-direction c))
                   :data-position (split-position c))
      (loop for child in (component-children c)
            collect (el :div '(:data-pane t) child))))

;;; Tree (both are container-components: the items and the child items are
;;; COMPONENT-CHILDREN)

(defclass tree (container-component)
  ((label :initarg :label :initform nil :reader tree-label)
   (multiple :initarg :multiple :initform nil :reader tree-multiple-p)))

(defun tree (items &key label multiple id attrs)
  (%make 'tree :children items :label label :multiple multiple :id id :attrs attrs))

(defclass tree-item (container-component)
  ((label :initarg :label :reader tree-item-label)
   (open :initarg :open :initform nil :reader tree-item-open-p)
   (selected :initarg :selected :initform nil :reader tree-item-selected-p)))

(defun tree-item (label &key children open selected id attrs)
  (%make 'tree-item :label label :children children :open open :selected selected
                    :id id :attrs attrs))

(defun %check-tree-items (what items)
  (unless (and (%proper-list-p items)
               (every (lambda (item) (typep item 'tree-item)) items))
    (%canvas-error "~A must be a list of tree-items: ~S" what items)))

(defmethod validate-component ((c tree))
  (%check-tree-items "tree items" (component-children c))
  (%check-label "tree" (tree-label c))
  (call-next-method))

(defmethod validate-component ((c tree-item))
  (%check-tree-items "tree-item children" (component-children c))
  (call-next-method))

(defmethod render ((c tree))
  (el :ul (%own c :role "tree"
                  :aria-label (tree-label c)
                  :aria-multiselectable (and (tree-multiple-p c) "true"))
      (component-children c)))

(defmethod render ((c tree-item))
  (let ((children (component-children c))
        (open (and (tree-item-open-p c) t)))
    (el :li (%own c :role "treeitem"
                    :aria-expanded (and children (if open "true" "false"))
                    :aria-selected (and (tree-item-selected-p c) "true"))
        (if children
            (el :details (list :open open)
                (el :summary nil (tree-item-label c))
                (el :ul '(:role "group") children))
            (tree-item-label c)))))
