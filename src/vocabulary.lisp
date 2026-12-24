(in-package #:canvas-protocol)

;;; 0.9.0 (UN, cl-stack#1130): the wider vocabulary -- leaves, containers and
;;; the tree. SKELETON: classes, slots and readers are given; every
;;; constructor is pending (%UN-PENDING, not a CANVAS-ERROR). The exact HTML
;;; and the checks of each component are in the brief,
;;; docs/capabilities/canvas.md section "canvas-protocol 0.9.0", and pinned by
;;; tests/vocabulary-test.lisp and tests/tree-component-test.lisp. The solver
;;; replaces this header with the per-component rules, as the other files have.

;;; Leaves

(defclass heading (component)
  ((text :initarg :text :reader heading-text)
   (level :initarg :level :initform 2 :reader heading-level)))

(defun heading (text &key (level 2) id attrs)
  (declare (ignore text level id attrs))
  (%un-pending 'heading))

(defclass separator (component)
  ((orientation :initarg :orientation :initform :horizontal :reader separator-orientation)))

(defun separator (&key (orientation :horizontal) id attrs)
  (declare (ignore orientation id attrs))
  (%un-pending 'separator))

(defclass progress (component)
  ((value :initarg :value :initform nil :reader progress-value)
   (max :initarg :max :initform 1 :reader progress-max)
   (label :initarg :label :initform nil :reader progress-label)))

(defun progress (&key value (max 1) label id attrs)
  (declare (ignore value max label id attrs))
  (%un-pending 'progress))

(defclass image (component)
  ((source :initarg :source :reader image-source)
   (alt :initarg :alt :initform nil :reader image-alt)
   (width :initarg :width :initform nil :reader image-width)
   (height :initarg :height :initform nil :reader image-height)))

(defun image (source &key alt width height id attrs)
  (declare (ignore source alt width height id attrs))
  (%un-pending 'image))

(defclass icon (component)
  ((name :initarg :name :reader icon-name)
   (label :initarg :label :initform nil :reader icon-label)))

(defun icon (name &key label id attrs)
  (declare (ignore name label id attrs))
  (%un-pending 'icon))

(defclass link (component)
  ((label :initarg :label :reader link-label)
   (target :initarg :target :reader link-target)))

(defun link (label target &key id attrs)
  (declare (ignore label target id attrs))
  (%un-pending 'link))

(defclass item-list (component)
  ((items :initarg :items :initform nil :reader item-list-items)
   (ordered :initarg :ordered :initform nil :reader item-list-ordered-p)))

(defun item-list (items &key ordered id attrs)
  (declare (ignore items ordered id attrs))
  (%un-pending 'item-list))

;;; Containers (COMPONENT-CHILDREN)

(defclass toolbar (container-component)
  ((label :initarg :label :initform nil :reader toolbar-label)
   (orientation :initarg :orientation :initform :horizontal :reader toolbar-orientation)))

(defun toolbar (children &key label (orientation :horizontal) id attrs)
  (declare (ignore children label orientation id attrs))
  (%un-pending 'toolbar))

(defclass status-bar (container-component) ())

(defun status-bar (children &key id attrs)
  (declare (ignore children id attrs))
  (%un-pending 'status-bar))

(defclass scroll (container-component)
  ((direction :initarg :direction :initform :vertical :reader scroll-direction)
   (label :initarg :label :initform nil :reader scroll-label)))

(defun scroll (children &key (direction :vertical) label id attrs)
  (declare (ignore children direction label id attrs))
  (%un-pending 'scroll))

(defclass split (container-component)
  ((direction :initarg :direction :initform :horizontal :reader split-direction)
   (position :initarg :position :initform nil :reader split-position)))

(defun split (children &key (direction :horizontal) position id attrs)
  (declare (ignore children direction position id attrs))
  (%un-pending 'split))

;;; Tree (both are container-components: the items and the child items are
;;; COMPONENT-CHILDREN)

(defclass tree (container-component)
  ((label :initarg :label :initform nil :reader tree-label)
   (multiple :initarg :multiple :initform nil :reader tree-multiple-p)))

(defun tree (items &key label multiple id attrs)
  (declare (ignore items label multiple id attrs))
  (%un-pending 'tree))

(defclass tree-item (container-component)
  ((label :initarg :label :reader tree-item-label)
   (open :initarg :open :initform nil :reader tree-item-open-p)
   (selected :initarg :selected :initform nil :reader tree-item-selected-p)))

(defun tree-item (label &key children open selected id attrs)
  (declare (ignore label children open selected id attrs))
  (%un-pending 'tree-item))
