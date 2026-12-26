(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 4 of 8: the renderer protocol and the
;;; recording renderer.

(define-condition unsupported-draw-operation (canvas-error)
  ((operation :initarg :operation :initform nil :reader unsupported-draw-operation-operation
              :documentation "The operation that cannot be drawn.")
   (index :initarg :index :initform nil :reader unsupported-draw-operation-index
          :documentation "Its position in the draw list.")
   (renderer :initarg :renderer :initform nil :reader unsupported-draw-operation-renderer
             :documentation "The renderer that cannot draw it.")
   (feature :initarg :feature :initform nil :reader unsupported-draw-operation-feature
            :documentation "What the renderer lacks: a kind or a paint feature."))
  (:documentation "A renderer cannot draw an operation (RENDER-UNSUPPORTED). Restarts:
SKIP-OPERATION leaves it out, USE-PLACEHOLDER draws the outline of its bounds, or clips to them.")
  (:report (lambda (c s)
             ;; the class and not the object: a report is the same in every run
             (format s "~A cannot draw operation ~D, ~S: no support for ~S"
                     (symbol-name (class-name (class-of (unsupported-draw-operation-renderer c))))
                     (unsupported-draw-operation-index c)
                     (first (unsupported-draw-operation-operation c))
                     (unsupported-draw-operation-feature c)))))

(defun %invoke-if-found (name condition)
  "Invoke the restart NAME that applies to CONDITION; with none, NIL."
  (let ((restart (find-restart name condition)))
    (when restart (invoke-restart restart))))

(defun skip-operation (&optional condition)
  "Invoke the restart SKIP-OPERATION (RENDER-UNSUPPORTED), as CL:CONTINUE does its own: with
CONDITION, the one that belongs to it; NIL when there is none."
  (%invoke-if-found 'skip-operation condition))

(defun use-placeholder (&optional condition)
  "Invoke the restart USE-PLACEHOLDER (RENDER-UNSUPPORTED, and the rendering of a chart), as
CL:CONTINUE does its own: with CONDITION, the one that belongs to it; NIL when there is none."
  (%invoke-if-found 'use-placeholder condition))

(defclass draw-renderer () ()
  (:documentation "Base class of what draws a draw list. A subclass has a method on
RENDER-DRAW-LIST and says what it cannot draw with RENDERER-UNSUPPORTED-FEATURES."))

(defgeneric render-draw-list (renderer draw-list target &key &allow-other-keys)
  (:documentation "Draw DRAW-LIST with RENDERER onto TARGET, an object of the renderer's own
kind. An invalid list signals INVALID-DRAW-LIST; an operation the renderer cannot draw goes
through RENDER-UNSUPPORTED."))

(defgeneric renderer-measurer (renderer)
  (:documentation "The text measurer whose layouts match what RENDERER draws. The default is a
fixed measurer: a renderer that draws text with a font has its own method.")
  (:method ((renderer draw-renderer)) (make-fixed-measurer)))

(defgeneric renderer-unsupported-features (renderer)
  (:documentation "What RENDERER cannot draw, a list of entries; the default is NIL. An entry is
a feature, an operation kind or one of :LINEAR-GRADIENT :RADIAL-GRADIENT :DASHES :BLUR
(DRAW-OPERATION-FEATURES), or a list (feature kind ...), that feature on operations of those
kinds only: (:dashes :rect :rounded-rect :oval :path) for a renderer that dashes only lines. The
shape of a shadow counts as a feature of the shadow, so :PATH includes the shadow of a path and
(:path :shadow) is nothing else. :SAVE and :RESTORE are no entries: every renderer has them, for
a list without them no longer balances. RESOLVE-DRAW-LIST refuses any other entry with a
CANVAS-ERROR.")
  (:method ((renderer draw-renderer)) '()))

(defun %unsupported-feature (operation entries)
  "The first feature of OPERATION, or the kind of the shape of a shadow, that ENTRIES name."
  (let ((kind (first operation)))
    (find-if (lambda (feature)
               (some (lambda (entry)
                       (if (consp entry)
                           (and (eq feature (first entry)) (member kind (rest entry)))
                           (eq feature entry)))
                     entries))
             (append (%operation-features operation)
                     (when (eq kind :shadow) (list (first (second operation))))))))

(defgeneric renderer-operation-unsupported-feature (renderer operation)
  (:documentation "The feature of OPERATION that RENDERER cannot draw, or NIL when it can draw
it. RESOLVE-DRAW-LIST asks it of every operation but :SAVE and :RESTORE, and what it answers is
the FEATURE of the UNSUPPORTED-DRAW-OPERATION. The default is the first of the operation's
features that RENDERER-UNSUPPORTED-FEATURES names. A method is for what depends on a value in
the operation, such as the class of an :IMAGE's source: it answers a name of its own choice, or
(call-next-method) for the declared features. A renderer that calls RESOLVE-DRAW-LIST then
refuses both in one pass, in the order of the list and with its indices.")
  (:method ((renderer draw-renderer) operation)
    (%unsupported-feature operation (renderer-unsupported-features renderer))))

(defun %check-unsupported (entries)
  "ENTRIES when it is a list of entries for RENDERER-UNSUPPORTED-FEATURES, else CANVAS-ERROR."
  (flet ((refuse (what)
           (error 'canvas-error
                  :message (let ((*print-circle* t))
                             (format nil "an unsupported feature is a feature or (feature kind ~
                                          ...), but for :SAVE and :RESTORE, not ~S" what))))
         (kind-p (kind) (member kind *draw-operation-kinds*)))
    (unless (%proper-list-p entries) (refuse entries))
    (dolist (entry entries entries)
      (let ((feature (if (consp entry) (first entry) entry)))
        (unless (and (or (kind-p feature) (member feature *draw-paint-features*))
                     ;; a list with one of a pair left out does not balance
                     (not (member feature '(:save :restore)))
                     (or (atom entry)
                         (and (%proper-list-p entry) (rest entry) (every #'kind-p (rest entry)))))
          (refuse entry))))))

(defun %stand-in (renderer operation)
  "The draw list that USE-PLACEHOLDER gives for OPERATION, but for what RENDERER cannot draw."
  (let* ((measurer (renderer-measurer renderer))
         (parts (rest operation))
         (clip (case (first operation)
                 (:clip-path (%operation-box :path parts measurer))
                 (:clip-rounded-rect (%operation-box :rounded-rect parts measurer)))))
    (%check-unsupported (renderer-unsupported-features renderer))
    (if (eq :layer (first operation))
        (draw-operation-placeholder operation :measurer measurer)
        (remove-if (lambda (stand-in) (renderer-operation-unsupported-feature renderer stand-in))
                   (if clip
                       (list (apply #'draw-clip-rect clip))
                       ;; a text that the measurer cannot lay out has no bounds to outline
                       (handler-case (draw-operation-placeholder operation :measurer measurer)
                         (text-measurement-unsupported () '())))))))

(defun render-unsupported (renderer operation index &key (feature (first operation)))
  "Signal UNSUPPORTED-DRAW-OPERATION for OPERATION, at INDEX of the list RENDERER draws, and
answer the draw list to draw instead, as the restart chosen says. Every renderer refuses an
operation here and establishes no restarts of its own.

SKIP-OPERATION: nothing. USE-PLACEHOLDER: DRAW-OPERATION-PLACEHOLDER with the renderer's
measurer; for a :CLIP-PATH or :CLIP-ROUNDED-RECT the :CLIP-RECT of its bounds, so that what
follows stays inside them; for a text that the measurer cannot lay out, nothing. What stands in
is never a thing that RENDERER-OPERATION-UNSUPPORTED-FEATURE refuses: then it is nothing, as
with SKIP-OPERATION. A layer becomes ((:save)) by either, so the list stays balanced. A clip
that becomes nothing no longer cuts what follows it, which is then drawn whole: a handler that
must not let that happen declines, and the error stands."
  (restart-case (error 'unsupported-draw-operation :operation operation :index index
                                                   :renderer renderer :feature feature)
    (skip-operation ()
      :report "Leave the operation out."
      (when (eq :layer (first operation)) (list (draw-save))))
    (use-placeholder ()
      :report "Draw the outline of its bounds instead, or clip to them."
      (%stand-in renderer operation))))

(defun resolve-draw-list (renderer draw-list)
  "DRAW-LIST, validated, with every operation that RENDERER cannot draw, as
RENDERER-OPERATION-UNSUPPORTED-FEATURE says, replaced through RENDER-UNSUPPORTED. The features
of an operation are DRAW-OPERATION-FEATURES and, of a shadow, the kind of its shape. A renderer
may call it first and then draw only what it knows: nothing in the answer has an unsupported
feature, but for the :SAVE of a layer."
  (validate-draw-list draw-list)
  (%check-unsupported (renderer-unsupported-features renderer))
  (loop for operation in draw-list
        for index from 0
        ;; every renderer has these two: without one the list no longer balances
        for feature = (unless (member (first operation) '(:save :restore))
                        (renderer-operation-unsupported-feature renderer operation))
        append (if feature
                   (render-unsupported renderer operation index :feature feature)
                   (list operation))))

;;; The recording renderer

(defclass recording-renderer (draw-renderer)
  ((measurer :initarg :measurer :reader renderer-measurer)
   (unsupported :initarg :unsupported :initform '() :reader renderer-unsupported-features)
   (records :initform '() :accessor %recorded
            :documentation "(target draw-list drawn) a call, newest first."))
  (:documentation "A renderer that draws nothing and remembers what it was given
(MAKE-RECORDING-RENDERER)."))

(defun make-recording-renderer (&key (measurer (make-fixed-measurer)) unsupported)
  "A RECORDING-RENDERER that measures with MEASURER and cannot draw UNSUPPORTED, a list of the
entries of RENDERER-UNSUPPORTED-FEATURES; a malformed one is a CANVAS-ERROR here already."
  (make-instance 'recording-renderer :measurer measurer
                                     :unsupported (copy-tree (%check-unsupported unsupported))))

(defmethod render-draw-list ((renderer recording-renderer) draw-list target &key)
  (let ((drawn (resolve-draw-list renderer draw-list)))
    ;; copies: the caller may use its list again for the next frame
    (push (list target (%copy-operations draw-list) (%copy-operations drawn)) (%recorded renderer))
    drawn))

(defun recording-renderer-calls (renderer)
  "One (target draw-list) a call of RENDER-DRAW-LIST, as given, oldest first. The lists are
fresh copies; targets and the sources of images are the caller's own."
  (loop for (target draw-list) in (reverse (%recorded renderer))
        collect (list target (%copy-operations draw-list))))

(defun recording-renderer-operations (renderer)
  "One flat list of what RENDERER drew in all its calls, oldest first, a fresh copy."
  (loop for (nil nil drawn) in (reverse (%recorded renderer)) append (%copy-operations drawn)))

(defun reset-recording-renderer (renderer)
  "Forget every call. -> RENDERER"
  (setf (%recorded renderer) '())
  renderer)
