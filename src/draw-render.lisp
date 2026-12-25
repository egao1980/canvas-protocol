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
SKIP-OPERATION leaves it out, USE-PLACEHOLDER draws the outline of its bounds.")
  (:report (lambda (c s)
             (format s "~S cannot draw operation ~D, ~S: no support for ~S"
                     (unsupported-draw-operation-renderer c) (unsupported-draw-operation-index c)
                     (first (unsupported-draw-operation-operation c))
                     (unsupported-draw-operation-feature c)))))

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
  (:documentation "The operation kinds and paint features (DRAW-OPERATION-FEATURES) that
RENDERER cannot draw. The default is NIL.")
  (:method ((renderer draw-renderer)) '()))

(defun render-unsupported (renderer operation index &key (feature (first operation)))
  "Signal UNSUPPORTED-DRAW-OPERATION for OPERATION, at INDEX of the list RENDERER draws, and
answer the draw list to draw instead, as the restart chosen says. SKIP-OPERATION: nothing.
USE-PLACEHOLDER: DRAW-OPERATION-PLACEHOLDER with the renderer's measurer. A layer becomes
((:save)) by either, so the list stays balanced. Every renderer refuses an operation here and
establishes no restarts of its own."
  (restart-case (error 'unsupported-draw-operation :operation operation :index index
                                                   :renderer renderer :feature feature)
    (skip-operation ()
      :report "Leave the operation out."
      (when (eq :layer (first operation)) (list (draw-save))))
    (use-placeholder ()
      :report "Draw the outline of its bounds instead."
      (draw-operation-placeholder operation :measurer (renderer-measurer renderer)))))

(defun resolve-draw-list (renderer draw-list)
  "DRAW-LIST, validated, with every operation that uses one of RENDERER's unsupported features
replaced through RENDER-UNSUPPORTED. A renderer may call it first and then draw only what it
knows."
  (validate-draw-list draw-list)
  (loop with unsupported = (renderer-unsupported-features renderer)
        for operation in draw-list
        for index from 0
        for feature = (find-if (lambda (feature) (member feature unsupported))
                               (draw-operation-features operation))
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
  "A RECORDING-RENDERER that measures with MEASURER and cannot draw the features UNSUPPORTED."
  (make-instance 'recording-renderer :measurer measurer :unsupported unsupported))

(defmethod render-draw-list ((renderer recording-renderer) draw-list target &key)
  (let ((drawn (resolve-draw-list renderer draw-list)))
    (push (list target draw-list drawn) (%recorded renderer))
    drawn))

(defun recording-renderer-calls (renderer)
  "One (target draw-list) a call of RENDER-DRAW-LIST, as given, oldest first."
  (loop for (target draw-list) in (reverse (%recorded renderer))
        collect (list target draw-list)))

(defun recording-renderer-operations (renderer)
  "One flat list of what RENDERER drew in all its calls, oldest first."
  (loop for (nil nil drawn) in (reverse (%recorded renderer)) append drawn))

(defun reset-recording-renderer (renderer)
  "Forget every call. -> RENDERER"
  (setf (%recorded renderer) '())
  renderer)
