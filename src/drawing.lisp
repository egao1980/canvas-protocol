(in-package #:canvas-protocol)

;;; A draw list in a page (0.21.0, canvas-protocol#85). As with charts, a library that draws sets
;;; a variable when it is loaded, and a page asks for a drawing without knowing which it is.

(define-condition drawing-backend-missing (canvas-error)
  ((draw-list :initarg :draw-list :initform '() :reader drawing-backend-missing-draw-list))
  (:default-initargs
   :message "no drawing backend: bind *drawing-backend* (e.g. load canvas-backend-svg) or pass :backend"))

(defvar *drawing-backend* nil
  "Backend used by DRAWING-NODE (e.g. canvas-backend-svg's).")

(defclass drawing-backend (draw-renderer) ()
  (:documentation "Base class of what draws a draw list as html-protocol nodes: a DRAW-RENDERER,
so RENDERER-UNSUPPORTED-FEATURES and RENDERER-MEASURER say what it can draw and how it measures. A
subclass has a method on RENDER-DRAWING."))

(defgeneric render-drawing (backend draw-list &key width height id image-href)
  (:documentation "DRAW-LIST, a valid one, drawn with BACKEND: an html-protocol node, clipped to its
WIDTH and HEIGHT in CSS pixels. The arguments are those of DRAWING-NODE, HEIGHT always a number."))

(defmethod render-drawing ((backend null) draw-list &key width height id image-href)
  (declare (ignore width height id image-href))
  (error 'drawing-backend-missing :draw-list draw-list))

(defun drawing-node (draw-list &key (backend *drawing-backend*) width height id image-href)
  "DRAW-LIST as an html-protocol node, drawn with BACKEND. A unit is a CSS pixel; what lies outside
of WIDTH and HEIGHT is cut off. WIDTH NIL is the width there is, HEIGHT NIL reaches down to the
lower end of the drawing (DRAW-LIST-BOUNDS with BACKEND's measurer).

ID, a string, is the beginning of every id in the node: another one for each drawing of a page.
IMAGE-HREF is a function from the source of an image to the URL that the page may load, or to NIL;
without it no image can be drawn. What BACKEND cannot draw is an UNSUPPORTED-DRAW-OPERATION with
its restarts, a list that is not valid INVALID-DRAW-LIST. With no backend it is
DRAWING-BACKEND-MISSING; the restart USE-VALUE takes another one."
  (validate-draw-list draw-list)
  (loop for (name . size) in `(("width" . ,width) ("height" . ,height))
        unless (typep size '(or null (real 0)))
          do (%canvas-error "the ~A of a drawing is a number not below 0 or NIL: ~S" name size))
  (restart-case
      (render-drawing backend draw-list
                      :width width
                      :height (or height
                                  (let ((bounds (and backend
                                                     (draw-list-bounds
                                                      draw-list :measurer (renderer-measurer backend)))))
                                    (if bounds (max 0 (+ (second bounds) (fourth bounds))) 0)))
                      :id id :image-href image-href)
    (use-value (other-backend)
      :report "Draw with another backend."
      (drawing-node draw-list :backend other-backend :width width :height height
                              :id id :image-href image-href))))
