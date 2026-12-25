(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 3 of 8: where an operation draws and
;;; what stands for it. Geometry only: no stroke width and no blur.

(defun %points-box (points)
  "The smallest (x y width height) that holds POINTS, each (x y)."
  (let* ((xs (mapcar #'first points)) (ys (mapcar #'second points))
         (x (reduce #'min xs)) (y (reduce #'min ys)))
    (list x y (- (reduce #'max xs) x) (- (reduce #'max ys) y))))

(defun %segment-points (segment)
  "The points that SEGMENT adds to a path's box; an arc counts as its whole oval."
  (if (eq :arc (first segment))
      (destructuring-bind (x y width height &rest angles) (rest segment)
        (declare (ignore angles))
        (list (list x y) (list (+ x width) (+ y height))))
      (loop for (x y) on (rest segment) by #'cddr collect (list x y))))

(defgeneric %operation-box (kind parts measurer)
  (:documentation "The box of the operation (KIND . PARTS), or NIL when it draws nothing itself.")
  (:method (kind parts measurer)
    (declare (ignore kind parts measurer))
    nil))

(defmethod %operation-box ((kind (eql :rect)) parts measurer)
  (declare (ignore measurer))
  (subseq parts 0 4))

(defmethod %operation-box ((kind (eql :rounded-rect)) parts measurer)
  (declare (ignore measurer))
  (subseq parts 0 4))

(defmethod %operation-box ((kind (eql :oval)) parts measurer)
  (declare (ignore measurer))
  (subseq parts 0 4))

(defmethod %operation-box ((kind (eql :image)) parts measurer)
  (declare (ignore measurer))
  (subseq parts 1 5))

(defmethod %operation-box ((kind (eql :line)) parts measurer)
  (declare (ignore measurer))
  (destructuring-bind (x0 y0 x1 y1 paint) parts
    (declare (ignore paint))
    (%points-box (list (list x0 y0) (list x1 y1)))))

(defmethod %operation-box ((kind (eql :path)) parts measurer)
  (declare (ignore measurer))
  (%points-box (loop for segment in (first parts) append (%segment-points segment))))

(defmethod %operation-box ((kind (eql :text)) parts measurer)
  (destructuring-bind (string x y style width) parts
    (with-text-layout (layout measurer string style width)
      (list x y (or width (text-layout-width layout)) (text-layout-height layout)))))

(defmethod %operation-box ((kind (eql :shadow)) parts measurer)
  (destructuring-bind (shape color blur dx dy) parts
    (declare (ignore color blur))
    (destructuring-bind (x y width height) (%operation-box (first shape) (rest shape) measurer)
      (list (+ x dx) (+ y dy) width height))))

(defun draw-operation-bounds (operation &key (measurer (make-fixed-measurer)))
  "The box (x y width height) of OPERATION in its own coordinates, or NIL for one that only
changes the state. No stroke width and no blur. A path's box holds its points, its control
points and the whole oval of an arc; a text's is MEASURER's layout at its point, exactly as
wide as the wrap width when it has one, also when a line sticks out of that; a shadow's is the
shape's, moved by the offset. What is no valid operation is INVALID-DRAW-LIST, what is no
measurer a TYPE-ERROR."
  (check-type measurer text-measurer)
  (%check-operation operation nil)
  (%operation-box (first operation) (rest operation) measurer))

(defun %first-color (operation)
  "The colour that stands for OPERATION: its own, a gradient's first stop's, or mid grey."
  (case (first operation)
    (:text (getf (fifth operation) :color))
    (:shadow (third operation))
    (:image (make-draw-color 128 128 128))
    (t (let ((source (second (%operation-paint operation))))
         (if (eq :rgba (first source))
             source
             (second (first (first (last source)))))))))

(defun draw-operation-placeholder (operation &key (measurer (make-fixed-measurer)))
  "A draw list that stands for OPERATION: the outline of its bounds, 1 wide, in its first
colour (an image: mid grey). A layer's is ((:save)), so that its restore still has something to
close; another operation that only changes the state has none, NIL. Bad arguments as for
DRAW-OPERATION-BOUNDS."
  (let ((box (draw-operation-bounds operation :measurer measurer)))
    (cond ((eq :layer (first operation)) (list (draw-save)))
          (box (destructuring-bind (x y width height) box
                 (list (draw-rect x y width height
                                  (make-stroke-paint (%first-color operation)))))))))
