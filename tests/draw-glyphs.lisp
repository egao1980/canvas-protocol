(in-package #:canvas-protocol/tests)

;;; How the reference rasteriser draws text (canvas-protocol#55): real glyph shapes, a few
;;; strokes each, drawn for this file, for the characters of the conformance cases only; and
;;; the ways of drawing something else instead that the cases must catch.
;;;
;;; A TEXT PAINTER is a function of a text operation and a measurer. It answers a function of
;;; a point in the operation's coordinates: how much of it is ink, 0 to 1.

(defun %ring (left right bottom top)
  "A closed oval stroke."
  (loop for i from 0 to 24
        for angle = (* i (/ pi 12))
        collect (list (+ (/ (+ left right) 2) (* (/ (- right left) 2) (cos angle)))
                      (+ (/ (+ bottom top) 2) (* (/ (- top bottom) 2) (sin angle))))))

(defparameter *glyph-strokes*
  (list (list #\H '((0.15 0) (0.15 0.7)) '((0.85 0) (0.85 0.7)) '((0.15 0.36) (0.85 0.36)))
        (list #\L '((0.2 0.68) (0.2 0.04) (0.8 0.04)))
        (list #\O (%ring 0.12 0.88 0.03 0.68))
        (list #\g (%ring 0.15 0.8 0.03 0.45) '((0.8 0.47) (0.8 -0.1) (0.5 -0.2) (0.2 -0.14)))
        (list #\h '((0.18 0) (0.18 0.7)) '((0.18 0.35) (0.5 0.46) (0.8 0.35) (0.8 0)))
        (list #\e (%ring 0.15 0.85 0.03 0.46) '((0.15 0.25) (0.85 0.25)))
        (list #\l '((0.5 0) (0.5 0.7)))
        (list #\o (%ring 0.15 0.85 0.03 0.46))
        (list #\. '((0.5 0.05) (0.5 0.05)))
        (list #\' '((0.5 0.68) (0.5 0.5))))
  "character -> polylines; x in widths of the glyph's cell, y in font sizes above the baseline.")

(defparameter *glyph-serifs*
  (list (list #\H '((0.02 0.02) (0.3 0.02)) '((0.7 0.02) (0.98 0.02))
              '((0.02 0.68) (0.3 0.68)) '((0.7 0.68) (0.98 0.68)))
        (list #\L '((0.05 0.68) (0.45 0.68)) '((0.05 0.04) (0.8 0.04) (0.85 0.2)))
        (list #\h '((0.05 0.02) (0.35 0.02)) '((0.65 0.02) (0.95 0.02)) '((0.05 0.68) (0.18 0.68)))
        (list #\l '((0.3 0.02) (0.7 0.02)) '((0.35 0.68) (0.5 0.68)))))

(defun %text-cells (operation measurer)
  "(character x y width height baseline size) of each character of the text OPERATION, white
space too, in the operation's coordinates."
  (destructuring-bind (string x y style width) (rest operation)
    (with-text-layout (layout measurer string style width)
      (loop for line in (text-layout-lines layout)
            append (loop for i from (getf line :start) below (getf line :end)
                         for (bx by bw bh) = (text-index-box layout i)
                         collect (list (char string i) (+ x bx) (+ y by) bw bh
                                       (+ y (getf line :baseline)) (getf style :size)))))))

(defun %ink-cells (operation measurer)
  (remove #\Space (%text-cells operation measurer) :key #'first))

(defun %cell-strokes (cell serif)
  "The polylines of CELL's glyph in the operation's coordinates."
  (destructuring-bind (char x y width height baseline size) cell
    (declare (ignore y height))
    (loop for stroke in (append (or (rest (assoc char *glyph-strokes*))
                                    (error "the reference rasteriser has no glyph for ~S" char))
                                (and serif (rest (assoc char *glyph-serifs*))))
          collect (loop for (u v) in stroke
                        collect (list (+ x (* u width)) (- baseline (* v size)))))))

(defun %stroke-distance (x y stroke)
  "From the point to the nearest point of the polyline STROKE."
  (loop for ((px py) (qx qy)) on stroke
        while qx
        minimize (let* ((dx (- qx px)) (dy (- qy py))
                        (length (+ (* dx dx) (* dy dy)))
                        (along (if (zerop length)
                                   0
                                   (max 0 (min 1 (/ (+ (* (- x px) dx) (* (- y py) dy)) length))))))
                   (sqrt (+ (expt (- x px (* along dx)) 2) (expt (- y py (* along dy)) 2))))))

(defun glyph-text (&key (half 0.04) soft serif (shift 0) (change #'identity))
  "A text painter that draws glyphs, strokes HALF a font size wide to each side. SOFT: with the
grey edges of antialiasing. SHIFT moves the text by as many pixels each way, as hinting may.
CHANGE maps the cells, blanks left out, before they are drawn."
  (lambda (operation measurer)
    (let ((glyphs (loop for cell in (funcall change (%ink-cells operation measurer))
                        collect (list (second cell) (fourth cell) (* half (seventh cell))
                                      (%cell-strokes cell serif)))))
      (lambda (x y)
        (let ((x (- x shift)) (y (- y shift)))
          (loop for (left width half strokes) in glyphs
                when (<= (- left 3) x (+ left width 3))
                  maximize (loop for stroke in strokes
                                 for distance = (%stroke-distance x y stroke)
                                 maximize (cond (soft (max 0 (min 1 (+ half 1/2 (- distance)))))
                                                ((<= distance half) 1)
                                                (t 0)))
                    into ink
                finally (return (or ink 0))))))))

;;; What is no text

(defun %text-boxes (scope operation measurer)
  "(x y width height) of what SCOPE says: the lines, the :CLUSTERS or the :INK of the glyphs."
  (ecase scope
    (:lines (destructuring-bind (string x y style width) (rest operation)
              (with-text-layout (layout measurer string style width)
                (loop for line in (text-layout-lines layout)
                      collect (list (+ x (getf line :x)) (+ y (getf line :y))
                                    (getf line :width) (getf line :height))))))
    (:clusters (loop for cell in (%ink-cells operation measurer) collect (subseq cell 1 5)))
    (:ink (loop for cell in (%ink-cells operation measurer)
                for half = (* 0.04 (seventh cell))
                for points = (reduce #'append (%cell-strokes cell nil))
                for left = (- (reduce #'min points :key #'first) half)
                for top = (- (reduce #'min points :key #'second) half)
                collect (list left top
                              (- (+ (reduce #'max points :key #'first) half) left)
                              (- (+ (reduce #'max points :key #'second) half) top))))))

(defun %pattern-p (pattern x y width height)
  "Whether PATTERN has ink at the point X, Y of a box of WIDTH by HEIGHT."
  (flet ((frame () (or (< x 1) (< y 1) (< (- width x) 1) (< (- height y) 1))))
    (ecase pattern
      (:solid t)
      (:outline (frame))
      (:bar (< x 1))
      (:middle-bar (<= -1/2 (- y (/ height 2)) 1/2))
      (:underline (< (- height y) 1))
      (:frame-and-bar (or (frame) (<= -1/2 (- x (/ width 2)) 1/2)))
      (:crossed-frame (or (frame) (< (abs (- (/ x width) (/ y height))) 1/16)))
      (:hatch (< (mod (+ x y) 4) 1))
      (:checkerboard (evenp (+ (floor x) (floor y)))))))

(defun pattern-text (scope pattern)
  "A text painter that draws PATTERN in the boxes of SCOPE."
  (lambda (operation measurer)
    (let ((boxes (%text-boxes scope operation measurer)))
      (lambda (x y)
        (if (loop for (left top width height) in boxes
                  thereis (and (<= left x) (< x (+ left width)) (<= top y) (< y (+ top height))
                               (%pattern-p pattern (- x left) (- y top) width height)))
            1
            0)))))

(defun filled-text ()
  "A text painter that draws the glyphs with their counters filled, as a wrong fill rule does."
  (lambda (operation measurer)
    (let ((outlines (loop for cell in (%ink-cells operation measurer)
                          append (loop for stroke in (%cell-strokes cell nil)
                                       when (< 20 (length stroke)) collect stroke)))
          (glyphs (funcall (glyph-text) operation measurer)))
      (lambda (x y)
        (if (loop for outline in outlines thereis (/= 0 (%winding outline x y)))
            1
            (funcall glyphs x y))))))

(defvar *oracle-text* (glyph-text)
  "The text painter of the reference rasteriser.")
