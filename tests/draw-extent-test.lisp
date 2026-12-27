(in-package #:canvas-protocol/tests)

;;; 0.21.0 (canvas-protocol#85): the box of a whole draw list, and the backend a page draws with.

(defparameter *thin* (make-stroke-paint *red* :width 2))

(deftest-parametrize draw-list-bounds-exact
    ((list box)
     :ids ("nothing" "state-only" "a-move-only" "rect" "empty-fill" "two" "stroked-rect" "flat-line"
           "square-line" "round-line" "shadow" "image" "quarter-arc" "half-arc" "quad" "translate" "scale"
           "mirror" "quarter-turn" "transform" "restore" "layer" "clip" "clip-rounded" "clip-path" "clip-out"
           "clip-turned-off" "clip-moved" "nested")
     ('() nil)
     ((list (draw-save) (draw-translate 5 5) (draw-restore)) nil)
     ((list (draw-path '((:move 5 5)) *red*)) nil)
     ((list (draw-rect 1 2 3 4 *red*)) '(1 2 3 4))
     ((list (draw-rect 1 2 30 0 *red*)) nil)
     ((list (draw-rect 0 0 2 2 *red*) (draw-oval 10 20 4 6 *red*)) '(0 0 14 26))
     ((list (draw-rect 10 10 20 20 *thin*)) '(9 9 22 22))
     ((list (draw-line 0 5 10 5 *thin*)) '(0 4 10 2))
     ((list (draw-line 0 5 10 5 (make-stroke-paint *red* :width 2 :cap :square))) '(-1 4 12 2))
     ((list (draw-line 0 5 10 5 (make-stroke-paint *red* :width 2 :cap :round))) '(-1 4 12 2))
     ((list (draw-shadow '(:rect 1 2 3 4) *red* :blur 9 :dx 3 :dy 5)) '(4 7 3 4))
     ((list (draw-image "a" 1 2 30 40)) '(1 2 30 40))
     ((list (draw-path '((:move 10 5) (:arc 0 0 10 10 0 90)) *red*)) '(5 5 5 5))
     ;; the gauge: half an oval is half as high
     ((list (draw-path '((:move 0 50) (:arc 0 0 100 100 180 180)) *red*)) '(0 0 100 50))
     ((list (draw-path '((:move 0 0) (:quad 5 10 10 0)) *red*)) '(0 0 10 5))
     ((list (draw-translate 5 6) (draw-rect 1 2 3 4 *red*)) '(6 8 3 4))
     ((list (draw-scale 2 3) (draw-rect 10 10 20 20 *thin*)) '(18 27 44 66))
     ((list (draw-scale -1 1) (draw-rect 1 2 3 4 *red*)) '(-4 2 3 4))
     ((list (draw-rotate 90) (draw-rect 1 2 3 4 *red*)) '(-6 1 4 3))
     ((list (draw-transform 1 0 1 1 0 0) (draw-rect 0 0 10 10 *red*)) '(0 0 20 10))
     ((list (draw-save) (draw-translate 100 100) (draw-restore) (draw-rect 1 2 3 4 *red*)) '(1 2 3 4))
     ((list (draw-layer 1/2) (draw-translate 1 1) (draw-rect 1 2 3 4 *red*) (draw-restore)
            (draw-rect 0 0 1 1 *red*))
      '(0 0 5 7))
     ((list (draw-clip-rect 0 0 10 10) (draw-rect 5 5 100 100 *red*)) '(5 5 5 5))
     ((list (draw-clip-rounded-rect 0 0 10 10 3) (draw-rect 5 5 100 100 *red*)) '(5 5 5 5))
     ((list (draw-clip-path '((:move 0 0) (:line 20 0) (:line 0 20) (:close))) (draw-rect 5 -5 100 100 *red*))
      '(5 0 15 20))
     ((list (draw-clip-rect 0 0 10 10) (draw-rect 50 50 10 10 *red*)) nil)
     ((list (draw-save) (draw-clip-rect 0 0 10 10) (draw-restore) (draw-rect 50 50 10 10 *red*)) '(50 50 10 10))
     ((list (draw-translate 5 5) (draw-clip-rect 0 0 10 10) (draw-translate -5 -5) (draw-rect 0 0 100 100 *red*))
      '(5 5 10 10))
     ((list (draw-clip-rect 0 0 10 10) (draw-clip-rect 5 5 10 10) (draw-rect 0 0 100 100 *red*)) '(5 5 5 5)))
  (let ((bounds (draw-list-bounds list)))
    (ok (if (and box bounds)
            (every (lambda (a b) (< (abs (- a b)) 1d-9)) box bounds)
            (eq box bounds))
        (format nil "~S is ~S" bounds box))))

(deftest draw-list-bounds-numbers
  (ok (equal '(9 9 22 22) (draw-list-bounds (list (draw-rect 10 10 20 20 *thin*))))
      "what is given in integers and stands upright stays exact")
  (ok (equal '(-6 1 4 3) (draw-list-bounds (list (draw-rotate 90) (draw-rect 1 2 3 4 *red*))))
      "a quarter turn too"))

(deftest draw-list-bounds-joins
  (flet ((top (&rest keys)
           ;; a peak at (10, 10), 90 degrees wide
           (second (draw-list-bounds
                    (list (draw-path '((:move 0 20) (:line 10 10) (:line 20 20))
                                     (apply #'make-stroke-paint *red* :width 2 keys)))))))
    (ok (< (abs (- (top) (- 10 (sqrt 2d0)))) 1d-9) "a miter sticks out")
    (ok (< (abs (- (top :join :round) 9)) 1d-9) "a round join by half the width")
    (ok (< (abs (- (top :join :bevel) (- 10 (sqrt 1/2)))) 1d-6) "a bevel less")
    (ok (< (abs (- (top :miter-limit 1) (- 10 (sqrt 1/2)))) 1d-6) "a miter over its limit is a bevel")))

(deftest draw-list-bounds-text
  (let ((measurer (make-fixed-measurer)) (style (make-text-style :size 10)))
    (ok (equal '(5 7 15 15) (draw-list-bounds (list (draw-text "abc" 5 7 style)))) "the measurer's lines")
    (ok (equal '(5 7 15 15) (draw-list-bounds (list (draw-text "abc" 5 7 style :width 100)) :measurer measurer))
        "not the wrap width")
    (ok (equal '(90 7 15 15)
               (draw-list-bounds (list (draw-text "abc" 5 7 (make-text-style :size 10 :align :end) :width 100))))
        "where the lines stand")
    (ok (equal '(5 7 10 30) (draw-list-bounds (list (draw-text "ab cd" 5 7 style :width 10)))))
    (ok (null (draw-list-bounds (list (draw-text "" 5 7 style)))))
    (ok (equal '(5 7 30 15)
               (draw-list-bounds (list (draw-text "abc" 5 7 style)) :measurer (make-fixed-measurer :advance 1)))
        "another measurer, another box")))

(deftest draw-list-bounds-refusals
  (ok (signals (draw-list-bounds '((:rect 1 2))) 'invalid-draw-list))
  (ok (signals (draw-list-bounds (list (draw-save))) 'invalid-draw-list) "a save that is not closed")
  (ok (signals (draw-list-bounds '() :measurer 1) 'type-error)))

(defun inked-box (list size)
  "The box of the pixels of a SIZE by SIZE picture that LIST touches, by the oracle."
  (let ((pixels (oracle-render list size size)) (left size) (top size) (right 0) (bottom 0))
    (dotimes (y size (list left top (- right left) (- bottom top)))
      (dotimes (x size)
        (when (plusp (nth-value 3 (funcall pixels x y)))
          (setf left (min left x) top (min top y) right (max right (1+ x)) bottom (max bottom (1+ y))))))))

(deftest-parametrize draw-list-bounds-are-where-the-ink-is
    ((operations)
     :ids ("turned-rect" "turned-stroke" "turned-oval" "oval-stroke" "sheared-round" "cubic" "cubic-stroke"
           "arc-stroke" "counter-arc" "zigzag" "zigzag-square" "triangle" "scaled-stroke" "rounded")
     ((list (draw-rotate 30) (draw-rect 0 0 40 20 *red*)))
     ((list (draw-rotate 30) (draw-rect 0 0 40 20 (make-stroke-paint *red* :width 6))))
     ((list (draw-rotate 30) (draw-oval -20 -10 60 20 *red*)))
     ((list (draw-rotate 30) (draw-oval -20 -10 60 20 (make-stroke-paint *red* :width 6))))
     ((list (draw-transform 1 1/4 1/2 1 0 0) (draw-line 0 0 30 10 (make-stroke-paint *red* :width 10 :cap :round))))
     ((list (draw-path '((:move -20 0) (:cubic -10 60 20 -60 40 10)) *red*)))
     ((list (draw-path '((:move -20 0) (:cubic -10 60 20 -60 40 10)) (make-stroke-paint *red* :width 6))))
     ((list (draw-path '((:move 30 0) (:arc -30 -30 60 60 0 200)) (make-stroke-paint *red* :width 8))))
     ((list (draw-path '((:move 30 0) (:arc -30 -20 60 40 0 -130)) (make-stroke-paint *red* :width 8))))
     ((list (draw-path '((:move -30 0) (:line 0 30) (:line 10 -20) (:line 40 10))
                       (make-stroke-paint *red* :width 6))))
     ((list (draw-path '((:move -30 0) (:line 0 30) (:line 10 -20) (:line 40 10))
                       (make-stroke-paint *red* :width 6 :cap :square :join :round))))
     ((list (draw-path '((:move -30 20) (:line 30 20) (:line 0 -20) (:close))
                       (make-stroke-paint *red* :width 6))))
     ((list (draw-scale 3/2 1) (draw-rotate 45) (draw-rect -10 -10 20 20 (make-stroke-paint *red* :width 4))))
     ((list (draw-rotate 45) (draw-rounded-rect -25 -25 50 50 12 *red*))))
  (let* ((size 160)
         (list (append (list (draw-translate 80 80)) operations))
         (bounds (draw-list-bounds list))
         (inked (inked-box list size)))
    (flet ((edges (box) (destructuring-bind (x y width height) box (list x y (+ x width) (+ y height)))))
      (ok (every (lambda (a b) (<= (abs (- a b)) 1.2)) (edges bounds) (edges inked))
          (format nil "~A, inked ~A" (mapcar #'float bounds) inked)))))

;;; ---- the backend of a page ----

(defclass outline-backend (drawing-backend) ()
  (:documentation "Draws no more than an element with what it was asked."))

(defmethod render-drawing ((backend outline-backend) draw-list &key width height id image-href)
  (el :svg (list :width (or width "100%") :height height :id id
                 :data-count (length draw-list) :data-image (and image-href (funcall image-href "a")))))

(deftest drawing-backend-missing-test
  (let ((*drawing-backend* nil))
    (ok (signals (drawing-node (list (draw-rect 0 0 1 1 *red*))) 'drawing-backend-missing))
    (ok (signals (drawing-node '()) 'canvas-error))
    (ok (search "width=\"5\""
                (to-html (handler-bind ((drawing-backend-missing
                                          (lambda (c) (use-value (make-instance 'outline-backend) c))))
                           (drawing-node '() :width 5 :height 5))))
        "another backend by a restart, as for a chart")))

(deftest drawing-backend-test
  (let ((*drawing-backend* (make-instance 'outline-backend))
        (list (list (draw-rect 10 10 20 20 *thin*))))
    (ok (typep *drawing-backend* 'draw-renderer) "what it cannot draw is asked as of any renderer")
    (ok (equal "<svg width=\"40\" height=\"30\" id=\"a\" data-count=\"1\" data-image=\"/x/a\"></svg>"
               (to-html (drawing-node list :width 40 :height 30 :id "a"
                                           :image-href (lambda (source) (format nil "/x/~A" source))))))
    (ok (search "width=\"100%\" height=\"31\"" (to-html (drawing-node list)))
        "no height: down to the lower end")
    (ok (search "height=\"0\"" (to-html (drawing-node '()))))
    (ok (signals (drawing-node '((:rect 1 2))) 'invalid-draw-list) "checked before a backend sees it")
    (ok (signals (drawing-node list :width -1) 'canvas-error))
    (ok (signals (drawing-node list :height "3") 'canvas-error))))

(deftest drawing-exports
  (dolist (name '("DRAW-LIST-BOUNDS" "*DRAWING-BACKEND*" "DRAWING-BACKEND" "RENDER-DRAWING" "DRAWING-NODE"
                  "DRAWING-BACKEND-MISSING" "DRAWING-BACKEND-MISSING-DRAW-LIST"))
    (ok (eq :external (nth-value 1 (find-symbol name :canvas-protocol))) name)))
