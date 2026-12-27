(in-package #:canvas-protocol)

;;; Draw lists: the box of a whole list (0.21.0, canvas-protocol#85).
;;;
;;; An outline is a list of parts (CLOSED-P . PIECES). A piece is a line or a curve,
;;; (START END START-TANGENT END-TANGENT FURTHEST): points and tangents are (x y), FURTHEST is NIL
;;; for a line, else a function of LX and LY: the greatest LX x + LY y inside the curve, or NIL
;;; when an end has it. An edge of the box is the greatest value of such a sum (REACH), with a row
;;; of the transform for LX and LY, so a turned curve has its own box and not that of its box.
;;; Numbers stay as exact as they come where nothing is turned.

(defun %length (x y)
  (cond ((zerop y) (abs x))
        ((zerop x) (abs y))
        (t (sqrt (coerce (+ (* x x) (* y y)) 'double-float)))))

(defun %cosine-sine (degrees)
  "Two values; a quarter turn has no rounding error in it."
  (multiple-value-bind (quarter rest) (floor degrees 90)
    (if (zerop rest)
        (ecase (mod quarter 4)
          (0 (values 1 0))
          (1 (values 0 1))
          (2 (values -1 0))
          (3 (values 0 -1)))
        (let ((angle (* degrees (/ pi 180))))
          (values (cos angle) (sin angle))))))

;;; ---- outlines ----

(defun %tangent (from to)
  (list (- (first to) (first from)) (- (second to) (second from))))

(defun %same-place-p (p q)
  (< (apply #'%length (%tangent p q)) 1d-9))

(defun %line-piece (from to)
  (let ((tangent (%tangent from to)))
    (list from to tangent tangent nil)))

(defun %turning-places (values)
  "Where between 0 and 1 the Bezier curve with the control VALUES, three or four, turns round."
  (destructuring-bind (s0 s1 s2 &optional s3) values
    (multiple-value-bind (a b c)
        (if s3
            (values (+ (- s3 s0) (* 3 (- s1 s2))) (* 2 (+ s0 (* -2 s1) s2)) (- s1 s0))
            (values 0 (+ s0 (* -2 s1) s2) (- s1 s0)))
      (remove-if-not (lambda (place) (< 0 place 1))
                     (if (zerop a)
                         (unless (zerop b) (list (/ (- c) b)))
                         (let ((d (- (* b b) (* 4 a c))))
                           (unless (minusp d)
                             (let ((root (sqrt (coerce d 'double-float))))
                               (list (/ (- root b) (* 2 a)) (/ (- (+ root b)) (* 2 a)))))))))))

(defun %bezier-value (values place)
  (loop while (rest values)
        do (setf values (loop for (a b) on values
                              while b
                              collect (+ a (* place (- b a)))))
        finally (return (first values))))

(defun %curve-piece (points)
  "The Bezier curve with the control POINTS, or NIL when they are all one."
  (let* ((from (first points)) (to (first (last points)))
         (second (find from (rest points) :test-not #'%same-place-p))
         (last (find to (rest (reverse points)) :test-not #'%same-place-p)))
    (when (and second last)
      (list from to (%tangent from second) (%tangent last to)
            (lambda (lx ly)
              (let ((values (loop for (x y) in points collect (+ (* lx x) (* ly y)))))
                (loop for place in (%turning-places values)
                      maximize (%bezier-value values place))))))))

(defun %arc-piece (x y width height start sweep)
  "The part of the oval in the box, or NIL when that is one point."
  (let* ((rx (/ width 2)) (ry (/ height 2)) (cx (+ x rx)) (cy (+ y ry)) (way (signum sweep)))
    (unless (or (zerop sweep) (= 0 rx ry))
      (flet ((place (angle)
               (multiple-value-bind (cosine sine) (%cosine-sine angle)
                 (list (+ cx (* rx cosine)) (+ cy (* ry sine)))))
             (tangent (angle)
               (multiple-value-bind (cosine sine) (%cosine-sine angle)
                 (list (* way (- rx) sine) (* way ry cosine)))))
        (let ((end (+ start sweep)))
          (list (place start) (place end) (tangent start) (tangent end)
                (lambda (lx ly)
                  (let ((px (* lx rx)) (py (* ly ry)))
                    (unless (= 0 px py)
                      (let ((angle (* (atan (coerce py 'double-float) (coerce px 'double-float))
                                      (/ 180 pi))))
                        (when (<= (mod (* way (- angle start)) 360) (abs sweep))
                          (+ (* lx cx) (* ly cy) (%length px py)))))))))))))

(defun %path-outline (segments)
  (let ((outline '()) (pieces '()) (start nil) (here nil))
    (labels ((add (piece)
               (when piece
                 (push piece pieces)
                 (setf here (second piece))))
             (to (point)
               (unless (%same-place-p here point) (add (%line-piece here point))))
             (finish (closed)
               (when closed (to start))
               (when pieces (push (cons closed (nreverse pieces)) outline))
               (setf pieces '() here start)))
      (loop for (kind . numbers) in segments
            do (ecase kind
                 (:move (when here (finish nil))
                        (setf start numbers here numbers))
                 (:line (to numbers))
                 ((:quad :cubic)
                  (add (%curve-piece (cons here (loop for (x y) on numbers by #'cddr collect (list x y))))))
                 (:arc (let ((piece (apply #'%arc-piece numbers)))
                         (when piece
                           (to (first piece))
                           (add piece))))
                 (:close (finish t))))
      (finish nil)
      (nreverse outline))))

(defun %box-outline (x y width height)
  (%path-outline `((:move ,x ,y) (:line ,(+ x width) ,y) (:line ,(+ x width) ,(+ y height))
                   (:line ,x ,(+ y height)) (:close))))

(defun %rounded-outline (x y width height radii)
  ;; radii too large for a side shrink together, as everywhere
  (destructuring-bind (tl tr br bl) radii
    (let ((share (loop with least = 1
                       for (room . used) in `((,width . ,(+ tl tr)) (,width . ,(+ bl br))
                                              (,height . ,(+ tl bl)) (,height . ,(+ tr br)))
                       when (< room used) do (setf least (min least (/ room used)))
                       finally (return least)))
          (right (+ x width)) (bottom (+ y height)))
      (flet ((corner (cx cy radius angle)
               (let ((r (* share radius)))
                 ;; CX and CY are -1 or 1: on which side of the corner the centre lies
                 (if (zerop r)
                     `(:line ,(if (= 1 cx) x right) ,(if (= 1 cy) y bottom))
                     `(:arc ,(if (= 1 cx) x (- right (* 2 r))) ,(if (= 1 cy) y (- bottom (* 2 r)))
                            ,(* 2 r) ,(* 2 r) ,angle 90)))))
        (%path-outline (list (list :move x (+ y (* share tl)))
                             (corner 1 1 tl 180) (corner -1 1 tr 270) (corner -1 -1 br 0) (corner 1 -1 bl 90)
                             '(:close)))))))

(defun %text-outline (measurer string x y style width)
  "The boxes of the lines that have something in them."
  (with-text-layout (layout measurer string style width)
    (loop for line in (text-layout-lines layout)
          when (plusp (getf line :width))
            append (%box-outline (+ x (getf line :x)) (+ y (getf line :y))
                                 (getf line :width) (getf line :height)))))

(defun %moved-outline (outline dx dy)
  (flet ((moved (point) (list (+ dx (first point)) (+ dy (second point)))))
    (loop for (closed . pieces) in outline
          collect (cons closed
                        (loop for (from to start-tangent end-tangent furthest) in pieces
                              collect (list (moved from) (moved to) start-tangent end-tangent
                                            (when furthest
                                              (let ((furthest furthest))
                                                (lambda (lx ly)
                                                  (let ((value (funcall furthest lx ly)))
                                                    (when value (+ value (* lx dx) (* ly dy)))))))))))))

(defun %operation-outline (operation measurer)
  "=> the outline of OPERATION, one that draws or clips, and its stroke when that is what it draws."
  (destructuring-bind (kind . parts) operation
    (flet ((stroke (paint) (when (eq :stroke (first paint)) paint)))
      (ecase kind
        ((:rect :oval)
         (destructuring-bind (x y width height &optional paint) parts
           (values (if (eq kind :rect)
                       (%box-outline x y width height)
                       (let ((piece (%arc-piece x y width height 0 360)))
                         (when piece (list (list t piece)))))
                   (stroke paint))))
        (:rounded-rect
         (destructuring-bind (x y width height radii &optional paint) parts
           (values (%rounded-outline x y width height radii) (stroke paint))))
        (:line
         (destructuring-bind (x0 y0 x1 y1 paint) parts
           (values (%path-outline `((:move ,x0 ,y0) (:line ,x1 ,y1))) (stroke paint))))
        (:path
         (destructuring-bind (segments rule &optional paint) parts
           (declare (ignore rule))
           (values (%path-outline segments) (stroke paint))))
        (:text (destructuring-bind (string x y style width) parts
                 (%text-outline measurer string x y style width)))
        (:image (apply #'%box-outline (subseq parts 1 5)))
        (:shadow (destructuring-bind (shape color blur dx dy) parts
                   (declare (ignore color blur))
                   (%moved-outline (%operation-outline shape measurer) dx dy)))
        (:clip-rect (apply #'%box-outline parts))
        (:clip-rounded-rect (apply #'%rounded-outline parts))
        (:clip-path (%path-outline (first parts)))))))

;;; ---- how far an outline reaches ----

(defun %join-reach (at half before after stroke lx ly)
  "How far the join of STROKE at a corner reaches, whose value is AT, or NIL."
  (let ((l1 (apply #'%length before)) (l2 (apply #'%length after)))
    (unless (or (zerop l1) (zerop l2))
      (destructuring-bind (x1 y1 x2 y2) (list (/ (first before) l1) (/ (second before) l1)
                                              (/ (first after) l2) (/ (second after) l2))
        (let ((cross (- (* x1 y2) (* y1 x2)))
              (room (+ 1 (* x1 x2) (* y1 y2))))
          (ecase (getf (cddr stroke) :join)
            (:round (+ at (* half (%length lx ly))))
            (:bevel nil)
            (:miter
             ;; the tip is half the width times (n1 + n2) / (1 + n1 n2) from the corner
             (when (and (< 1d-9 (abs cross))
                        (<= 2 (* (expt (getf (cddr stroke) :miter-limit) 2) room)))
               (+ at (/ (* (signum cross) half (- (* lx (+ y1 y2)) (* ly (+ x1 x2)))) room))))))))))

(defun %reach (outline stroke lx ly)
  "The greatest LX x + LY y of what OUTLINE draws, filled or with STROKE; NIL when that is nothing."
  (let ((best nil) (half (if stroke (/ (getf (cddr stroke) :width) 2) 0)) (norm (%length lx ly)))
    (labels ((note (value) (when (and value (or (null best) (< best value))) (setf best value)))
             (at (point) (+ (* lx (first point)) (* ly (second point))))
             (side (tangent)
               ;; half the width, across the line
               (destructuring-bind (x y) tangent
                 (let ((length (%length x y)))
                   (if (zerop length) (* half norm) (* half (/ (abs (- (* lx y) (* ly x))) length))))))
             (cap (point tangent way)
               (ecase (getf (cddr stroke) :cap)
                 (:butt)
                 (:round (note (+ (at point) (* half norm))))
                 (:square
                  (let ((length (apply #'%length tangent)))
                    (unless (zerop length)
                      (note (+ (at point) (side tangent) (* way half (/ (at tangent) length))))))))))
      (loop for (closed . pieces) in outline
            do (loop for (from to start-tangent end-tangent furthest) in pieces
                     for inside = (and furthest (funcall furthest lx ly))
                     do (note (+ (at from) (side start-tangent)))
                        (note (+ (at to) (side end-tangent)))
                        (when inside (note (+ inside (* half norm)))))
               (when stroke
                 (loop for (before after) on (if closed (append pieces (list (first pieces))) pieces)
                       while after
                       do (note (%join-reach (at (second before)) half (fourth before) (third after)
                                             stroke lx ly)))
                 (unless closed
                   (destructuring-bind (from to start-tangent end-tangent furthest) (first pieces)
                     (declare (ignore to end-tangent furthest))
                     (cap from start-tangent -1))
                   (destructuring-bind (from to start-tangent end-tangent furthest) (first (last pieces))
                     (declare (ignore from start-tangent furthest))
                     (cap to end-tangent 1))))))
    best))

;;; ---- the list ----

(defun %transformed (matrix operation)
  "MATRIX, (a b c d e f), for what follows OPERATION, one that transforms."
  (destructuring-bind (a b c d e f) matrix
    (flet ((then (ma mb mc md me mf)
             (list (+ (* a ma) (* c mb)) (+ (* b ma) (* d mb))
                   (+ (* a mc) (* c md)) (+ (* b mc) (* d md))
                   (+ (* a me) (* c mf) e) (+ (* b me) (* d mf) f))))
      (destructuring-bind (kind . parts) operation
        (ecase kind
          (:transform (apply #'then parts))
          (:translate (then 1 0 0 1 (first parts) (second parts)))
          (:scale (then (first parts) 0 0 (second parts) 0 0))
          (:rotate (multiple-value-bind (cosine sine) (%cosine-sine (first parts))
                     (then cosine sine (- sine) cosine 0 0))))))))

(defun %outline-edges (matrix outline stroke)
  "(left top right bottom) of OUTLINE seen through MATRIX, or NIL."
  (destructuring-bind (a b c d e f) matrix
    (let ((right (%reach outline stroke a c)))
      (when right
        (list (- e (%reach outline stroke (- a) (- c)))
              (- f (%reach outline stroke (- b) (- d)))
              (+ e right)
              (+ f (%reach outline stroke b d)))))))

(defun %common-edges (one other)
  "The edges of what the two boxes share; NIL is no box, :ALL everything."
  (cond ((or (null one) (null other)) nil)
        ((eq one :all) other)
        ((eq other :all) one)
        (t (let ((edges (append (mapcar #'max (subseq one 0 2) (subseq other 0 2))
                                (mapcar #'min (subseq one 2) (subseq other 2)))))
             (destructuring-bind (left top right bottom) edges
               (when (and (< left right) (< top bottom)) edges))))))

(defun draw-list-bounds (draw-list &key (measurer (make-fixed-measurer)))
  "The box (x y width height) of what DRAW-LIST draws, in the coordinates the list starts with, or
NIL when it draws nothing. Transforms, saves, layers and clips count, a stroke with its width,
joins and caps, a curve and an arc with the part that is drawn, also turned.

A text is where MEASURER puts its lines. The default knows no font: every character is as wide as
MAKE-FIXED-MEASURER says, so ask with the measurer of what draws (RENDERER-MEASURER) when that has
one.

The box is larger than the picture in these cases: a clip counts as its upright box, dashes as a
whole line, and a colour that nobody sees like any other. A blur is not in it: its halo has no
end. A list that is not valid is INVALID-DRAW-LIST, what is no measurer a TYPE-ERROR."
  (check-type measurer text-measurer)
  (validate-draw-list draw-list)
  (let ((matrix '(1 0 0 1 0 0)) (clip :all) (kept '()) (all nil))
    (dolist (operation draw-list)
      (case (first operation)
        ((:save :layer) (push (cons matrix clip) kept))
        (:restore (destructuring-bind (matrix-before . clip-before) (pop kept)
                    (setf matrix matrix-before clip clip-before)))
        ((:translate :scale :rotate :transform) (setf matrix (%transformed matrix operation)))
        ((:clip-rect :clip-rounded-rect :clip-path)
         (setf clip (%common-edges clip (%outline-edges matrix (%operation-outline operation measurer) nil))))
        (t (when clip
             (multiple-value-bind (outline stroke) (%operation-outline operation measurer)
               (let ((edges (%outline-edges matrix outline stroke)))
                 ;; with itself: NIL for a box without an area, which draws nothing
                 (setf edges (%common-edges (%common-edges edges edges) clip))
                 (when edges
                   (setf all (if all
                                 (append (mapcar #'min (subseq all 0 2) (subseq edges 0 2))
                                         (mapcar #'max (subseq all 2) (subseq edges 2)))
                                 edges)))))))))
    (when all
      (destructuring-bind (left top right bottom) all
        (list left top (- right left) (- bottom top))))))
