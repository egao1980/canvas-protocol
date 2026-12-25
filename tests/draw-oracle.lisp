(in-package #:canvas-protocol/tests)

;;; A small reference rasteriser for the conformance cases of 0.12.0. It reads
;;; a draw list as the plain data the contract says it is and answers a pixel
;;; function. It samples each pixel at its centre and does no antialiasing: the
;;; cases never probe within 2 pixels of an edge. It blurs rectangles only.
;;; *ORACLE-BUG* switches on one deliberate defect, to prove that the cases and
;;; the judge catch it.

(defvar *oracle-bug* nil "A keyword naming one deliberate defect of the oracle, or NIL.")

(defun %bug-p (name) (eq *oracle-bug* name))

;;; Matrices (a b c d e f): x' = a x + c y + e, y' = b x + d y + f.

(defun %m* (m n)
  "The matrix that applies N first, then M."
  (destructuring-bind (a b c d e f) m
    (destructuring-bind (a2 b2 c2 d2 e2 f2) n
      (list (+ (* a a2) (* c b2)) (+ (* b a2) (* d b2))
            (+ (* a c2) (* c d2)) (+ (* b c2) (* d d2))
            (+ (* a e2) (* c f2) e) (+ (* b e2) (* d f2) f)))))

(defun %m-inverse-point (m x y)
  "The user point that M sends to the device point; far away when M has no inverse, so
that nothing is drawn."
  (destructuring-bind (a b c d e f) m
    (let ((det (- (* a d) (* b c))) (x0 (- x e)) (y0 (- y f)))
      (if (zerop det)
          (list -1000000 -1000000)
          (list (/ (- (* d x0) (* c y0)) det) (/ (- (* a y0) (* b x0)) det))))))

(defun %rotation (degrees)
  (when (%bug-p :counter-clockwise) (setf degrees (- degrees)))
  (case (mod degrees 360)
    (0 '(1 0 0 1 0 0))
    (90 '(0 1 -1 0 0 0))
    (180 '(-1 0 0 -1 0 0))
    (270 '(0 -1 1 0 0 0))
    (t (let ((r (* degrees (/ pi 180))))
         (list (cos r) (sin r) (- (sin r)) (cos r) 0 0)))))

;;; Outlines: a list of (points . closed-p), a point is (x y).

(defun %arc-points (x y w h start sweep)
  "Angles in degrees from the positive x axis, positive towards positive y (clockwise on screen)."
  (let ((cx (+ x (/ w 2))) (cy (+ y (/ h 2)))
        (steps (max 1 (ceiling (abs sweep) 5)))
        (sign (if (%bug-p :counter-clockwise) -1 1)))
    (loop for i from 0 to steps
          for angle = (* (+ start (* sweep (/ i steps))) (/ pi 180))
          collect (list (+ cx (* (/ w 2) (cos angle))) (+ cy (* sign (/ h 2) (sin angle)))))))

(defun %path-outlines (segments)
  (let ((outlines '()) (current '()) (closed nil))
    (flet ((finish ()
             (when (cdr current) (push (cons (reverse current) closed) outlines))
             (setf current '() closed nil))
           (curve (controls)
             ;; CONTROLS: the points after the current one; de Casteljau at 16 steps
             (if (%bug-p :control-polygon)
                 (dolist (p controls) (push p current))
                 (let ((points (cons (first current) controls)))
                   (loop for i from 1 to 16
                         for u = (/ i 16)
                         do (push (loop with level = points
                                        while (cdr level)
                                        do (setf level
                                                 (loop for (p q) on level while q
                                                       collect (mapcar (lambda (a b)
                                                                         (+ (* (- 1 u) a) (* u b)))
                                                                       p q)))
                                        finally (return (first level)))
                                  current))))))
      (dolist (s segments)
        (ecase (first s)
          (:move (finish) (push (rest s) current))
          (:line (push (rest s) current))
          (:quad (destructuring-bind (cx cy x y) (rest s)
                   (curve (list (list cx cy) (list x y)))))
          (:cubic (destructuring-bind (ax ay bx by x y) (rest s)
                    (curve (list (list ax ay) (list bx by) (list x y)))))
          (:arc (dolist (p (apply #'%arc-points (rest s))) (push p current)))
          (:close (when current
                    (let ((start (car (last current))))
                      (setf closed t)
                      (finish)
                      (push start current))))))
      (finish))
    (nreverse outlines)))

(defun %shape-outlines (shape)
  "SHAPE: (:rect x y w h), (:rounded-rect x y w h radii), (:oval x y w h), (:line x0 y0 x1 y1)
or (:path segments rule)."
  (ecase (first shape)
    (:rect (destructuring-bind (x y w h) (rest shape)
             (list (cons (list (list x y) (list (+ x w) y) (list (+ x w) (+ y h)) (list x (+ y h)))
                         t))))
    (:oval (list (cons (apply #'%arc-points (append (rest shape) '(0 360))) t)))
    (:rounded-rect
     (destructuring-bind (x y w h (tl tr br bl)) (rest shape)
       (flet ((corner (cx cy r start) (%arc-points (- cx r) (- cy r) (* 2 r) (* 2 r) start 90)))
         (list (cons (append (corner (+ x tl) (+ y tl) tl 180)
                             (corner (- (+ x w) tr) (+ y tr) tr 270)
                             (corner (- (+ x w) br) (- (+ y h) br) br 0)
                             (corner (+ x bl) (- (+ y h) bl) bl 90))
                     t)))))
    (:line (destructuring-bind (x0 y0 x1 y1) (rest shape)
             (list (cons (list (list x0 y0) (list x1 y1)) nil))))
    (:path (%path-outlines (second shape)))))

(defun %winding (points x y)
  (let ((n 0))
    (loop for (p q) on (append points (list (first points)))
          while q
          do (destructuring-bind (x0 y0) p
               (destructuring-bind (x1 y1) q
                 (when (not (eq (<= y0 y) (<= y1 y)))
                   (when (> (+ x0 (* (- y y0) (/ (- x1 x0) (- y1 y0)))) x)
                     (incf n (if (< y0 y1) 1 -1)))))))
    n))

(defun %inside-p (outlines rule x y)
  "Filling closes every outline."
  (let ((w (loop for (points) in outlines sum (%winding points x y))))
    (if (and (eq rule :evenodd) (not (%bug-p :ignore-fill-rule))) (oddp w) (/= w 0))))

;;; Strokes

(defun %distance (p q) (sqrt (+ (expt (- (first p) (first q)) 2) (expt (- (second p) (second q)) 2))))

(defun %unit (p q)
  (let ((d (%distance p q)))
    (list (/ (- (first q) (first p)) d) (/ (- (second q) (second p)) d))))

(defun %on-segment-p (x y p q half before after)
  "Within HALF of the line through P and Q, from BEFORE before P to AFTER after Q."
  (let* ((length (%distance p q))
         (d (%unit p q))
         (rx (- x (first p))) (ry (- y (second p)))
         (along (+ (* rx (first d)) (* ry (second d))))
         (across (- (* rx (second d)) (* ry (first d)))))
    (and (<= (abs across) half) (<= (- before) along (+ length after)))))

(defun %join-covers-p (x y p corner q half join limit)
  (let* ((d1 (%unit p corner)) (d2 (%unit corner q))
         (cross (- (* (first d1) (second d2)) (* (second d1) (first d2)))))
    (cond ((< (abs cross) 1d-9) nil)
          ((eq join :round) (<= (%distance (list x y) corner) half))
          (t (let* ((s (if (plusp cross) 1 -1))
                    (n1 (list (* s (second d1)) (* s (- (first d1)))))
                    (n2 (list (* s (second d2)) (* s (- (first d2)))))
                    (dot (+ (* (first n1) (first n2)) (* (second n1) (second n2))))
                    (a (mapcar (lambda (c n) (+ c (* half n))) corner n1))
                    (b (mapcar (lambda (c n) (+ c (* half n))) corner n2))
                    (tip (mapcar (lambda (c u v) (+ c (* half (/ (+ u v) (+ 1 dot))))) corner n1 n2))
                    (miter (and (not (%bug-p :bevel-joins-only))
                                (or (%bug-p :miter-joins-only)
                                    (and (eq join :miter) (<= (sqrt (/ 2 (+ 1 dot))) limit))))))
               (/= 0 (%winding (if miter (list corner a tip b) (list corner a b)) x y)))))))

(defun %dash-pieces (points dashes offset)
  "POINTS cut into the polylines of the dashes that are drawn."
  (let* ((n (length dashes)) (i 0) (remaining (first dashes)) (on t) (pieces '()))
    (flet ((next () (setf i (mod (1+ i) n) remaining (nth i dashes) on (not on))))
      (let ((skip (mod offset (reduce #'+ dashes))))
        (loop while (> skip 0)
              do (let ((take (min skip remaining)))
                   (decf skip take) (decf remaining take)
                   (when (<= remaining 0) (next)))))
      (let ((piece (and on (list (first points)))))
        (loop for (p q) on points
              while q
              do (let ((length (%distance p q)) (done 0))
                   (loop while (< done (- length 1d-9))
                         do (let ((take (min remaining (- length done))))
                              (incf done take) (decf remaining take)
                              (let ((point (mapcar (lambda (a b) (+ a (* (/ done length) (- b a))))
                                                   p q)))
                                (when on (push point piece))
                                (when (<= remaining 1d-9)
                                  (when on (push (reverse piece) pieces))
                                  (next)
                                  (setf piece (and on (list point)))))))))
        (when (and on (cdr piece)) (push (reverse piece) pieces))))
    (nreverse pieces)))

(defun %polyline-covers-p (x y points closed half cap join limit)
  (let* ((points (if closed (append points (list (first points))) points))
         (segments (loop for (p q) on points
                         while q
                         unless (< (%distance p q) 1d-9) collect (list p q)))
         (cap (if (%bug-p :butt-caps-only) :butt cap)))
    (and segments
         (or (loop for (p q) in segments thereis (%on-segment-p x y p q half 0 0))
             (and (not closed)
                  (let ((first (first segments)) (last (car (last segments))))
                    (case cap
                      (:square (or (%on-segment-p x y (first first) (second first) half half 0)
                                   (%on-segment-p x y (first last) (second last) half 0 half)))
                      (:round (or (<= (%distance (list x y) (first first)) half)
                                  (<= (%distance (list x y) (second last)) half))))))
             (loop for (s1 s2) on (if closed (append segments (list (first segments))) segments)
                   while s2
                   thereis (%join-covers-p x y (first s1) (second s1) (second s2) half join limit))))))

(defun %stroke-covers-p (outlines paint x y)
  (destructuring-bind (&key width cap join miter-limit dashes dash-offset &allow-other-keys)
      (cddr paint)
    (let ((dashes (and (not (%bug-p :no-dashes)) dashes)))
      (loop for (points . closed) in outlines
            thereis (if dashes
                        (loop for piece in (%dash-pieces
                                            (if closed (append points (list (first points))) points)
                                            dashes dash-offset)
                              thereis (%polyline-covers-p x y piece nil (/ width 2) cap join
                                                          miter-limit))
                        (%polyline-covers-p x y points closed (/ width 2) cap join miter-limit))))))

;;; Paint

(defun %stop-color (stops u)
  "(r g b a) of the gradient at U, clamped to the first and last stop."
  (when (%bug-p :two-stop-gradients) (setf stops (list (first stops) (car (last stops)))))
  (cond ((<= u (first (first stops))) (rest (second (first stops))))
        ((>= u (first (car (last stops)))) (rest (second (car (last stops)))))
        (t (loop for (s next) on stops
                 when (<= (first s) u (first next))
                   do (return (let ((span (- (first next) (first s))))
                                (if (zerop span)
                                    (rest (second next))
                                    (mapcar (lambda (a b) (+ a (* (/ (- u (first s)) span) (- b a))))
                                            (rest (second s)) (rest (second next))))))))))

(defun %source-color (source x y)
  "(r g b a) of a paint's source at the user point, or NIL where it paints nothing."
  (ecase (first source)
    (:rgba (rest source))
    (:linear-gradient
     (destructuring-bind (x0 y0 x1 y1 stops) (rest source)
       (let* ((dx (- x1 x0)) (dy (- y1 y0))
              (u (/ (+ (* (- x x0) dx) (* (- y y0) dy)) (+ (* dx dx) (* dy dy)))))
         (unless (and (%bug-p :no-gradient-ends) (not (<= 0 u 1)))
           (%stop-color stops u)))))
    (:radial-gradient
     (destructuring-bind (cx cy radius stops) (rest source)
       (let ((u (/ (%distance (list x y) (list cx cy)) radius)))
         (unless (and (%bug-p :no-gradient-ends) (> u 1))
           (%stop-color stops u)))))))

(defun %erf (x)
  ;; Abramowitz and Stegun 7.1.26, error below 1.5e-7
  (let* ((sign (if (minusp x) -1 1)) (x (abs x)) (u (/ 1 (+ 1 (* 0.3275911d0 x)))))
    (* sign (- 1 (* (+ (* (+ (* (+ (* (- (* 1.061405429d0 u) 1.453152027d0) u) 1.421413741d0) u)
                             -0.284496736d0)
                          u)
                       0.254829592d0)
                    u (exp (- (* x x))))))))

(defun %blurred-rect (x y rect sigma)
  "Coverage at the point of a rectangle blurred by a Gaussian of standard deviation SIGMA."
  (destructuring-bind (rx ry rw rh) rect
    (flet ((phi (z) (/ (+ 1 (%erf (/ z (sqrt 2d0)))) 2)))
      (* (- (phi (/ (- x rx) sigma)) (phi (/ (- x rx rw) sigma)))
         (- (phi (/ (- y ry) sigma)) (phi (/ (- y ry rh) sigma)))))))

(defun %shape-coverage (shape rule blur x y)
  (cond ((and (plusp blur) (not (%bug-p :no-blur)))
         (assert (eq (first shape) :rect) () "the oracle blurs rectangles only")
         (%blurred-rect x y (rest shape) blur))
        ((%inside-p (%shape-outlines shape) rule x y) 1)
        (t 0)))

;;; Compositing. A pixel is premultiplied (r g b a), colours 0-255, alpha 0-1.

(defun %over (below rgb alpha)
  "The straight colour RGB at ALPHA over BELOW."
  (append (mapcar (lambda (c d) (+ (* c alpha) (* d (- 1 alpha)))) rgb (subseq below 0 3))
          (list (+ alpha (* (fourth below) (- 1 alpha))))))

(defun %oracle-eval (operations x y matrix clips texts fade)
  "The pixel that OPERATIONS give at the device point, from transparent."
  (let ((pixel (list 0 0 0 0)) (stack '()) (i 0)
        (operations (coerce operations 'vector)))
    (loop while (< i (length operations))
          do (let* ((op (aref operations i))
                    (kind (first op)))
               (flet ((user () (%m-inverse-point matrix x y))
                      (visible () (every (lambda (clip) (funcall clip x y)) clips))
                      (paint (rgb alpha)
                        (when (plusp alpha) (setf pixel (%over pixel rgb (* alpha fade)))))
                      (transform (m)
                        (unless (%bug-p :ignore-transform) (setf matrix (%m* matrix m))))
                      (clip (shape rule)
                        (unless (%bug-p :ignore-clip)
                          (let ((m matrix) (outlines (%shape-outlines shape)))
                            (push (lambda (px py)
                                    (destructuring-bind (ux uy) (%m-inverse-point m px py)
                                      (%inside-p outlines rule ux uy)))
                                  clips)))))
                 (ecase kind
                   (:save (push (list matrix clips) stack))
                   (:restore (destructuring-bind (m c) (pop stack)
                               (unless (%bug-p :restore-ignored) (setf matrix m clips c))))
                   (:layer
                    (let* ((end (loop with depth = 0
                                      for j from (1+ i)
                                      do (case (first (aref operations j))
                                           ((:save :layer) (incf depth))
                                           (:restore (if (zerop depth) (return j) (decf depth))))))
                           (opacity (second op))
                           (per-operation (%bug-p :layer-per-operation))
                           (inner (%oracle-eval (subseq operations (1+ i) end) x y matrix clips texts
                                                (if per-operation (* fade opacity) fade)))
                           (opacity (if per-operation 1 (* opacity fade))))
                      (setf pixel (append (mapcar (lambda (c d)
                                                    (+ (* c opacity)
                                                       (* d (- 1 (* (fourth inner) opacity)))))
                                                  (subseq inner 0 3) (subseq pixel 0 3))
                                          (list (+ (* (fourth inner) opacity)
                                                   (* (fourth pixel)
                                                      (- 1 (* (fourth inner) opacity))))))
                            i end)))
                   (:translate (transform (list 1 0 0 1 (second op) (third op))))
                   (:scale (transform (list (second op) 0 0 (third op) 0 0)))
                   (:rotate (transform (%rotation (second op))))
                   (:transform (transform (if (%bug-p :row-major-transform)
                                              (destructuring-bind (a b c d e f) (rest op)
                                                (list a d b e c f))
                                              (rest op))))
                   (:clip-rect (clip (cons :rect (rest op)) :nonzero))
                   (:clip-rounded-rect (clip (cons :rounded-rect (rest op)) :nonzero))
                   (:clip-path (clip (list :path (second op)) (third op)))
                   ((:rect :rounded-rect :oval :line :path)
                    (when (visible)
                      (destructuring-bind (ux uy) (user)
                        (let* ((paint (car (last op)))
                               (shape (if (eq kind :path)
                                          (list :path (second op))
                                          (cons kind (butlast (rest op)))))
                               (rule (if (eq kind :path) (third op) :nonzero))
                               (blur (getf (cddr paint) :blur))
                               (fill (or (eq (first paint) :fill) (%bug-p :stroke-as-fill)))
                               (coverage (cond (fill (%shape-coverage shape rule blur ux uy))
                                               ((%stroke-covers-p (%shape-outlines shape) paint
                                                                  ux uy)
                                                1)
                                               (t 0)))
                               (color (and (plusp coverage) (%source-color (second paint) ux uy))))
                          (when color (paint (subseq color 0 3) (* (fourth color) coverage)))))))
                   (:shadow
                    (when (visible)
                      (destructuring-bind (shape color blur dx dy) (rest op)
                        (destructuring-bind (ux uy) (user)
                          (let ((dx (if (%bug-p :shadow-not-offset) 0 dx))
                                (dy (if (%bug-p :shadow-not-offset) 0 dy)))
                            (paint (subseq (rest color) 0 3)
                                   (* (fifth color)
                                      (%shape-coverage shape (if (eq (first shape) :path)
                                                                 (third shape)
                                                                 :nonzero)
                                                       blur (- ux dx) (- uy dy)))))))))
                   (:text
                    (when (visible)
                      (destructuring-bind (ux uy) (user)
                        (when (loop for (bx by bw bh) in (gethash op texts)
                                    thereis (and (<= bx ux) (< ux (+ bx bw))
                                                 (<= by uy) (< uy (+ by bh))))
                          (let ((color (getf (fifth op) :color)))
                            (paint (subseq (rest color) 0 3) (fifth color)))))))
                   (:image
                    (when (visible)
                      (destructuring-bind (source ix iy iw ih rect) (rest op)
                        (destructuring-bind (ux uy) (user)
                          (when (and (<= ix ux) (< ux (+ ix iw)) (<= iy uy) (< uy (+ iy ih)))
                            (destructuring-bind (sx sy sw sh)
                                (or (and (not (%bug-p :image-ignores-source-rect)) rect)
                                    (list 0 0 (getf source :width) (getf source :height)))
                              (let* ((tx (floor (+ sx (* sw (/ (- ux ix) iw)))))
                                     (ty (floor (+ sy (* sh (/ (- uy iy) ih)))))
                                     (texel (nth (+ tx (* ty (getf source :width)))
                                                 (getf source :pixels))))
                                (paint (subseq texel 0 3) (/ (fourth texel) 255)))))))))))
               (incf i)))
    pixel))

(defun %text-ink-boxes (op measurer)
  "Where the oracle puts ink for a text operation: the box of every cluster that is not
white space, in the operation's coordinates."
  (destructuring-bind (string x y style width) (rest op)
    (let ((layout (layout-text measurer string style width))
          (boxes '()))
      (dotimes (i (length string))
        (unless (member (char string i) '(#\Space #\Newline #\Return #\Tab))
          (destructuring-bind (bx by bw bh) (text-index-box layout i)
            (when (plusp bw)
              (pushnew (list (+ x bx) (+ y by) bw bh) boxes :test #'equal)))))
      (release-text-layout layout)
      (cond ((%bug-p :no-text) '())
            ((%bug-p :text-overflows)
             (let ((size (getf style :size)))
               (mapcar (lambda (b) (list (- (first b) (* 2 size)) (second b)
                                         (+ (third b) (* 4 size)) (fourth b)))
                       boxes)))
            (t boxes)))))

(defun oracle-render (draw-list width height &key (measurer (make-fixed-measurer)))
  "-> a function of a pixel's x and y that answers its red, green, blue and alpha, 0-255,
row 0 the top. The oracle's defect, if any, is the one bound when this is called."
  (declare (ignorable width))
  (validate-draw-list draw-list)
  (let ((bug *oracle-bug*)
        (texts (make-hash-table :test 'eq))
        (cache (make-hash-table :test 'equal)))
    (let ((*oracle-bug* bug))
      (dolist (op draw-list)
        (when (eq (first op) :text) (setf (gethash op texts) (%text-ink-boxes op measurer)))))
    (lambda (x y)
      (values-list
       (or (gethash (cons x y) cache)
           (setf (gethash (cons x y) cache)
                 (let* ((*oracle-bug* bug)
                        (row (if (%bug-p :flip-rows) (- height 1 y) y))
                        (pixel (%oracle-eval draw-list (+ x 1/2) (+ row 1/2) '(1 0 0 1 0 0) '()
                                             texts 1))
                        (shift (case bug (:plus-one 1) (:plus-two 2) (t 0)))
                        (rgb (mapcar (lambda (c) (max 0 (min 255 (+ shift (round c)))))
                                     (subseq pixel 0 3))))
                   (when (%bug-p :swap-red-blue) (setf rgb (reverse rgb)))
                   (append rgb (list (if (%bug-p :transparent)
                                         0
                                         (round (* 255 (fourth pixel)))))))))))))
