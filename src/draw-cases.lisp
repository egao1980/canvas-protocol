(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 5 of 8: the conformance cases.
;;;
;;; Each case is one small picture and the probes that a right renderer passes.
;;; How they are written:
;;;   - The first operation fills the picture with opaque white.
;;;   - A pixel (x, y) is sampled at (x + 1/2, y + 1/2). A solid or mixed probe
;;;     has 2 pixels of its colour around it, so antialiasing never decides.
;;;   - The case that tests a feature has a probe where only the right reading
;;;     paints, and one where only the wrong reading does.
;;;   - The colours have red and blue far apart, and a case about position is not
;;;     symmetric, so exchanged channels and flipped rows are seen.

(defun %white () (make-draw-color 255 255 255))
(defun %black () (make-draw-color 0 0 0))
(defun %rust () (make-draw-color 200 40 20))
(defun %azure () (make-draw-color 20 120 200))

(defun %draw-case (name width height operations &rest probes)
  (list :name name :width width :height height
        :draw-list (make-draw-list (draw-rect 0 0 width height (%white)) operations)
        :probes probes))

;;; Probes. A colour is given as a draw colour and stored as (r g b).

(defun %rgb-of (color) (subseq color 1 4))

(defun %solid (x y color)
  (list :rule :solid :at (list x y) :color (%rgb-of color)))

(defun %mix (x y from to amount)
  (list :rule :mix :at (list x y) :from (%rgb-of from) :to (%rgb-of to) :amount amount))

(defun %between (x y from to)
  (list :rule :between :at (list x y) :from (%rgb-of from) :to (%rgb-of to)))

(defun %ordered (channel direction &rest points)
  ;; POINTS are literals: a case is fresh, so its reader may change it
  (list :rule :ordered :points (mapcar #'copy-list points) :channel channel :direction direction))

(defun %ink (expect x y width height)
  (list :rule :ink :rect (list x y width height) :background (%rgb-of (%white)) :expect expect))

;;; Shapes

(defun %shape-cases ()
  (list
   (%draw-case :rect-fill 64 64 (draw-rect 12 12 40 32 (%rust))
               (%solid 32 28 (%rust)) (%solid 6 6 (%white)) (%solid 32 54 (%white)))
   ;; the outline covers 4 on each side of the edge, the inside stays empty
   (%draw-case :rect-stroke 64 64
               (draw-rect 16 16 32 32 (make-stroke-paint (%rust) :width 8))
               (%solid 16 32 (%rust)) (%solid 32 47 (%rust)) (%solid 32 32 (%white))
               (%solid 5 5 (%white)))
   ;; the radii run clockwise from the top left: only that corner is round
   (%draw-case :rounded-rect 64 64 (draw-rounded-rect 8 8 48 48 '(20 0 0 0) (%rust))
               (%solid 32 32 (%rust)) (%solid 11 11 (%white)) (%solid 11 52 (%rust))
               (%solid 52 11 (%rust)))
   (%draw-case :oval 64 64 (draw-oval 8 16 48 32 (%rust))
               (%solid 32 32 (%rust)) (%solid 12 32 (%rust)) (%solid 11 19 (%white))
               (%solid 32 8 (%white)))
   (%draw-case :painter-order 64 64
               (list (draw-rect 8 8 32 32 (%rust)) (draw-rect 24 24 32 32 (%azure)))
               (%solid 14 14 (%rust)) (%solid 32 32 (%azure)) (%solid 50 50 (%azure)))))

;;; Strokes

(defun %cap-operation (cap)
  (draw-line 16 32 48 32 (make-stroke-paint (%rust) :width 24 :cap cap)))

(defun %join-operation (join)
  ;; a right angle at (16, 16), its outer corner at (6, 6)
  (draw-path (list (path-move 16 56) (path-line 16 16) (path-line 56 16))
             (make-stroke-paint (%rust) :width 20 :join join)))

(defun %stroke-cases ()
  (list
   (%draw-case :line-butt 64 64 (%cap-operation :butt)
               (%solid 32 32 (%rust)) (%solid 9 32 (%white)) (%solid 54 32 (%white))
               (%solid 32 12 (%white)))
   ;; the corner of a square cap is outside a round one
   (%draw-case :line-square 64 64 (%cap-operation :square)
               (%solid 32 32 (%rust)) (%solid 6 22 (%rust)) (%solid 57 41 (%rust)))
   (%draw-case :line-round 64 64 (%cap-operation :round)
               (%solid 32 32 (%rust)) (%solid 8 32 (%rust)) (%solid 5 21 (%white)))
   ;; 16 on, 16 off; the upper line starts one dash later
   (%draw-case :stroke-dashes 64 64
               (list (draw-line 8 40 56 40 (make-stroke-paint (%rust) :width 16 :dashes '(16 16)))
                     (draw-line 8 12 56 12 (make-stroke-paint (%azure) :width 12 :dashes '(16 16)
                                                                       :dash-offset 16)))
               (%solid 16 40 (%rust)) (%solid 32 40 (%white)) (%solid 48 40 (%rust))
               (%solid 16 12 (%white)) (%solid 32 12 (%azure)))
   (%draw-case :join-miter 64 64 (%join-operation :miter)
               (%solid 8 8 (%rust)) (%solid 16 40 (%rust)) (%solid 40 16 (%rust))
               (%solid 44 44 (%white)))
   (%draw-case :join-bevel 64 64 (%join-operation :bevel)
               (%solid 8 8 (%white)) (%solid 16 40 (%rust)) (%solid 40 16 (%rust))
               (%solid 44 44 (%white)))))

;;; Paths

(defun %box-segments (left top right bottom)
  (list (path-move left top) (path-line right top) (path-line right bottom)
        (path-line left bottom) (path-close)))

(defun %triangle-segments ()
  (list (path-move 32 8) (path-line 56 56) (path-line 8 56) (path-close)))

(defun %path-cases ()
  (let ((nested (append (%box-segments 8 8 56 56) (%box-segments 22 22 42 42))))
    (list
     (%draw-case :path-triangle 64 64 (draw-path (%triangle-segments) (%rust))
                 (%solid 32 48 (%rust)) (%solid 14 16 (%white)) (%solid 50 16 (%white)))
     ;; two boxes that turn the same way
     (%draw-case :path-nonzero 64 64 (draw-path nested (%rust))
                 (%solid 32 32 (%rust)) (%solid 14 32 (%rust)))
     (%draw-case :path-evenodd 64 64 (draw-path nested (%rust) :fill-rule :evenodd)
                 (%solid 32 32 (%white)) (%solid 14 32 (%rust)))
     ;; the probe above the curve is inside its control polygon; the curve's top is y 16
     (%draw-case :path-quad 64 64
                 (draw-path (list (path-move 8 48) (path-quad 32 -16 56 48) (path-close)) (%rust))
                 (%solid 32 36 (%rust)) (%solid 32 8 (%white)))
     (%draw-case :path-cubic 64 64
                 (draw-path (list (path-move 8 48) (path-cubic 8 -8 56 -8 56 48) (path-close))
                            (%rust))
                 (%solid 32 30 (%rust)) (%solid 13 10 (%white)) (%solid 50 10 (%white)))
     ;; a quarter: from 0 degrees, along +x, clockwise to +y
     (%draw-case :path-arc 64 64
                 (draw-path (list (path-move 32 32) (path-arc 8 8 48 48 0 90) (path-close)) (%rust))
                 (%solid 40 40 (%rust)) (%solid 40 24 (%white)) (%solid 24 24 (%white))
                 (%solid 24 40 (%white))))))

;;; Transforms and saves

(defun %transform-cases ()
  (list
   (%draw-case :translate 64 64 (list (draw-translate 24 8) (draw-rect 0 0 24 24 (%rust)))
               (%solid 36 20 (%rust)) (%solid 10 10 (%white)) (%solid 36 46 (%white)))
   (%draw-case :scale 64 64 (list (draw-scale 2 3) (draw-rect 4 2 20 8 (%rust)))
               (%solid 28 18 (%rust)) (%solid 40 26 (%rust)) (%solid 28 44 (%white)))
   ;; a bar along +x turns to +y
   (%draw-case :rotate 64 64
               (list (draw-translate 32 32) (draw-rotate 90) (draw-rect 4 -8 20 16 (%rust)))
               (%solid 32 46 (%rust)) (%solid 32 18 (%white)) (%solid 46 32 (%white))
               (%solid 18 32 (%white)))
   ;; x' = x + 8, y' = x/2 + y + 8: a box leans down to the right
   (%draw-case :transform 64 64
               (list (draw-transform 1 1/2 0 1 8 8) (draw-rect 0 0 40 16 (%rust)))
               (%solid 40 32 (%rust)) (%solid 40 14 (%white)) (%solid 14 34 (%white)))
   ;; the scale is applied to a point first, then the translation
   (%draw-case :transform-order 64 64
               (list (draw-translate 16 16) (draw-scale 2) (draw-rect 4 4 16 16 (%rust)))
               (%solid 30 30 (%rust)) (%solid 18 18 (%white)) (%solid 60 60 (%white)))
   (%draw-case :save-restore 64 64
               (list (draw-save) (draw-translate 28 28) (draw-rect 4 4 16 16 (%rust))
                     (draw-restore) (draw-rect 4 4 16 16 (%azure)))
               (%solid 40 40 (%rust)) (%solid 12 12 (%azure)))))

;;; Clips

(defun %clipped (&rest operations)
  "OPERATIONS, then the whole picture painted, inside a save."
  (list (draw-save) operations (draw-rect 0 0 64 64 (%rust)) (draw-restore)))

(defun %clip-cases ()
  (list
   (%draw-case :clip-rect 64 64
               (list (%clipped (draw-clip-rect 16 16 32 24)) (draw-rect 4 48 12 12 (%azure)))
               (%solid 32 28 (%rust)) (%solid 6 6 (%white)) (%solid 40 52 (%white))
               (%solid 10 54 (%azure)))
   (%draw-case :clip-rounded-rect 64 64 (%clipped (draw-clip-rounded-rect 8 8 48 48 20))
               (%solid 32 32 (%rust)) (%solid 32 12 (%rust)) (%solid 11 11 (%white))
               (%solid 52 52 (%white)))
   (%draw-case :clip-path 64 64 (%clipped (draw-clip-path (%triangle-segments)))
               (%solid 32 48 (%rust)) (%solid 14 16 (%white)) (%solid 50 16 (%white)))
   (%draw-case :clip-intersect 64 64
               (%clipped (draw-clip-rect 8 8 32 48) (draw-clip-rect 24 16 32 32))
               (%solid 32 32 (%rust)) (%solid 16 32 (%white)) (%solid 48 32 (%white)))
   ;; the clip stays where it was set when the transform changes after it
   (%draw-case :clip-transformed 64 64
               (%clipped (draw-translate 16 16) (draw-clip-rect 0 0 24 24) (draw-translate -16 -16))
               (%solid 28 28 (%rust)) (%solid 8 8 (%white)) (%solid 50 50 (%white)))))

;;; Opacity

(defun %opacity-cases ()
  (list
   ;; where two shapes of a layer overlap, the upper one alone is mixed with what is below
   (%draw-case :layer 64 64
               (list (draw-layer 1/2) (draw-rect 8 8 32 32 (%rust)) (draw-rect 24 24 32 32 (%azure))
                     (draw-restore))
               (%mix 14 14 (%white) (%rust) 1/2) (%mix 32 32 (%white) (%azure) 1/2)
               (%mix 50 50 (%white) (%azure) 1/2))
   ;; the first mix is a whole number, 204
   (%draw-case :alpha 64 64
               (list (draw-rect 8 8 48 20 (make-draw-color 0 0 0 1/5))
                     (draw-rect 8 36 48 20 (make-draw-color 200 40 20 1/2)))
               (%mix 32 18 (%white) (%black) 1/5) (%mix 32 46 (%white) (%rust) 1/2)
               (%solid 32 32 (%white)))))

;;; Gradients

(defun %gradient-cases ()
  (let* ((from (%rust)) (to (make-draw-color 20 40 200)) (middle (make-draw-color 40 200 40))
         (two (list (list 0 from) (list 1 to))))
    (list
     (%draw-case :linear-gradient 64 64
                 (draw-rect 8 8 48 48 (make-linear-gradient 8 0 56 0 two))
                 (%between 32 32 from to)
                 (%ordered :red :decreasing '(12 32) '(24 32) '(40 32) '(52 32))
                 (%ordered :blue :increasing '(12 32) '(24 32) '(40 32) '(52 32))
                 (%solid 3 3 (%white)))
     (%draw-case :linear-gradient-ends 64 64
                 (draw-rect 4 4 56 56 (make-linear-gradient 24 0 40 0 two))
                 (%solid 12 32 from) (%solid 52 32 to))
     ;; only the middle stop has much green
     (%draw-case :gradient-stops 64 64
                 (draw-rect 8 8 48 48
                            (make-linear-gradient 8 0 56 0 (list (list 0 from) (list 1/2 middle)
                                                                 (list 1 to))))
                 (%between 20 32 from middle) (%between 44 32 middle to)
                 (%ordered :green :increasing '(10 32) '(20 32) '(30 32))
                 (%ordered :green :decreasing '(34 32) '(44 32) '(53 32)))
     (%draw-case :radial-gradient 64 64
                 (draw-rect 4 4 56 56 (make-radial-gradient 32 32 20 two))
                 (%between 38 32 from to)
                 (%ordered :red :decreasing '(32 32) '(38 32) '(44 32) '(50 32))
                 (%ordered :blue :increasing '(32 32) '(32 26) '(32 20) '(32 14))
                 (%solid 8 8 to)))))

;;; Shadows and blur. The halo is probed outside the sharp shape: only a blur paints there.

(defun %blur-cases ()
  (list
   (%draw-case :shadow 64 64 (draw-shadow '(:rect 20 20 24 24) (%black) :blur 6)
               (%ordered :red :increasing '(32 46) '(32 50) '(32 54))
               (%ordered :green :decreasing '(8 32) '(12 32) '(17 32))
               (%between 32 32 (%black) (%white)) (%solid 3 3 (%white)))
   (%draw-case :shadow-offset 64 64 (draw-shadow '(:rect 8 8 24 24) (%rust) :dx 24 :dy 20)
               (%solid 44 40 (%rust)) (%solid 16 16 (%white)))
   (%draw-case :blur 64 64 (draw-rect 20 20 24 24 (make-fill-paint (%rust) :blur 4))
               (%between 32 32 (%rust) (%white))
               (%ordered :green :increasing '(32 46) '(32 49) '(32 53))
               (%solid 3 3 (%white)))))

;;; Text: the probes are where the renderer's own measurer says the text is.
;;;
;;; Ink somewhere in a measured box is not yet text: a box, a frame or a bar has it too
;;; (canvas-protocol#55). What tells glyphs from any fixed pattern without naming a font is
;;; where well-known letters have ink and where they have none. The letters are chosen so that
;;; every ordinary upright font agrees, and each zone keeps clear of where fonts differ:
;;;
;;;   .  and  '   a full stop has all its ink below 3/10 of the font size and some below 2/10,
;;;               an apostrophe all above 3/10 and some above 4/10, so no picture that is the
;;;               same for both passes, and none that fills or frames its box
;;;   L           is empty at the top right: not the box around the glyph's ink, not mirrored
;;;   O           has ink where L must be empty, so no one shape stands for all letters, and a
;;;               hole: counters are not filled
;;;   O O         has a gap where the space is, and the second O where it was measured
;;;   hello       ends in a letter lower than the ones before it, on each wrapped line
;;;
;;; A zone that must be empty is cut to the whole pixels inside it, one that must have ink
;;; is grown to those that touch it, so antialiasing and hinting never decide. Two such zones
;;; never share an edge: ink in the one row of pixels on it would be in the first and not in
;;; the second. The zone above the o starts right of its edge, where a filter for subpixels
;;; may leave a trace of the l.

(defun %pixel-rect (x y width height picture-width picture-height)
  "The whole pixels that cover the box, cut to the picture, or NIL when none are left."
  (let* ((left (max 0 (floor x))) (top (max 0 (floor y)))
         (right (min picture-width (ceiling (+ x width))))
         (bottom (min picture-height (ceiling (+ y height)))))
    (when (and (< left right) (< top bottom))
      (list left top (- right left) (- bottom top)))))

(defparameter *glyph-zones*
  '(("." (0 1) (3/10 :top) :none "nothing above the dot")
    ("." (0 1) (:bottom 1/5) :some "the dot")
    ("'" (0 1) (2/5 :top) :some "the mark")
    ("'" (0 1) (:bottom 3/10) :none "nothing below the mark")
    ("L" (0 1/2) (2/5 :top) :some "the stem")
    ("L" (7/10 1) (3/10 :top) :none "nothing right of the stem")
    ("L" (1/2 1) (:bottom 1/5) :some "the foot")
    ("O" (0 2/5) (1/4 9/20) :some "the left side")
    ("O" (2/5 3/5) (3/10 2/5) :none "the hole")
    ("O" (4/5 1) (2/5 3/5) :some "the right side")
    ("hell" (0 1) (3/5 :top) :some "the tall letters")
    ("o" (1/10 1) (13/20 :top) :none "nothing above the o")
    ("o" (0 1) (:bottom 1/2) :some "the o"))
  "(text (from to) (low high) expect what): whether TEXT has ink in the zone from FROM to TO of
its measured width, LOW to HIGH font sizes above the baseline, :BOTTOM and :TOP being the edges
of its line.")

(defun %zone-probe (expect left top right bottom about)
  "A list of the ink probe of the zone, or NIL when no whole pixel lies in an empty one."
  (multiple-value-bind (left top right bottom)
      (if (eq expect :none)
          (values (ceiling left) (ceiling top) (floor right) (floor bottom))
          (values (floor left) (floor top) (ceiling right) (ceiling bottom)))
    (when (and (< left right) (< top bottom))
      (list (append (%ink expect left top (- right left) (- bottom top)) (list :about about))))))

(defun %zone-probes (text x width line size)
  "The probes of the *GLYPH-ZONES* of TEXT, drawn at SIZE from X, WIDTH wide, on LINE, a line's
property list in the picture's coordinates."
  (destructuring-bind (&key y height baseline &allow-other-keys) line
    (flet ((down (level)
             (case level
               (:top y)
               (:bottom (+ y height))
               (t (- baseline (* level size))))))
      (loop for (name (from to) (low high) expect what) in *glyph-zones*
            when (string= name text)
              append (%zone-probe expect (+ x (* from width)) (down high) (+ x (* to width))
                                  (down low) (format nil "~A: ~A" text what))))))

(defun %text-lines (operation measurer)
  "The lines of the text OPERATION that are not blank, in the picture's coordinates."
  (destructuring-bind (string x y style wrap-width) (rest operation)
    (with-text-layout (layout measurer string style wrap-width)
      (loop for line in (text-layout-lines layout)
            when (find #\Space string :start (getf line :start) :end (getf line :end)
                                      :test-not #'eql)
              collect (list :x (+ x (getf line :x)) :y (+ y (getf line :y))
                            :width (getf line :width) :height (getf line :height)
                            :baseline (+ y (getf line :baseline)))))))

(defun %line-probes (operation measurer)
  "Ink on every line of the text OPERATION."
  (loop for line in (%text-lines operation measurer)
        for left = (floor (getf line :x))
        for top = (floor (getf line :y))
        collect (%ink :some left top
                      (- (ceiling (+ (getf line :x) (getf line :width))) left)
                      (- (ceiling (+ (getf line :y) (getf line :height))) top))))

(defun %text-extent (operations measurer)
  "-> (values left top right bottom), whole pixels: the bounds of the text OPERATIONS, each with
half its font size around it."
  (loop for operation in operations
        for margin = (/ (getf (fifth operation) :size) 2)
        for (x y width height) = (draw-operation-bounds operation :measurer measurer)
        minimize (floor (- x margin)) into left
        minimize (floor (- y margin)) into top
        maximize (ceiling (+ x width margin)) into right
        maximize (ceiling (+ y height margin)) into bottom
        finally (return (values left top right bottom))))

(defun %text-case (name operations probes measurer width height)
  "The case of the text OPERATIONS: the ink PROBES, cut to the picture, and no ink outside the
extent of the text. The picture is WIDTH by HEIGHT, or larger when MEASURER's text needs it."
  (multiple-value-bind (left top right bottom) (%text-extent operations measurer)
    (let ((width (max width right)) (height (max height bottom)))
      (apply #'%draw-case name width height operations
             (loop for probe in (append probes
                                        (list (%ink :none 0 0 left height)
                                              (%ink :none right 0 (- width right) height)
                                              (%ink :none 0 0 width top)
                                              (%ink :none 0 bottom width (- height bottom))))
                   for (x y w h) = (getf probe :rect)
                   for rect = (%pixel-rect x y w h width height)
                   when rect
                     collect (loop for (key value) on probe by #'cddr
                                   collect key
                                   collect (if (eq key :rect) rect value)))))))

(defun %glyphs-case (measurer)
  "One word, then the letters of *GLYPH-ZONES* side by side, larger, so that their parts are
several pixels wide, and apart by half their size."
  (let* ((size 32)
         (style (make-text-style :size size))
         (word (draw-text "Hg" 16 12 (make-text-style :size 16)))
         (letters (flet ((after (operation)
                           (nth-value 2 (%text-extent (list operation) measurer))))
                    (loop with x = (max 48 (after word))
                          for string in '("." "'" "L" "O O")
                          for operation = (draw-text string x 20 style)
                          collect operation
                          do (setf x (after operation)))))
         (o (with-text-layout (layout measurer "O" style) (text-layout-width layout)))
         ;; clear of the sides of an O that reaches out of its box a little
         (clear (/ size 20)))
    (%text-case
     :text (cons word letters)
     (append
      (%line-probes word measurer)
      (loop for letter in letters
            for string = (second letter)
            for line = (first (%text-lines letter measurer))
            for left = (getf line :x)
            for right = (+ left (getf line :width))
            append (if (string= string "O O")
                       (append (%zone-probes "O" left o line size)
                               (%zone-probes "O" (- right o) o line size)
                               (%zone-probe :none (+ left o clear) (getf line :y)
                                            (- right o clear)
                                            (+ (getf line :y) (getf line :height))
                                            "O O: a gap where the space is"))
                       (%zone-probes string left (- right left) line size))))
     measurer 256 96)))

(defun %wrap-case (measurer)
  "One word twice: half the width always holds the word."
  (let* ((size 16)
         (style (make-text-style :size size)))
    (flet ((width-of (string)
             (with-text-layout (layout measurer string style) (text-layout-width layout))))
      (let* ((words "hello hello")
             (operation (draw-text words 8 4 style :width (/ (width-of words) 2)))
             (hell (width-of "hell"))
             (hello (width-of "hello")))
        (%text-case
         :text-wrap (list operation)
         (append (%line-probes operation measurer)
                 (loop for line in (%text-lines operation measurer)
                       for x = (getf line :x)
                       append (%zone-probes "hell" x hell line size)
                       append (%zone-probes "o" (+ x hell) (- hello hell) line size)))
         measurer 128 96)))))

(defun %text-cases (measurer)
  (list (%glyphs-case measurer) (%wrap-case measurer)))

;;; Images: 4 by 4 pixels in four quadrants, red and green over blue and yellow

(defun %image-description ()
  (let* ((red '(255 0 0 255)) (green '(0 255 0 255)) (blue '(0 0 255 255)) (yellow '(255 255 0 255))
         (upper (list red red green green)) (lower (list blue blue yellow yellow)))
    (list :width 4 :height 4 :pixels (copy-tree (append upper upper lower lower)))))

(defun %image-cases (image)
  (let ((red (make-draw-color 255 0 0)) (green (make-draw-color 0 255 0))
        (blue (make-draw-color 0 0 255)) (yellow (make-draw-color 255 255 0)))
    (list
     (%draw-case :image 64 64 (draw-image (funcall image (%image-description)) 8 8 48 48)
                 (%solid 20 20 red) (%solid 44 20 green) (%solid 20 44 blue) (%solid 44 44 yellow)
                 (%solid 3 3 (%white)))
     ;; the green quadrant alone; the probes are at its pixels' centres, where a filter
     ;; takes nothing from the pixels beside it
     (%draw-case :image-source-rect 64 64
                 (draw-image (funcall image (%image-description)) 8 8 48 48 :source-rect '(2 0 2 2))
                 (%solid 20 20 green) (%solid 44 20 green) (%solid 20 44 green)
                 (%solid 44 44 green)))))

(defun draw-conformance-cases (&key (measurer (make-fixed-measurer)) (image #'identity))
  "The 41 conformance cases of a renderer, each a property list (:name keyword :width w
:height h :draw-list operations :probes probes), fresh on every call. MEASURER is the
renderer's own: the text cases put their probes where it says the text is, and a probe of a
part of a glyph says which in :ABOUT, a string. IMAGE turns the description of a source image,
(:width 4 :height 4 :pixels ((r g b a) ...)) with rows from the top, into the renderer's own
source."
  (append (%shape-cases) (%stroke-cases) (%path-cases) (%transform-cases) (%clip-cases)
          (%opacity-cases) (%gradient-cases) (%blur-cases) (%text-cases measurer)
          (%image-cases image)))
