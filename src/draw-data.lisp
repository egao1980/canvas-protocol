(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 1 of 8: a picture as plain data.
;;;
;;; Colours, paints, text styles, path segments and operations are lists that
;;; start with a keyword and are compared with EQUAL. Every rule about a valid
;;; value lives in its public constructor. A value from outside is valid when it
;;; is EQUAL to what the constructor builds from the same parts (%REBUILD), so
;;; the checks and the construction cannot drift apart.
;;;
;;; Units are logical pixels, x to the right and y down; angles are degrees,
;;; clockwise on screen. Numbers are kept as given: nothing is rounded.

(define-condition invalid-draw-list (canvas-error)
  ((index :initarg :index :initform nil :reader invalid-draw-list-index
          :documentation "The operation's position in the draw list. NIL from a constructor and
for something that is not a list.")
   (operation :initarg :operation :initform nil :reader invalid-draw-list-operation
              :documentation "The offending value; with an index, the whole operation.")
   (reason :initarg :reason :initform "" :reader invalid-draw-list-reason
           :documentation "What is wrong with it, a string."))
  (:documentation "A bad argument of a draw constructor, or a list that is no valid draw list.")
  (:report (lambda (c s)
             (format s "Invalid draw list~@[ at operation ~D~]: ~A"
                     (invalid-draw-list-index c) (invalid-draw-list-reason c)))))

(defun %refuse (value control &rest args)
  (error 'invalid-draw-list :operation value
                            :reason (let ((*print-circle* t)) ; VALUE may be circular
                                      (apply #'format nil control args))))

;;; Checks of one part. Each answers the part.

(defun %draw-real-p (object)
  "True for a real that a draw list can hold: finite, and not above 1e12 in magnitude."
  (and (realp object)
       (let ((magnitude (abs object))
             (limit (if (floatp object) (float 1000000000000 object) 1000000000000)))
         ;; A NaN is neither below the limit nor equal to it; comparing one may trap.
         ;; Not <=, which some compilers turn into (not (> ...)).
         (handler-case (or (< magnitude limit) (= magnitude limit))
           (arithmetic-error () nil)))))

(defun %check-real (value what)
  (unless (%draw-real-p value) (%refuse value "~A must be a finite real: ~S" what value))
  value)

(defun %check-size (value what)
  (unless (and (%draw-real-p value) (not (minusp value)))
    (%refuse value "~A must be a real not below 0: ~S" what value))
  value)

(defun %check-positive (value what)
  (unless (and (%draw-real-p value) (plusp value))
    (%refuse value "~A must be a positive real: ~S" what value))
  value)

(defun %check-fraction (value what)
  (unless (and (%draw-real-p value) (<= 0 value 1))
    (%refuse value "~A must be a real from 0 to 1: ~S" what value))
  value)

(defun %check-choice (value what choices)
  (unless (member value choices) (%refuse value "~A ~S is not one of ~S" what value choices))
  value)

(defun %check-reals (what &rest values)
  (dolist (value values) (%check-real value what)))

(defun %check-box (x y width height)
  (%check-reals "a coordinate" x y)
  (%check-size width "the width")
  (%check-size height "the height"))

(defun %check-draw-keys (plist allowed what)
  "PLIST when it is a property list with keys of ALLOWED only: safe to APPLY."
  (unless (and (%proper-list-p plist) (evenp (length plist))
               (loop for (key) on plist by #'cddr always (member key allowed)))
    (%refuse plist "~A takes the keys ~S: ~S" what allowed plist))
  plist)

(defmacro %define-keyed (name (&rest required) (&rest keys) what documentation &body body)
  "Define the constructor NAME of WHAT with the arguments REQUIRED and KEYS, each key or (key
default). It takes a &rest list and checks the keys itself: an unknown or an odd one is
INVALID-DRAW-LIST like every bad argument, where &key would signal a PROGRAM-ERROR."
  (flet ((keyword-of (key) (intern (string (if (consp key) (first key) key)) :keyword)))
    `(defun ,name (,@required &rest keys)
       ,documentation
       (%check-draw-keys keys ',(mapcar #'keyword-of keys) ,what)
       (destructuring-bind (&key ,@keys) keys ,@body))))

(defmacro %with-parts ((&rest names) (value parts) &body body)
  "Bind NAMES to the list PARTS of VALUE; another number of parts is refused."
  (let ((list (gensym "PARTS")))
    `(let ((,list ,parts))
       (unless (= (length ,list) ,(length names))
         (%refuse ,value "~S takes ~D part~:P, not ~D" ,value ,(length names) (length ,list)))
       (destructuring-bind ,names ,list ,@body))))

(defun %headed-p (value &rest heads)
  (and (consp value) (%proper-list-p value) (member (first value) heads) t))

;;; Colours and gradients

(defun make-draw-color (red green blue &optional (alpha 1))
  "The draw colour (:rgba RED GREEN BLUE ALPHA): sRGB channels, integers 0-255; ALPHA a
real 0-1, not premultiplied. INVALID-DRAW-LIST for anything else."
  (dolist (channel (list red green blue))
    (unless (typep channel '(integer 0 255))
      (%refuse channel "a colour channel must be an integer from 0 to 255: ~S" channel)))
  (list :rgba red green blue (%check-fraction alpha "alpha")))

(defun ensure-draw-color (designator)
  "The draw colour of DESIGNATOR: a draw colour, or a THEME-COLOR (a :COLOR token's value)."
  (cond ((typep designator 'theme-color)
         (make-draw-color (theme-color-red designator) (theme-color-green designator)
                          (theme-color-blue designator) (theme-color-alpha designator)))
        ((%headed-p designator :rgba)
         (%with-parts (red green blue alpha) (designator (rest designator))
           (make-draw-color red green blue alpha)))
        (t (%refuse designator "not a colour: ~S" designator))))

(defun %gradient-stops (stops)
  (unless (and (%proper-list-p stops) (<= 2 (length stops)))
    (%refuse stops "a gradient needs a list of at least two stops: ~S" stops))
  (loop with previous = 0
        for stop in stops
        collect (progn
                  (unless (and (%proper-list-p stop) (= 2 (length stop)))
                    (%refuse stop "a stop is (offset colour): ~S" stop))
                  (destructuring-bind (offset color) stop
                    (%check-fraction offset "a stop's offset")
                    (when (< offset previous)
                      (%refuse stops "the stops' offsets go back from ~S to ~S" previous offset))
                    (setf previous offset)
                    (list offset (ensure-draw-color color))))))

(defun make-linear-gradient (x0 y0 x1 y1 stops)
  "A gradient along the line from (X0, Y0) to (X1, Y1), in the coordinates of the operation
that uses it. STOPS: at least two (offset colour), offsets 0-1 that never decrease. Before
the first stop and after the last the gradient has that stop's colour."
  (%check-reals "a gradient's coordinate" x0 y0 x1 y1)
  (list :linear-gradient x0 y0 x1 y1 (%gradient-stops stops)))

(defun make-radial-gradient (cx cy radius stops)
  "A gradient from the centre (CX, CY) out to RADIUS, positive. STOPS as for
MAKE-LINEAR-GRADIENT."
  (%check-reals "a gradient's coordinate" cx cy)
  (%check-positive radius "a gradient's radius")
  (list :radial-gradient cx cy radius (%gradient-stops stops)))

(defun %paint-source (source)
  (cond ((%headed-p source :linear-gradient)
         (%with-parts (x0 y0 x1 y1 stops) (source (rest source))
           (make-linear-gradient x0 y0 x1 y1 stops)))
        ((%headed-p source :radial-gradient)
         (%with-parts (cx cy radius stops) (source (rest source))
           (make-radial-gradient cx cy radius stops)))
        (t (ensure-draw-color source))))

;;; Paints

(%define-keyed make-fill-paint (source) ((blur 0)) "a fill"
               "The paint (:fill SOURCE :blur BLUR) that fills a shape. SOURCE is a colour or a gradient;
the key :BLUR the standard deviation of a Gaussian, 0 for none."
               (list :fill (%paint-source source) :blur (%check-size blur "the blur")))

(defun %dashes (dashes)
  (unless (and (%proper-list-p dashes) (evenp (length dashes)))
    (%refuse dashes "dashes must be NIL or an even number of lengths: ~S" dashes))
  (loop for dash in dashes collect (%check-positive dash "a dash")))

(%define-keyed make-stroke-paint (source)
               ((width 1) (cap :butt) (join :miter) (miter-limit 4) dashes (dash-offset 0) (blur 0))
               "a stroke"
               "The paint (:stroke SOURCE :width ... :blur ...) that draws a shape's outline, its keys
always in one order. The keys and their defaults: :WIDTH 1; :CAP :BUTT, :ROUND or :SQUARE;
:JOIN :MITER, :ROUND or :BEVEL; :MITER-LIMIT 4, a miter longer than that times half the width
is a bevel; :DASHES NIL or an even number of positive reals (on, off, ...), begun at
:DASH-OFFSET 0; :BLUR 0."
               (list :stroke (%paint-source source)
                     :width (%check-positive width "the stroke's width")
                     :cap (%check-choice cap "the cap" '(:butt :round :square))
                     :join (%check-choice join "the join" '(:miter :round :bevel))
                     :miter-limit (if (and (%draw-real-p miter-limit) (<= 1 miter-limit))
                                      miter-limit
                                      (%refuse miter-limit "the miter limit must be a real not below 1: ~S"
                                               miter-limit))
                     :dashes (%dashes dashes)
                     :dash-offset (%check-real dash-offset "the dash offset")
                     :blur (%check-size blur "the blur")))

(defun ensure-paint (designator)
  "The paint of DESIGNATOR: a paint, its missing keys filled in; a colour or a gradient is a
fill. Of a key given twice the first counts, as in a call."
  (cond ((%headed-p designator :fill)
         (apply #'make-fill-paint (second designator) (cddr designator)))
        ((%headed-p designator :stroke)
         (apply #'make-stroke-paint (second designator) (cddr designator)))
        (t (make-fill-paint designator))))

(defun %line-paint (designator)
  "A line's paint: a colour or a gradient is a stroke of width 1, a fill is refused."
  (cond ((%headed-p designator :stroke) (ensure-paint designator))
        ((%headed-p designator :fill) (%refuse designator "a line takes a stroke, not a fill"))
        (t (make-stroke-paint designator))))

;;; Text styles

(defparameter *text-style-keys*
  '(:families :size :weight :slant :color :decoration :align :direction :max-lines :ellipsis
    :locale :line-height)
  "The keys of a text style, in its one order.")

(defun %style-families (families)
  (let ((families (if (stringp families) (list families) families)))
    (unless (and (consp families) (%proper-list-p families)
                 (every (lambda (name) (and (stringp name) (plusp (length name)))) families))
      (%refuse families "the families must be a non-empty string or a list of them: ~S" families))
    (mapcar #'copy-seq families)))

(defun %style-decoration (decoration)
  (let ((given (if (listp decoration) decoration (list decoration)))
        (known '(:underline :overline :line-through)))
    (unless (and (%proper-list-p given) (subsetp given known))
      (%refuse decoration "the decoration must be NIL, one or a list of ~S: ~S" known decoration))
    (remove-if-not (lambda (line) (member line given)) known)))

(defun %optional-string (value what)
  (unless (typep value '(or null string)) (%refuse value "~A must be NIL or a string: ~S" what value))
  (copy-seq value))

(%define-keyed make-text-style ()
               ((families '("sans-serif")) (size 13) (weight 400) (slant :normal) (color '(:rgba 0 0 0 1))
                decoration (align :start) (direction :ltr) max-lines ellipsis locale line-height)
               "a text style"
               "A text style: a property list with these twelve keys in this order. Of a key given twice the
first counts, so a changed copy is (apply #'make-text-style :size 20 style).

:FAMILIES is a string or a list of strings (\"sans-serif\"), :SIZE a positive real (13), :WEIGHT
an integer 1-1000 (400), :SLANT :NORMAL or :ITALIC, :COLOR as for ENSURE-DRAW-COLOR (black),
:DECORATION NIL, one or a list of :UNDERLINE :OVERLINE :LINE-THROUGH, :ALIGN :START, :CENTER,
:END, :LEFT, :RIGHT or :JUSTIFY, :DIRECTION :LTR or :RTL, :MAX-LINES NIL or a positive integer,
:ELLIPSIS and :LOCALE NIL or a string. :LINE-HEIGHT is NIL for the measurer's own or a positive
real, the height of a line as a multiple of the size and not a length: 2 at the size 10 is 20."
               (unless (typep weight '(integer 1 1000))
                 (%refuse weight "the weight must be an integer from 1 to 1000: ~S" weight))
               (unless (typep max-lines '(or null (integer 1)))
                 (%refuse max-lines "max-lines must be NIL or a positive integer: ~S" max-lines))
               (list :families (%style-families families)
                     :size (%check-positive size "the size")
                     :weight weight
                     :slant (%check-choice slant "the slant" '(:normal :italic))
                     :color (ensure-draw-color color)
                     :decoration (%style-decoration decoration)
                     :align (%check-choice align "the alignment" '(:start :center :end :left :right :justify))
                     :direction (%check-choice direction "the direction" '(:ltr :rtl))
                     :max-lines max-lines
                     :ellipsis (%optional-string ellipsis "the ellipsis")
                     :locale (%optional-string locale "the locale")
                     :line-height (and line-height (%check-positive line-height "the line height"))))

(defun %complete-text-style (style)
  "STYLE, a property list with some of the keys, with the others filled in."
  (apply #'make-text-style (%check-draw-keys style *text-style-keys* "a text style")))

(defun validate-text-style (style)
  "STYLE when it is in MAKE-TEXT-STYLE's own form, all keys in order; else INVALID-DRAW-LIST."
  (unless (equal style (%complete-text-style style))
    (%refuse style "not the form MAKE-TEXT-STYLE gives: ~S" style))
  style)

;;; Path segments

(defun path-move (x y)
  "The path segment (:move X Y): start a new part at the point."
  (%check-reals "a path coordinate" x y)
  (list :move x y))

(defun path-line (x y)
  "The path segment (:line X Y): a straight line to the point."
  (%check-reals "a path coordinate" x y)
  (list :line x y))

(defun path-quad (cx cy x y)
  "The path segment (:quad CX CY X Y): a quadratic curve to (X, Y) with one control point."
  (%check-reals "a path coordinate" cx cy x y)
  (list :quad cx cy x y))

(defun path-cubic (c1x c1y c2x c2y x y)
  "The path segment (:cubic ...): a cubic curve to (X, Y) with two control points."
  (%check-reals "a path coordinate" c1x c1y c2x c2y x y)
  (list :cubic c1x c1y c2x c2y x y))

(defun path-arc (x y width height start sweep)
  "The path segment (:arc ...): the part of the oval inscribed in the box, from the angle
START through SWEEP degrees (0 along +x, clockwise on screen), joined to the current point by
a line."
  (%check-box x y width height)
  (%check-reals "an angle" start sweep)
  (list :arc x y width height start sweep))

(defun path-close ()
  "The path segment (:close): a line back to the start of the part."
  (list :close))

(defparameter *path-segment-constructors*
  '((:move path-move 2) (:line path-line 2) (:quad path-quad 4) (:cubic path-cubic 6)
    (:arc path-arc 6) (:close path-close 0))
  "kind -> its constructor and the number of its arguments.")

(defun %path-segment (segment)
  (let ((entry (and (consp segment) (%proper-list-p segment)
                    (assoc (first segment) *path-segment-constructors*))))
    (unless (and entry (= (length (rest segment)) (third entry)))
      (%refuse segment "not a path segment: ~S" segment))
    (apply (second entry) (rest segment))))

(defun %path-segments (segments)
  (unless (and (consp segments) (%proper-list-p segments))
    (%refuse segments "a path is a non-empty list of segments: ~S" segments))
  (let ((segments (mapcar #'%path-segment segments)))
    (unless (eq :move (first (first segments)))
      (%refuse segments "a path starts with a move, not ~S" (first segments)))
    segments))

(defun %fill-rule (rule)
  (%check-choice rule "the fill rule" '(:nonzero :evenodd)))

(defun %corner-radii (radii)
  "The four radii, clockwise from the top left, of RADII: one real or a list of four."
  (let ((radii (if (listp radii) radii (list radii radii radii radii))))
    (unless (and (%proper-list-p radii) (= 4 (length radii)))
      (%refuse radii "the radii must be one real or a list of four: ~S" radii))
    (loop for radius in radii collect (%check-size radius "a radius"))))

;;; Operations: the shapes

(defun draw-rect (x y width height paint)
  "The operation (:rect X Y WIDTH HEIGHT PAINT). PAINT as for ENSURE-PAINT."
  (%check-box x y width height)
  (list :rect x y width height (ensure-paint paint)))

(defun draw-rounded-rect (x y width height radii paint)
  "The operation (:rounded-rect X Y WIDTH HEIGHT (tl tr br bl) PAINT). RADII is one real or
four, clockwise from the top left."
  (%check-box x y width height)
  (list :rounded-rect x y width height (%corner-radii radii) (ensure-paint paint)))

(defun draw-oval (x y width height paint)
  "The operation (:oval X Y WIDTH HEIGHT PAINT): the oval inscribed in the box."
  (%check-box x y width height)
  (list :oval x y width height (ensure-paint paint)))

(defun draw-line (x0 y0 x1 y1 paint)
  "The operation (:line X0 Y0 X1 Y1 STROKE). A colour or a gradient is a stroke of width 1;
a fill is refused."
  (%check-reals "a coordinate" x0 y0 x1 y1)
  (list :line x0 y0 x1 y1 (%line-paint paint)))

(%define-keyed draw-path (segments paint) ((fill-rule :nonzero)) "a path"
               "The operation (:path SEGMENTS RULE PAINT). SEGMENTS (PATH-MOVE and the others) start with a
move; the key :FILL-RULE is :NONZERO, the default, or :EVENODD. A fill closes every open part."
               (list :path (%path-segments segments) (%fill-rule fill-rule) (ensure-paint paint)))

(%define-keyed draw-text (string x y style) (width) "a text"
               "The operation (:text STRING X Y STYLE WIDTH): (X, Y) is the top left of the layout box,
STYLE a text style or some of its keys, the key :WIDTH the wrap width or NIL."
               (unless (stringp string) (%refuse string "a text must be a string: ~S" string))
               (%check-reals "a coordinate" x y)
               (list :text (copy-seq string) x y (%complete-text-style style)
                     (and width (%check-positive width "the wrap width"))))

(%define-keyed draw-image (source x y width height) (source-rect) "an image"
               "The operation (:image SOURCE X Y WIDTH HEIGHT SOURCE-RECT). SOURCE is the renderer's own
object, anything but NIL, and never copied; the key :SOURCE-RECT is (x y width height) in the
source's pixels, or NIL for all of it."
               (unless source (%refuse source "an image needs a source"))
               (%check-box x y width height)
               (when source-rect
                 (unless (and (%proper-list-p source-rect) (= 4 (length source-rect)))
                   (%refuse source-rect "a source rectangle is (x y width height): ~S" source-rect))
                 (apply #'%check-box source-rect))
               (list :image source x y width height (copy-list source-rect)))

;;; Operations: the state

(defun draw-save ()
  "The operation (:save): keep the transform and the clip until the matching restore."
  (list :save))

(defun draw-restore ()
  "The operation (:restore): back to the transform and the clip of the last open save or layer."
  (list :restore))

(defun draw-translate (dx dy)
  "The operation (:translate DX DY), for what follows it."
  (%check-reals "a translation" dx dy)
  (list :translate dx dy))

(defun draw-scale (sx &optional (sy sx))
  "The operation (:scale SX SY), for what follows it."
  (%check-reals "a scale" sx sy)
  (list :scale sx sy))

(defun draw-rotate (degrees)
  "The operation (:rotate DEGREES) about the origin, clockwise on screen, for what follows it."
  (list :rotate (%check-real degrees "an angle")))

(defun draw-transform (a b c d e f)
  "The operation (:transform A B C D E F): x' = A x + C y + E, y' = B x + D y + F."
  (%check-reals "a matrix element" a b c d e f)
  (list :transform a b c d e f))

(defun draw-clip-rect (x y width height)
  "The operation (:clip-rect ...): the clip becomes its intersection with the rectangle, taken
in the coordinates of that moment."
  (%check-box x y width height)
  (list :clip-rect x y width height))

(defun draw-clip-rounded-rect (x y width height radii)
  "The operation (:clip-rounded-rect X Y WIDTH HEIGHT (tl tr br bl)); RADII as for
DRAW-ROUNDED-RECT."
  (%check-box x y width height)
  (list :clip-rounded-rect x y width height (%corner-radii radii)))

(%define-keyed draw-clip-path (segments) ((fill-rule :nonzero)) "a clip path"
               "The operation (:clip-path SEGMENTS RULE); the arguments as for DRAW-PATH."
               (list :clip-path (%path-segments segments) (%fill-rule fill-rule)))

(defun draw-layer (opacity)
  "The operation (:layer OPACITY): what follows, up to the matching restore, is drawn as one
picture and then put down at OPACITY, a real 0-1. It also saves the transform and the clip."
  (list :layer (%check-fraction opacity "the opacity")))

;;; Rebuilding: an operation from outside through its constructor

(defgeneric %rebuild (kind parts)
  (:documentation "The operation that KIND's constructor builds from PARTS. A renderer never
specialises this: the public constructors and VALIDATE-DRAW-LIST are the interface.")
  (:method (kind parts)
    (declare (ignore parts))
    (%refuse kind "unknown operation ~S" kind)))

(defvar *draw-operation-kinds* '() "The kind of every operation, from %DEFINE-REBUILD.")

(defmacro %define-rebuild (kind (&rest names) form)
  "KIND's operation has the parts NAMES, and FORM calls its constructor with them."
  `(progn (pushnew ,kind *draw-operation-kinds*)
     (defmethod %rebuild ((kind (eql ,kind)) parts)
       (%with-parts ,names (kind parts) ,form))))

(%define-rebuild :rect (x y w h paint) (draw-rect x y w h paint))
(%define-rebuild :rounded-rect (x y w h radii paint) (draw-rounded-rect x y w h radii paint))
(%define-rebuild :oval (x y w h paint) (draw-oval x y w h paint))
(%define-rebuild :line (x0 y0 x1 y1 paint) (draw-line x0 y0 x1 y1 paint))
(%define-rebuild :path (segments rule paint) (draw-path segments paint :fill-rule rule))
(%define-rebuild :text (string x y style width) (draw-text string x y style :width width))
(%define-rebuild :image (source x y w h rect) (draw-image source x y w h :source-rect rect))
(%define-rebuild :shadow (shape color blur dx dy)
  (draw-shadow shape color :blur blur :dx dx :dy dy))
(%define-rebuild :save () (draw-save))
(%define-rebuild :restore () (draw-restore))
(%define-rebuild :translate (dx dy) (draw-translate dx dy))
(%define-rebuild :scale (sx sy) (draw-scale sx sy))
(%define-rebuild :rotate (degrees) (draw-rotate degrees))
(%define-rebuild :transform (a b c d e f) (draw-transform a b c d e f))
(%define-rebuild :clip-rect (x y w h) (draw-clip-rect x y w h))
(%define-rebuild :clip-rounded-rect (x y w h radii) (draw-clip-rounded-rect x y w h radii))
(%define-rebuild :clip-path (segments rule) (draw-clip-path segments :fill-rule rule))
(%define-rebuild :layer (opacity) (draw-layer opacity))

;;; Shadows

(defparameter *shadow-shapes* '((:rect . 4) (:rounded-rect . 5) (:oval . 4) (:path . 2))
  "The kinds that can cast a shadow -> the number of their parts without the paint.")

(defun %shadow-shape (shape)
  "SHAPE, an operation with or without its paint, checked and without its paint."
  (let ((count (and (consp shape) (%proper-list-p shape)
                    (cdr (assoc (first shape) *shadow-shapes*)))))
    (unless count
      (%refuse shape "a shadow is cast by one of ~S, not by ~S" (mapcar #'car *shadow-shapes*) shape))
    (butlast (%rebuild (first shape)
                       (if (= count (length (rest shape)))
                           (append (rest shape) (list (make-fill-paint '(:rgba 0 0 0 1))))
                           (rest shape))))))

(%define-keyed draw-shadow (shape color) ((blur 0) (dx 0) (dy 0)) "a shadow"
               "The operation (:shadow SHAPE COLOR BLUR DX DY): SHAPE filled with COLOR, blurred by a
Gaussian of standard deviation :BLUR and moved by (:DX, :DY), keys that are 0 by default. SHAPE
is a rect, rounded-rect, oval or path operation, stored without its paint (it may come without
one)."
               (let ((shape (%shadow-shape shape))
                     (color (ensure-draw-color color)))
                 (%check-size blur "the blur")
                 (%check-reals "the offset" dx dy)
                 (list :shadow shape color blur dx dy)))

;;; Draw lists

(defun %check-operation (operation index)
  "OPERATION when it is in its canonical form, else INVALID-DRAW-LIST with INDEX and all of it."
  (flet ((refuse (control &rest args)
           (error 'invalid-draw-list :index index :operation operation
                                     :reason (let ((*print-circle* t))
                                               (apply #'format nil control args)))))
    (unless (and (consp operation) (%proper-list-p operation) (keywordp (first operation)))
      (refuse "an operation is a list that starts with a keyword: ~S" operation))
    (let ((canonical (handler-case (%rebuild (first operation) (rest operation))
                       (invalid-draw-list (c) (refuse "~A" (invalid-draw-list-reason c))))))
      (unless (equal operation canonical)
        (refuse "not the form its constructor gives: ~S, not ~S" canonical operation))
      operation)))

(defun %copy-operations (operations)
  "OPERATIONS, each a valid one, in conses of their own; an image's source is not copied."
  (loop for (kind . parts) in operations collect (%rebuild kind parts)))

(defun validate-draw-list (draw-list)
  "DRAW-LIST when it is valid, else INVALID-DRAW-LIST. It is valid when every operation is
EQUAL to what its constructor builds from the same parts, and saves, layers and restores
balance. A restore with nothing open is refused at its index, an open save or layer at the
index of the last one opened."
  (unless (%proper-list-p draw-list)
    (%refuse draw-list "a draw list is a proper list: ~S" draw-list))
  (let ((open '()))
    (loop for operation in draw-list
          for index from 0
          do (%check-operation operation index)
             (case (first operation)
               ((:save :layer) (push index open))
               (:restore
                (unless open
                  (error 'invalid-draw-list :index index :operation operation
                                            :reason "a restore with nothing open"))
                (pop open))))
    (when open
      (error 'invalid-draw-list :index (first open) :operation (nth (first open) draw-list)
                                :reason "it is never restored")))
  draw-list)

(defun %flatten-operations (items &optional inside)
  "The operations in ITEMS, in order. NIL is dropped; what is neither an operation nor a list
is kept, for VALIDATE-DRAW-LIST to refuse at its index, and so is a list that holds itself:
INSIDE has the lists that ITEMS is in."
  (let ((inside (cons items inside)))
    (loop for item in items
          append (cond ((null item) '())
                       ((or (atom item) (keywordp (first item)) (not (%proper-list-p item))
                            (member item inside :test #'eq))
                        (list item))
                       (t (%flatten-operations item inside))))))

(defun make-draw-list (&rest items)
  "One flat, validated draw list of ITEMS: operations and lists of them, nested to any depth.
NIL is dropped. The list is fresh and shares nothing with ITEMS but the sources of images."
  (%copy-operations (validate-draw-list (%flatten-operations items))))

;;; Reading one operation

(defun %operation-paint (operation)
  "The paint of a painted shape, or NIL."
  (case (first operation)
    ((:rect :rounded-rect :oval :line :path) (first (last operation)))))

(defparameter *draw-paint-features* '(:linear-gradient :radial-gradient :dashes :blur))

(defun %operation-features (operation)
  (let* ((kind (first operation))
         (paint (%operation-paint operation))
         (source (first (second paint)))
         (blur (if (eq kind :shadow) (fourth operation) (getf (cddr paint) :blur 0))))
    (append (list kind)
            (when (member source '(:linear-gradient :radial-gradient)) (list source))
            (when (getf (cddr paint) :dashes) (list :dashes))
            (when (plusp blur) (list :blur)))))

(defun draw-operation-features (operation)
  "What a renderer must know to draw OPERATION: its kind, then those of :LINEAR-GRADIENT,
:RADIAL-GRADIENT, :DASHES and :BLUR that it uses. A shadow's shape is not named here, but
RESOLVE-DRAW-LIST looks at it. What is no valid operation is INVALID-DRAW-LIST."
  (%operation-features (%check-operation operation nil)))
