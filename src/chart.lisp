(in-package #:canvas-protocol)

;;; Chart model (backend-neutral) and the RENDER-CHART GF.
;;;
;;; MAKE-CHART kind &key series x-axis y-axis title description (legend :auto)
;;;   (width 640) (height 360) (bins 10) -> a validated CHART (VALIDATE-CHART).
;;;   X-AXIS / Y-AXIS default to (make-axis).
;;; Validation -> INVALID-CHART with FIELD:
;;;   :kind    not in +CHART-KINDS+
;;;   :series  empty; a non-SERIES element; duplicate names (STRING=); points
;;;            not of the effective mark's shape -- :line/:scatter/:step/:area
;;;            (real . real), :bar (string . real), :histogram reals; LABELS
;;;            given with a length different from the points'; MARK not in
;;;            +SERIES-MARKS+ or given on a :bar chart; MARKERS not T/NIL/:AUTO
;;;   :x-axis / :y-axis  min >= max when both given; :log scale with a value
;;;            (or min) <= 0 on that axis; :time scale with non-integer or
;;;            negative x values (universal times)
;;;   :bins    histogram bins not a positive integer
;;;   :width / :height  not a positive integer
;;;   :legend  not one of :auto T NIL
;;; MAKE-AXIS validates locally: scale not in +AXIS-SCALES+ -> :scale; min/max
;;;   not reals -> :min / :max; ticks not a list of reals -> :ticks.
;;; MAKE-SERIES name points &key color labels mark (markers :auto): NAME a string,
;;;   POINTS a list or vector. Bad arguments -> TYPE-ERROR (CHECK-TYPE).
;;;   MARK (0.6.0) one of +SERIES-MARKS+ (:line :scatter :step :area) or NIL =
;;;     the chart kind's mark. A :line / :scatter chart takes any mark. A
;;;     :histogram chart bins the series with mark NIL and draws the others as
;;;     overlays (e.g. a density :line). A :bar chart takes only NIL: bars are
;;;     categorical, so they stay chart-level (no :bar series mark).
;;;     SERIES-EFFECTIVE-MARK series kind -> the mark drawn: the series' MARK,
;;;     else KIND (:line :scatter :bar :histogram).
;;;   MARKERS (0.6.0) T, NIL or :AUTO: point markers on line-like marks (:line
;;;     :step :area). :AUTO = on up to *AUTO-MARKERS-LIMIT* points, off above.
;;;     Scatter points are the mark itself; MARKERS does not apply to them.
;;;     SERIES-MARKERS-P series -> T or NIL with :AUTO resolved.
;;; Point shape follows the effective mark: :line :scatter :step :area take
;;;   (real . real), :bar (string . real), :histogram reals.
;;;
;;; RENDER-CHART backend chart &key -> an html-protocol node. The method on
;;; NULL signals CHART-BACKEND-MISSING. CHART-NODE chart &key (backend
;;; *chart-backend*) calls it with restart USE-VALUE (a backend to use instead).

;;; 0.16.0 (canvas-protocol#22), three more kinds. The x axis of each is categorical, as a
;;; :bar chart's, and none takes a series MARK.
;;; :STACKED-BAR points (string . real): the bars of a category stand on each other in series
;;;   order, negative values below 0 (CHART-STACKS). The y axis is :linear.
;;; :BOX points (string . reals), a non-empty list or vector of samples a box (BOX-SUMMARY).
;;; :HEATMAP one series, points ((x-string . y-string) . real), a cell each. Both axes are
;;;   categorical, the first y category at the top. COLOR-AXIS (MAKE-AXIS: label, min, max,
;;;   format; :linear) is the scale of the colours (CHART-COLOR-SCALE), *CHART-SEQUENTIAL-PALETTE*
;;;   from its low end to its high end. LEGEND :AUTO shows the scale.
;;;   Bad COLOR-AXIS -> INVALID-CHART :color-axis.

;;; 0.19.0 (canvas-protocol#80), three arguments of MAKE-CHART:
;;; ORIENTATION :vertical (the default) or, for :bar and :stacked-bar, :horizontal: the y axis
;;;   has the categories, the first at the top, and the x axis the values with its scale,
;;;   bounds, ticks and format. HEIGHT is then by default as high as the rows need.
;;;   Else INVALID-CHART :orientation.
;;; VALUE-LABELS T: the value at the end of each bar, the total at the end of a stack
;;;   (CHART-BAR-LABELS), for the two kinds of bars. Else INVALID-CHART :value-labels.
;;; VALUE-LINES T: a line through the plot at each tick of the value axis (CHART-VALUE-AXIS),
;;;   for every kind but :heatmap. Else INVALID-CHART :value-lines.
;;; A chart backend names those of the three that it draws in CHART-BACKEND-CAPABILITIES;
;;; RENDER-CHART refuses a chart that needs another, INVALID-CHART with the argument as field.

(defparameter +bar-kinds+ '(:bar :stacked-bar))

(defparameter +chart-kinds+ '(:line :bar :scatter :histogram :stacked-bar :box :heatmap))
(defparameter +axis-scales+ '(:linear :log :time))
(defparameter +series-marks+ '(:line :scatter :step :area)
  "Per-series marks MAKE-SERIES accepts (0.6.0). NIL = the chart kind's mark.")


(defvar *auto-markers-limit* 100
  "MARKERS :AUTO draws point markers on a series of at most this many points.
Above it a line is drawn without them: at 640 px, 100 points are ~6 px apart,
the diameter of a marker, so more would merge into a band.")

(defparameter *chart-palette*
  '("#E69F00" "#56B4E9" "#009E73" "#F0E442" "#0072B2" "#D55E00" "#CC79A7" "#000000")
  "Okabe-Ito colour-blind-safe palette, in series order.")

(defparameter *chart-sequential-palette*
  '("#440154" "#3B528B" "#21918C" "#5EC962" "#FDE725")
  "The colours of a heat map from low to high, evenly spaced: five stops of viridis, whose
lightness rises all the way, so it reads without colour vision.")

(defvar *chart-backend* nil
  "Backend used by CHART-NODE and RENDER of a chart (e.g. canvas-backend-svg's).")

(defclass chart-backend () ()
  (:documentation "Base class of chart backends."))

(defgeneric chart-backend-capabilities (backend)
  (:documentation "What of 0.19.0 BACKEND draws: a list of :HORIZONTAL-BARS, :VALUE-LABELS and
:VALUE-LINES. RENDER-CHART refuses a chart that needs one that is not in it.")
  (:method ((backend chart-backend)) '()))

(defgeneric render-chart (backend chart &key)
  (:documentation "Render CHART with BACKEND to an html-protocol node."))

(defmethod render-chart ((backend null) chart &key)
  (error 'chart-backend-missing :chart chart))

;;; A chart's text is as large as the picture's scale allows, and only the chart knows its own
;;; width: the mark lets a sheet give a wide one a larger least width (#74).
(defparameter *wide-chart-width* 480
  "A chart wider than this has data-chart-width=\"wide\" on its figure.")

(defun %mark-wide-chart (chart node)
  "NODE, its data-chart-width attribute set when it is the figure of a wide CHART."
  (when (and (> (chart-width chart) *wide-chart-width*)
             (stack-html:html-element-p node)
             (stack-html:element-attr node "data-chart")
             (not (stack-html:element-attr node "data-chart-width")))
    (setf (stack-html:html-element-attributes node)
          (append (stack-html:html-element-attributes node)
                  (list (cons "data-chart-width" "wide")))))
  node)

(defun chart-node (chart &key (backend *chart-backend*))
  (unless (chart-p chart)
    (%canvas-error "chart-node needs a chart: ~S" chart))
  (restart-case (%mark-wide-chart chart (render-chart backend chart))
    (use-value (other-backend)
      :report "Render the chart with another backend."
      (chart-node chart :backend other-backend))))

(defclass axis ()
  ((label :initarg :label :initform nil :reader axis-label)
   (scale :initarg :scale :initform :linear :reader axis-scale)
   (min :initarg :min :initform nil :reader axis-min)
   (max :initarg :max :initform nil :reader axis-max)
   (ticks :initarg :ticks :initform nil :reader axis-ticks)
   (format :initarg :format :initform nil :reader axis-format)))

(defclass series ()
  ((name :initarg :name :reader series-name)
   (points :initarg :points :reader series-points)
   (color :initarg :color :initform nil :reader series-color)
   (labels :initarg :labels :initform nil :reader series-labels)
   (mark :initarg :mark :initform nil :reader series-mark)
   (markers :initarg :markers :initform :auto :reader series-markers)))

(defun series-effective-mark (series kind)
  "The mark SERIES is drawn with in a chart of KIND: its MARK, else KIND."
  (or (series-mark series) kind))

(defun series-markers-p (series)
  "T when SERIES draws point markers on a line-like mark (:auto resolved)."
  (let ((m (series-markers series)))
    (if (eq m :auto)
        (<= (length (series-points series)) *auto-markers-limit*)
        (and m t))))

(defclass chart ()
  ((kind :initarg :kind :reader chart-kind)
   (series :initarg :series :reader chart-series)
   (x-axis :initarg :x-axis :reader chart-x-axis)
   (y-axis :initarg :y-axis :reader chart-y-axis)
   (title :initarg :title :initform nil :reader chart-title)
   (description :initarg :description :initform nil :reader chart-description)
   (legend :initarg :legend :initform :auto :reader chart-legend)
   (width :initarg :width :initform 640 :reader chart-width)
   (height :initarg :height :initform 360 :reader chart-height)
   (bins :initarg :bins :initform 10 :reader chart-bins)
   (color-axis :initarg :color-axis :reader chart-color-axis)
   (orientation :initarg :orientation :initform :vertical :reader chart-orientation)
   (value-labels :initarg :value-labels :initform nil :reader chart-value-labels)
   (value-lines :initarg :value-lines :initform nil :reader chart-value-lines)))

(defun chart-p (object)
  (typep object 'chart))

(defun %horizontal-p (chart)
  (eq :horizontal (chart-orientation chart)))

(defun chart-value-axis (chart)
  "The AXIS that has the values of CHART: the x axis of horizontal bars, else the y axis."
  (check-type chart chart)
  (if (%horizontal-p chart) (chart-x-axis chart) (chart-y-axis chart)))

(defmethod render-chart :before ((backend chart-backend) (chart chart) &key)
  (loop with able = (chart-backend-capabilities backend)
        for (capability field needed what)
          in `((:horizontal-bars :orientation ,(%horizontal-p chart) "horizontal bars")
               (:value-labels :value-labels ,(chart-value-labels chart) "values at the ends of bars")
               (:value-lines :value-lines ,(chart-value-lines chart) "lines at the ticks of the values"))
        when (and needed (not (member capability able)))
          do (%invalid field "the chart backend ~A does not draw ~A"
                       (class-name (class-of backend)) what)))

(defun %invalid (field control &rest args)
  (error 'invalid-chart :field field :reason (apply #'format nil control args)))

(defun %point-ok-p (mark point)
  (ecase mark
    ((:line :scatter :step :area) (and (consp point) (realp (car point)) (realp (cdr point))))
    ((:bar :stacked-bar) (and (consp point) (stringp (car point)) (realp (cdr point))))
    (:box (and (consp point) (stringp (car point))
               (let ((samples (cdr point)))
                 (and (or (consp samples) (vectorp samples))
                      (or (vectorp samples) (%proper-list-p samples))
                      (plusp (length samples))
                      (every #'realp samples)))))
    (:heatmap (and (consp point) (consp (car point)) (stringp (caar point)) (stringp (cdar point))
                   (realp (cdr point))))
    (:histogram (realp point))))

(defun %point-values (mark axis point)
  "The real values that POINT puts on AXIS (:x or :y), a list."
  (ecase mark
    ((:line :scatter :step :area) (list (if (eq axis :x) (car point) (cdr point))))
    ((:bar :stacked-bar) (when (eq axis :y) (list (cdr point))))
    (:box (when (eq axis :y) (coerce (cdr point) 'list)))
    (:heatmap '())
    (:histogram (when (eq axis :x) (list point)))))

(defun %axis-values (kind series axis)
  "The real values the chart puts on AXIS (:x or :y)."
  (loop for s in series
        for mark = (series-effective-mark s kind)
        append (loop for point in (coerce (series-points s) 'list)
                     append (%point-values mark axis point))))

(defun %validate-series (kind series)
  (unless (and (consp series) (%proper-list-p series))
    (%invalid :series "a chart needs a non-empty list of series"))
  (dolist (s series)
    (unless (typep s 'series)
      (%invalid :series "not a series: ~S" s))
    (unless (stringp (series-name s))
      (%invalid :series "series name must be a string: ~S" (series-name s)))
    (unless (member (series-mark s) (cons nil +series-marks+))
      (%invalid :series "series ~S: mark ~S is not NIL or one of ~S"
                (series-name s) (series-mark s) +series-marks+))
    (when (and (member kind '(:bar :stacked-bar :box :heatmap)) (series-mark s))
      (%invalid :series "series ~S: a ~(~A~) chart takes no series mark (got ~S)"
                (series-name s) kind (series-mark s)))
    (unless (member (series-markers s) '(t nil :auto))
      (%invalid :series "series ~S: markers ~S is not T, NIL or :AUTO"
                (series-name s) (series-markers s)))
    (let* ((points (series-points s))
           (point-labels (series-labels s))
           (mark (series-effective-mark s kind)))
      (unless (and (typep points 'sequence)
                   (or (vectorp points) (%proper-list-p points)))
        (%invalid :series "series ~S: points must be a list or vector" (series-name s)))
      (unless (every (lambda (p) (%point-ok-p mark p)) points)
        (%invalid :series "series ~S: points must be ~A for a ~(~A~) ~A" (series-name s)
                  (ecase mark
                    ((:line :scatter :step :area) "(real . real)")
                    ((:bar :stacked-bar) "(string . real)")
                    (:box "(string . non-empty list or vector of reals)")
                    (:heatmap "((string . string) . real)")
                    (:histogram "reals"))
                  mark (if (series-mark s) "mark" "chart")))
      (when point-labels
        (unless (and (typep point-labels 'sequence)
                     (or (vectorp point-labels) (%proper-list-p point-labels))
                     (= (length point-labels) (length points)))
          (%invalid :series "series ~S: labels must match the points in length"
                    (series-name s))))))
  (let ((names (mapcar #'series-name series)))
    (unless (= (length names) (length (remove-duplicates names :test #'string=)))
      (%invalid :series "duplicate series names in ~S" names))))

(defun %validate-chart-axis (field axis points)
  (unless (typep axis 'axis)
    (%invalid field "not an axis: ~S" axis))
  (let ((min (axis-min axis))
        (max (axis-max axis))
        (reals (remove-if-not #'realp points)))
    (when (and min max (>= min max))
      (%invalid field "min ~A must be below max ~A" min max))
    (case (axis-scale axis)
      (:log
       (when (or (and min (<= min 0)) (and max (<= max 0)) (some (lambda (v) (<= v 0)) reals))
         (%invalid field "a log scale needs positive values and bounds")))
      (:time
       (unless (every (lambda (v) (typep v '(integer 0))) reals)
         (%invalid field "a time scale needs non-negative integer values (universal times)"))))))

(defun %validate-bar-options (chart)
  (let* ((kind (chart-kind chart))
         (bars (member kind +bar-kinds+)))
    (unless (member (chart-orientation chart) '(:vertical :horizontal))
      (%invalid :orientation "orientation must be :vertical or :horizontal: ~S"
                (chart-orientation chart)))
    (when (and (%horizontal-p chart) (not bars))
      (%invalid :orientation "only bars can be horizontal, not a chart of the kind ~S" kind))
    (loop for (field value) in `((:value-labels ,(chart-value-labels chart))
                                 (:value-lines ,(chart-value-lines chart)))
          unless (member value '(t nil))
            do (%invalid field "~(~A~) must be T or NIL: ~S" field value))
    (when (and (chart-value-labels chart) (not bars))
      (%invalid :value-labels "only bars have value labels, not a chart of the kind ~S" kind))
    (when (and (chart-value-lines chart) (eq kind :heatmap))
      (%invalid :value-lines "a heat map has no value axis"))))

(defun validate-chart (chart)
  "Return CHART or signal INVALID-CHART."
  (let ((kind (chart-kind chart))
        (series (chart-series chart)))
    (unless (member kind +chart-kinds+)
      (%invalid :kind "kind ~S is not one of ~S" kind +chart-kinds+))
    (%validate-bar-options chart)
    (%validate-series kind series)
    (let ((x-values (%axis-values kind series :x))
          (y-values (%axis-values kind series :y)))
      (when (%horizontal-p chart) (rotatef x-values y-values))
      (%validate-chart-axis :x-axis (chart-x-axis chart) x-values)
      (%validate-chart-axis :y-axis (chart-y-axis chart) y-values))
    (when (and (eq kind :stacked-bar) (not (eq :linear (axis-scale (chart-value-axis chart)))))
      (%invalid (if (%horizontal-p chart) :x-axis :y-axis)
                "a stacked bar chart needs a linear scale: its bars start at 0"))
    (when (eq kind :heatmap)
      (when (rest series)
        (%invalid :series "a heat map takes one series, not ~D" (length series)))
      (%validate-chart-axis :color-axis (chart-color-axis chart) '())
      (unless (eq :linear (axis-scale (chart-color-axis chart)))
        (%invalid :color-axis "the scale of the colours must be linear")))
    (when (eq kind :histogram)
      (unless (typep (chart-bins chart) '(integer 1))
        (%invalid :bins "bins must be a positive integer: ~S" (chart-bins chart))))
    (unless (typep (chart-width chart) '(integer 1))
      (%invalid :width "width must be a positive integer: ~S" (chart-width chart)))
    (unless (typep (chart-height chart) '(integer 1))
      (%invalid :height "height must be a positive integer: ~S" (chart-height chart)))
    (unless (member (chart-legend chart) '(:auto t nil))
      (%invalid :legend "legend must be :auto, T or NIL: ~S" (chart-legend chart)))
    chart))

(defun %validate-axis (axis)
  (unless (member (axis-scale axis) +axis-scales+)
    (%invalid :scale "scale ~S is not one of ~S" (axis-scale axis) +axis-scales+))
  (unless (or (null (axis-min axis)) (realp (axis-min axis)))
    (%invalid :min "min must be a real: ~S" (axis-min axis)))
  (unless (or (null (axis-max axis)) (realp (axis-max axis)))
    (%invalid :max "max must be a real: ~S" (axis-max axis)))
  (let ((ticks (axis-ticks axis)))
    (unless (and (%proper-list-p ticks) (every #'realp ticks))
      (%invalid :ticks "ticks must be a list of reals: ~S" ticks)))
  axis)

(defmethod render ((c chart))
  (restart-case (chart-node c)
    (use-placeholder ()
      :report "Render a placeholder figure instead of the chart."
      (el :figure '(:data-chart "missing") (el :figcaption nil (chart-title c))))))

(defun make-axis (&key label (scale :linear) min max ticks format)
  (%validate-axis (make-instance 'axis :label label :scale scale :min min :max max
                                       :ticks ticks :format format)))

(defun make-series (name points &key color labels mark (markers :auto))
  (check-type name string)
  (check-type points sequence)
  (check-type mark (member nil :line :scatter :step :area))
  (check-type markers (member t nil :auto))
  (make-instance 'series :name name :points points :color color :labels labels
                         :mark mark :markers markers))

(defun %rows-height (chart)
  "The height of a chart of horizontal bars: 26 a category, 18 more for each further series of
:BAR, and the room above and below the plot."
  (+ (if (%legend-shown-p chart) 40 16)
     (if (chart-title chart) 26 0)
     (* (max 1 (length (nth-value 1 (chart-categories chart))))
        (+ 8 (* 18 (if (eq :bar (chart-kind chart)) (length (chart-series chart)) 1))))
     (if (axis-label (chart-x-axis chart)) 56 40)))

(defun make-chart (kind &key series x-axis y-axis title description (legend :auto)
                          (width 640) (height nil height-p) (bins 10) color-axis
                          (orientation :vertical) value-labels value-lines)
  "A validated CHART. See the file header. HEIGHT is 360, or what the rows of horizontal bars need."
  (let ((chart (validate-chart
                (make-instance 'chart :kind kind :series series
                                      :x-axis (or x-axis (make-axis)) :y-axis (or y-axis (make-axis))
                                      :title title :description description :legend legend
                                      :width width :height (if height-p height 360) :bins bins
                                      :color-axis (or color-axis (make-axis))
                                      :orientation orientation
                                      :value-labels value-labels :value-lines value-lines))))
    (when (and (%horizontal-p chart) (not height-p))
      (setf (slot-value chart 'height) (%rows-height chart)))
    chart))
