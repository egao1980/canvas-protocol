(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 8 of 8: a chart as a draw list.
;;;
;;; Domains, ticks, bands, bins and marks follow the rules of canvas-backend-svg
;;; 0.2.0, but nothing is rounded: every coordinate is a rational, so two series
;;; or two renderers agree exactly.

;;; What the parts share: the measurer and the theme

;;; 0.19.0: no label of a tick is outside the picture; horizontal bars, values at the ends of
;;; bars and lines at the values (CHART-DRAW-PARTS).

(defstruct (%chart-look (:constructor %make-chart-look (measurer theme scheme)))
  measurer theme scheme)

(defun %look-value (look token)
  (theme-value (%chart-look-theme look) token :scheme (%chart-look-scheme look)))

(defun %look-style (look size color &rest keys)
  "A text style in the theme's font, its tokens for the size and the colour."
  (apply #'make-text-style :families (%look-value look :font) :size (%look-value look size)
                           :color (%look-value look color) keys))

(defun %look-extent (look string style)
  "-> (values width height) of STRING, rationals."
  (with-text-layout (layout (%chart-look-measurer look) string style)
    (values (rational (text-layout-width layout)) (rational (text-layout-height layout)))))

(defun %text-placed (look string style x across y down)
  "The text with the point (X, Y) at the fraction ACROSS of its width and DOWN of its height."
  (multiple-value-bind (width height) (%look-extent look string style)
    (draw-text string (- x (* across width)) (- y (* down height)) style)))

(defun %text-between (look string style x across y down low high)
  "As %TEXT-PLACED, but moved so that the text is between LOW and HIGH when it is not."
  (multiple-value-bind (width height) (%look-extent look string style)
    (draw-text string
               (max low (min (- x (* across width)) (- high width)))
               (- y (* down height))
               style)))

(defun %text-cut (look string style room)
  "STRING, or as much of it as fits in ROOM with an ellipsis after it."
  (if (<= (%look-extent look string style) room)
      string
      (loop for end from (max 0 (1- (length string))) downto 0
            for cut = (concatenate 'string (subseq string 0 end) "…")
            when (or (zerop end) (<= (%look-extent look cut style) room))
              return cut)))

(defun %rule-line (look x0 y0 x1 y1)
  (draw-line x0 y0 x1 y1 (ensure-draw-color (%look-value look :line))))

;;; Axes

(defstruct (%chart-axis (:constructor %make-chart-axis (scale d0 d1 p0 p1 &optional ticks)))
  "An axis with the domain D0 to D1 drawn from P0 to P1; TICKS are (value label position)."
  scale d0 d1 p0 p1 ticks)

(defun %decades (x)
  "The decimal logarithm of the rational X: exact for a power of ten, else a double."
  (or (%power-of-ten x) (/ (log (float x 1d0)) (log 10d0))))

(defun %axis-position (axis value)
  "Where VALUE, moved into the domain, is on AXIS: a rational."
  (let* ((d0 (%chart-axis-d0 axis))
         (d1 (%chart-axis-d1 axis))
         (p0 (%chart-axis-p0 axis))
         (value (max d0 (min d1 (%rat value))))
         (part (if (eq :log (%chart-axis-scale axis))
                   (rational (/ (- (%decades value) (%decades d0))
                                (- (%decades d1) (%decades d0))))
                   (/ (- value d0) (- d1 d0)))))
    (+ p0 (* part (- (%chart-axis-p1 axis) p0)))))

(defun %axis-labeller (axis default)
  "The function that prints a value of the model's AXIS: its FORMAT when it has one."
  (let ((format (axis-format axis)))
    (typecase format
      (null default)
      (string (lambda (value) (format nil format value)))
      (t (lambda (value)
           (let ((text (funcall format value)))
             (if (stringp text)
                 text
                 (error 'canvas-error
                        :message (format nil "axis format returned ~S, not a string" text)))))))))

(defun %chart-axis (axis scale values p0 p1 &key exact)
  "The %CHART-AXIS of the model's AXIS for VALUES."
  (multiple-value-bind (d0 d1 automatic labeller)
      (%axis-domain scale values (axis-min axis) (axis-max axis) :exact exact)
    (let* ((explicit (axis-ticks axis))
           (ticks (remove-if-not (lambda (value) (<= d0 value d1))
                                 (if explicit
                                     (sort (remove-duplicates (mapcar #'%rat explicit)) #'<)
                                     automatic)))
           (ticks (if (and (eq scale :log) (null explicit) (null ticks)) (list d0 d1) ticks))
           (label (%axis-labeller axis (cond ((null explicit) labeller)
                                             ((eq scale :time) #'format-time)
                                             (t #'format-number))))
           (result (%make-chart-axis scale d0 d1 p0 p1)))
      (setf (%chart-axis-ticks result)
            (loop for value in ticks
                  collect (list value (funcall label value) (%axis-position result value))))
      result)))

(defun %axis-base (axis)
  "The value that bars and areas grow from: 0 moved into the domain; a log axis' lower end."
  (if (eq :log (%chart-axis-scale axis))
      (%chart-axis-d0 axis)
      (max (%chart-axis-d0 axis) (min (%chart-axis-d1 axis) 0))))

(defun %x-axis-operations (look axis label left right bottom width height)
  "The x axis along BOTTOM of the plot from LEFT to RIGHT, in a chart of WIDTH by HEIGHT."
  (let ((style (%look-style look :text-s :muted)))
    (append (list (%rule-line look left bottom right bottom))
            (loop for (nil text position) in (%chart-axis-ticks axis)
                  collect (%rule-line look position bottom position (+ bottom 6))
                  collect (%text-between look text style position 1/2 (+ bottom 8) 0 0 width))
            (when label
              (list (%text-placed look label (%look-style look :text-s :fg)
                                  (/ (+ left right) 2) 1/2 (- height 4) 1))))))

(defun %y-axis-operations (look axis label left bottom top)
  "The y axis at LEFT of the plot from BOTTOM to TOP. A name longer than the room is cut; its
tick has all of it."
  (let* ((style (%look-style look :text-s :muted))
         (band (eq :band (%chart-axis-scale axis)))
         (room (- left 9 (if label 24 0))))
    (append (list (%rule-line look left bottom left top))
            (loop for (nil text position) in (%chart-axis-ticks axis)
                  collect (%rule-line look (- left 6) position left position)
                  collect (%text-placed look (if band (%text-cut look text style room) text)
                                        style (- left 9) 1 position 1/2))
            (when label
              (list (draw-save) (draw-translate 16 (/ (+ bottom top) 2)) (draw-rotate -90)
                    (%text-placed look label (%look-style look :text-s :fg) 0 1/2 0 1/2)
                    (draw-restore))))))

;;; Marks

(defun %hex-color (text)
  "The draw colour of #RRGGBB."
  (ensure-draw-color (parse-theme-color text)))

(defun %faint (color)
  "COLOR for the inside of a shape: a quarter opaque."
  (destructuring-bind (red green blue) (%rgb-of color)
    (make-draw-color red green blue 1/4)))

(defun %series-colors (all-series scheme)
  "One draw colour a series: its own, else the palette's in series order."
  (loop with palette = (if (eq scheme :dark) *chart-palette-dark* *chart-palette*)
        for series in all-series
        for index from 0
        for own = (series-color series)
        collect (handler-case
                    (%hex-color (or own (nth (mod index (length palette)) palette)))
                  (canvas-theme-error ()
                    (%invalid :series "series ~S: a draw list needs a #rrggbb colour, not ~S"
                              (series-name series) own)))))

(defun %series-items (series)
  (coerce (series-points series) 'list))

(defun %dot (x y radius color)
  (draw-oval (- x radius) (- y radius) (* 2 radius) (* 2 radius) color))

(defun %polyline (points)
  (loop for (x y) in points
        for segment = #'path-move then #'path-line
        collect (funcall segment x y)))

(defun %step-points (points)
  "Each point, then the next one's x at this y."
  (loop for ((x y) next) on points
        collect (list x y)
        when next collect (list (first next) y)))

(defun %line-operations (series mark points base color)
  "A :LINE, :STEP or :AREA mark through POINTS; BASE is the y an area is closed at."
  (let ((linep (rest points)))
    (append
     (when (and linep (eq mark :area))
       (let ((edge (append (list (list (first (first points)) base)) points
                           (list (list (first (first (last points))) base)))))
         (list (draw-path (append (%polyline edge) (list (path-close)))
                          (%faint color)))))
     (when linep
       (list (draw-path (%polyline (if (eq mark :step) (%step-points points) points))
                        (make-stroke-paint color :width 2 :cap :round :join :round))))
     ;; one point has no line: its marker is always there
     (when (or (not linep) (series-markers-p series))
       (loop for (x y) in points collect (%dot x y 3 color))))))

(defun %point-operations (series mark x-axis y-axis color)
  "The marks of a series of (x . y) points; those outside a histogram's x domain are left out."
  (let ((points (loop for (x . y) in (%series-items series)
                      when (<= (%chart-axis-d0 x-axis) (%rat x) (%chart-axis-d1 x-axis))
                        collect (list (%axis-position x-axis x) (%axis-position y-axis y)))))
    (if (eq mark :scatter)
        (loop for (x y) in points collect (%dot x y 4 color))
        (%line-operations series mark points (%axis-position y-axis (%axis-base y-axis)) color))))

(defun %bar (left right value y-axis color &optional (base (%axis-base y-axis)))
  "The rectangle from BASE to VALUE."
  (let* ((value (%rat value))
         (top (%axis-position y-axis (max value base)))
         (bottom (%axis-position y-axis (min value base))))
    (draw-rect left top (- right left) (- bottom top) color)))

;;; The plot of each kind -> (values x-axis y-axis series), series one list of
;;; operations a series

(defun %y-values (y-axis values)
  "VALUES of bars and the 0 they stand on; a log axis has no 0."
  (if (eq :log (axis-scale y-axis))
      (remove-if-not #'plusp values)
      (append values (list 0))))

(defgeneric %chart-plot (kind chart colors left right bottom top)
  (:documentation "-> (values x-axis y-axis series) for CHART in the plot box."))

(defun %point-plot (kind chart colors left right bottom top)
  (let* ((all-series (chart-series chart))
         (items (loop for series in all-series append (%series-items series)))
         (x (chart-x-axis chart))
         (y (chart-y-axis chart))
         (x-axis (%chart-axis x (axis-scale x) (mapcar #'car items) left right))
         (y-axis (%chart-axis y (axis-scale y) (mapcar #'cdr items) bottom top)))
    (values x-axis y-axis
            (loop for series in all-series
                  for color in colors
                  collect (%point-operations series (series-effective-mark series kind)
                                             x-axis y-axis color)))))

(defmethod %chart-plot ((kind (eql :line)) chart colors left right bottom top)
  (%point-plot kind chart colors left right bottom top))

(defmethod %chart-plot ((kind (eql :scatter)) chart colors left right bottom top)
  (%point-plot kind chart colors left right bottom top))

(defun %band-axis (categories p0 p1)
  "-> (values axis band start): an axis with a band a category from P0 to P1, the length of a
band, and the function from a category to where its band starts."
  (let* ((band (/ (- p1 p0) (max 1 (length categories))))
         (starts (make-hash-table :test #'equal)))
    (loop for category in categories
          for start from p0 by band
          do (setf (gethash category starts) start))
    (values (%make-chart-axis :band 0 1 p0 p1
                              (loop for category in categories
                                    collect (list category category
                                                  (+ (gethash category starts) (/ band 2)))))
            band
            (lambda (category) (gethash category starts)))))

(defun %bar-along (chart start size value axis color &optional (base (%axis-base axis)))
  "The bar of a category of CHART from START, SIZE thick, from BASE to VALUE on the value AXIS."
  (if (%horizontal-p chart)
      (let* ((value (%rat value))
             (left (%axis-position axis (min value base))))
        (draw-rect left start (- (%axis-position axis (max value base)) left) size color))
      (%bar start (+ start size) value axis color base)))

(defun %bar-axes (chart values left right bottom top)
  "-> (values x-axis y-axis value-axis band start) of the bars CHART for VALUES."
  (let* ((horizontal (%horizontal-p chart))
         (axis (chart-value-axis chart))
         (value-axis (%chart-axis axis (axis-scale axis) (%y-values axis values)
                                  (if horizontal left bottom) (if horizontal right top))))
    (multiple-value-bind (x-categories y-categories) (chart-categories chart)
      (multiple-value-bind (band-axis band start)
          (if horizontal (%band-axis y-categories top bottom) (%band-axis x-categories left right))
        (values (if horizontal value-axis band-axis) (if horizontal band-axis value-axis)
                value-axis band start)))))

(defmethod %chart-plot ((kind (eql :bar)) chart colors left right bottom top)
  (let ((all-series (chart-series chart)))
    (multiple-value-bind (x-axis y-axis value-axis band start)
        (%bar-axes chart (%axis-values kind all-series :y) left right bottom top)
      ;; the bars of a category share the inner four fifths of its band
      (let ((share (/ (* 4/5 band) (length all-series))))
        (values x-axis y-axis
                (loop for series in all-series
                      for color in colors
                      for inset from (/ band 10) by share
                      collect (loop for (category . value) in (%series-items series)
                                    collect (%bar-along chart (+ (funcall start category) inset) share
                                                        value value-axis color))))))))

(defmethod %chart-plot ((kind (eql :stacked-bar)) chart colors left right bottom top)
  (let ((stacks (chart-stacks chart)))
    (multiple-value-bind (x-axis y-axis value-axis band start)
        (%bar-axes chart (loop for stack in stacks append (mapcar #'third stack))
                   left right bottom top)
      (values x-axis y-axis
              (loop for stack in stacks
                    for color in colors
                    collect (loop for (category from to) in stack
                                  collect (%bar-along chart (+ (funcall start category) (/ band 10))
                                                      (* 4/5 band) to value-axis color from)))))))

(defun %box-operations (summary x width y-axis color)
  "The box of SUMMARY (BOX-SUMMARY) from X, WIDTH wide: whiskers with caps, box, median, outliers."
  (destructuring-bind (&key low q1 median q3 high outliers) summary
    (flet ((y (value) (%axis-position y-axis value))
           (across (inset y thickness)
             (draw-line (+ x inset) y (- (+ x width) inset) y
                        (make-stroke-paint color :width thickness))))
      (let ((middle (+ x (/ width 2)))
            (cap (/ width 4)))
        (append (list (draw-line middle (y low) middle (y q1) color)
                      (across cap (y low) 1)
                      (draw-line middle (y q3) middle (y high) color)
                      (across cap (y high) 1)
                      (draw-rect x (y q3) width (- (y q1) (y q3)) (%faint color))
                      (draw-rect x (y q3) width (- (y q1) (y q3))
                                 (make-stroke-paint color :width 1))
                      (across 0 (y median) 2))
                (loop for value in outliers collect (%dot middle (y value) 3 color)))))))

(defmethod %chart-plot ((kind (eql :box)) chart colors left right bottom top)
  (let* ((all-series (chart-series chart))
         (y (chart-y-axis chart))
         (y-axis (%chart-axis y (axis-scale y) (%axis-values kind all-series :y) bottom top)))
    (multiple-value-bind (x-axis band start) (%band-axis (chart-categories chart) left right)
      ;; as for bars; a box takes four fifths of its share, so that neighbours do not touch
      (let ((share (/ (* 4/5 band) (length all-series))))
        (values x-axis y-axis
                (loop for series in all-series
                      for color in colors
                      for inset from (/ band 10) by share
                      collect (loop for (category . samples) in (%series-items series)
                                    append (%box-operations
                                            (box-summary samples)
                                            (+ (funcall start category) inset (/ share 10))
                                            (* 4/5 share) y-axis color))))))))

(defmethod %chart-plot ((kind (eql :heatmap)) chart colors left right bottom top)
  (declare (ignore colors))
  (multiple-value-bind (x-categories y-categories) (chart-categories chart)
    (multiple-value-bind (x-axis width x-start) (%band-axis x-categories left right)
      (multiple-value-bind (y-axis height y-start) (%band-axis y-categories top bottom)
        (let ((color (chart-color-scale chart)))
          (values x-axis y-axis
                  (loop for series in (chart-series chart)
                        collect (loop for ((x . y) . value) in (%series-items series)
                                      collect (draw-rect (funcall x-start x) (funcall y-start y)
                                                         width height
                                                         (%hex-color (funcall color value)))))))))))

(defun %bin-counts (values lo hi bins)
  "BINS counts of VALUES over [LO, HI]; the last bin takes HI, values outside are not counted."
  (let ((counts (make-array bins :initial-element 0)))
    (dolist (value values (coerce counts 'list))
      (let ((value (%rat value)))
        (when (<= lo value hi)
          (incf (aref counts (min (1- bins) (floor (* (- value lo) bins) (- hi lo))))))))))

(defmethod %chart-plot ((kind (eql :histogram)) chart colors left right bottom top)
  (let* ((all-series (chart-series chart))
         (bins (chart-bins chart))
         ;; a series with a mark is drawn over the bins of the others
         (binned (remove-if #'series-mark all-series))
         (overlays (loop for series in all-series
                         when (series-mark series) append (%series-items series)))
         (x-axis (%chart-axis (chart-x-axis chart) :linear
                              (if binned
                                  (loop for series in binned append (%series-items series))
                                  (mapcar #'car overlays))
                              left right :exact t))
         (lo (%chart-axis-d0 x-axis))
         (hi (%chart-axis-d1 x-axis))
         (counts (loop for series in binned
                       collect (%bin-counts (%series-items series) lo hi bins)))
         (y (chart-y-axis chart))
         (y-axis (%chart-axis y (axis-scale y)
                              (%y-values y (append (reduce #'append counts)
                                                   (loop for (x . value) in overlays
                                                         when (<= lo (%rat x) hi) collect value)))
                              bottom top))
         (bin (/ (- right left) bins))
         (share (/ bin (max 1 (length binned)))))
    (values x-axis y-axis
            (loop for series in all-series
                  for color in colors
                  for index = (position series binned)
                  collect (if index
                              (loop for count in (nth index counts)
                                    for number from 0
                                    for start = (+ left (* number bin) (* index share))
                                    collect (%bar start (+ start share) count y-axis color))
                              (%point-operations series (series-mark series) x-axis y-axis
                                                 color))))))

;;; Title, legend, the whole

(defun %legend-shown-p (chart)
  (let ((legend (chart-legend chart)))
    (if (eq legend :auto)
        (or (eq :heatmap (chart-kind chart)) (and (rest (chart-series chart)) t))
        legend)))

(defun %legend-operations (look all-series colors left top)
  (loop with style = (%look-style look :text-s :fg)
        with x = left
        for series in all-series
        for color in colors
        for name = (series-name series)
        append (multiple-value-bind (width height) (%look-extent look name style)
                 (prog1 (list (draw-rect x (+ top (/ (- height 10) 2)) 10 10 color)
                              (draw-text name (+ x 14) top style))
                   (incf x (+ 14 width 16))))))

(defun %color-legend-operations (look chart left top)
  "The scale of a heat map in one row: its label, the low end, ten colours, the high end."
  (multiple-value-bind (color low high) (chart-color-scale chart)
    (let* ((style (%look-style look :text-s :fg))
           (axis (chart-color-axis chart))
           (text (%axis-labeller axis #'format-number))
           (x left))
      (flet ((label (string)
               (multiple-value-bind (width) (%look-extent look string style)
                 (prog1 (draw-text string x top style)
                   (incf x (+ width 6))))))
        (append (when (axis-label axis) (list (label (axis-label axis))))
                (list (label (funcall text low)))
                (loop for step below 10
                      collect (draw-rect x (+ top 4) 10 10
                                         (%hex-color
                                          (funcall color (+ low (* (/ step 9) (- high low))))))
                      do (incf x 10))
                (progn (incf x 6) (list (label (funcall text high)))))))))

(defun %category-room (look chart)
  "How much the y categories of CHART need at the left: those of a heat map all of it, those of
horizontal bars two fifths of the width at most. 0 for a chart without."
  (let ((categories (when (or (%horizontal-p chart) (eq :heatmap (chart-kind chart)))
                      (nth-value 1 (chart-categories chart)))))
    (if categories
        (let* ((style (%look-style look :text-s :muted))
               (most (loop for category in categories
                           maximize (values (%look-extent look category style)))))
          (+ (if (%horizontal-p chart) (min most (* 2/5 (chart-width chart))) most)
             (if (axis-label (chart-y-axis chart)) 33 17)))
        0)))

(defun %tick-room (look chart y-axis)
  "How much the values at the ticks of Y-AXIS need at the left of CHART, half the width at most."
  (if (or (eq :band (%chart-axis-scale y-axis)) (null (%chart-axis-ticks y-axis)))
      0
      (let ((style (%look-style look :text-s :muted)))
        (min (floor (chart-width chart) 2)
             (+ 9 (if (axis-label (chart-y-axis chart)) 25 0)
                (loop for (nil text) in (%chart-axis-ticks y-axis)
                      maximize (values (%look-extent look text style))))))))

;;; Values at the ends of bars (0.19.0)

(defun %bars-side-by-side (chart)
  "The number of bars that CHART has beside each other in a category."
  (if (eq :bar (chart-kind chart)) (length (chart-series chart)) 1))

(defun %value-label-rooms (look chart entries left right bottom top)
  "-> (values entries low high): what of ENTRIES (CHART-BAR-LABELS) is drawn, all or, where they
would lie on each other, none; and the room they need in the plot box beyond the low and the
high end of the value axis."
  (if (null entries)
      (values '() 0 0)
      (let* ((style (%look-style look :text-s :fg))
             (horizontal (%horizontal-p chart))
             (height (nth-value 1 (%look-extent look "0" style)))
             (across (if horizontal (- bottom top) (- right left)))
             (along (if horizontal (- right left) (- bottom top)))
             (band (/ across (multiple-value-bind (x y) (chart-categories chart) (length (or x y)))))
             (n (%bars-side-by-side chart))
             (pitch (if (= 1 n) band (/ (* 4/5 band) n)))
             (negative (remove-if-not #'minusp entries :key #'third))
             (positive (remove-if #'minusp entries :key #'third)))
        (flet ((widest (entries)
                 (reduce #'max entries
                         :key (lambda (entry) (values (%look-extent look (fourth entry) style)))
                         :initial-value 0)))
          (let ((high (if horizontal
                          ;; the margin of 16 at the right is for the labels too
                          (max 0 (- (widest positive) 10))
                          height))
                (low (cond ((null negative) 0) (horizontal (+ (widest negative) 6)) (t height))))
            (if (and (<= (if horizontal (* 2/3 height) (+ 2 (widest entries))) pitch)
                     (<= (+ low high) (/ along 2)))
                (values entries low high)
                (values '() 0 0)))))))

(defun %value-label-operations (look chart entries x-axis y-axis band)
  "The texts of ENTRIES at the ends of the bars of CHART, whose categories are BAND apart."
  (let* ((style (%look-style look :text-s :fg))
         (horizontal (%horizontal-p chart))
         (value-axis (if horizontal x-axis y-axis))
         (share (/ (* 4/5 band) (%bars-side-by-side chart)))
         (centres (make-hash-table :test #'equal)))
    (loop for (category nil centre) in (%chart-axis-ticks (if horizontal y-axis x-axis))
          do (setf (gethash category centres) centre))
    (loop for (index category value text) in entries
          for middle = (+ (gethash category centres) (* -2/5 band) (* share (+ (or index 0) 1/2)))
          for end = (%axis-position value-axis value)
          for low = (minusp value)
          collect (if horizontal
                      (%text-placed look text style (if low (- end 4) (+ end 4)) (if low 1 0) middle 1/2)
                      (%text-placed look text style middle 1/2 end (if low 0 1))))))

(defun %value-line-operations (look chart x-axis y-axis left right bottom top)
  "A line through the plot at each tick of the value axis of CHART."
  (if (%horizontal-p chart)
      (loop for (nil nil x) in (%chart-axis-ticks x-axis) collect (%rule-line look x top x bottom))
      (loop for (nil nil y) in (%chart-axis-ticks y-axis) collect (%rule-line look left y right y))))

(defun chart-draw-parts (chart &key (measurer (make-fixed-measurer)) (theme *default-theme*)
                                 (scheme :light))
  "CHART as draw lists, in parts: (:size (w h) :plot (x y w h) :value-lines ops :title ops
:x-axis ops :y-axis ops :series (ops ...) :value-labels ops :legend ops :x-ticks ticks :y-ticks
ticks), one draw list a series, a tick as (value label position). MEASURER places the text, THEME
and SCHEME give its font and the colours. Every coordinate is a rational. A series' own colour
must be #rrggbb: any other is INVALID-CHART with the field :SERIES. What is no chart, no
measurer, no theme or no scheme is a TYPE-ERROR.

No label of a tick is outside the picture: one of the x axis moves inwards, long ones of the y
axis push the plot to the right. A category of horizontal bars longer than two fifths of the width
is cut with an ellipsis; its tick has the whole name, for a tooltip."
  (check-type chart chart)
  (check-type measurer text-measurer)
  (check-type theme theme)
  (validate-chart chart)
  (let* ((look (%make-chart-look measurer theme scheme))
         (all-series (chart-series chart))
         (colors (%series-colors all-series scheme))
         (width (chart-width chart))
         (height (chart-height chart))
         (title (chart-title chart))
         (title-style (%look-style look :text :fg :weight (%look-value look :weight-bold)))
         (x-label (axis-label (chart-x-axis chart)))
         (y-label (axis-label (chart-y-axis chart)))
         (legendp (%legend-shown-p chart))
         (horizontal (%horizontal-p chart))
         (bar-labels (when (chart-value-labels chart) (chart-bar-labels chart)))
         ;; the title pushes the legend and the plot down
         (shift (if title (+ 8 (nth-value 1 (%look-extent look title title-style))) 0))
         (top (+ shift (if legendp 40 16)))
         (bottom (max (1+ top) (- height (if x-label 56 40)))))
    (labels ((plot (left)
               (let ((right (max (1+ left) (- width 16))))
                 (multiple-value-bind (entries low high)
                     (%value-label-rooms look chart bar-labels left right bottom top)
                   (multiple-value-bind (x-axis y-axis series)
                       (if horizontal
                           (%chart-plot (chart-kind chart) chart colors
                                        (+ left low) (- right high) bottom top)
                           (%chart-plot (chart-kind chart) chart colors
                                        left right (- bottom low) (+ top high)))
                     (let ((needed (%tick-room look chart y-axis)))
                       (if (< left needed)
                           (plot needed)
                           (parts left right entries x-axis y-axis series)))))))
             (parts (left right entries x-axis y-axis series)
               (list :size (list width height)
                     :plot (list left top (- right left) (- bottom top))
                     :value-lines (when (chart-value-lines chart)
                                    (%value-line-operations look chart x-axis y-axis
                                                            left right bottom top))
                     :title (when title
                              (list (%text-placed look title title-style (/ width 2) 1/2 8 0)))
                     :x-axis (%x-axis-operations look x-axis x-label left right bottom width height)
                     :y-axis (%y-axis-operations look y-axis y-label left bottom top)
                     :series series
                     :value-labels (when entries
                                     (%value-label-operations
                                      look chart entries x-axis y-axis
                                      (/ (if horizontal (- bottom top) (- right left))
                                         (length (%chart-axis-ticks (if horizontal y-axis x-axis))))))
                     :legend (when legendp
                               (if (eq :heatmap (chart-kind chart))
                                   (%color-legend-operations look chart left (+ shift 6))
                                   (%legend-operations look all-series colors left (+ shift 6))))
                     :x-ticks (%chart-axis-ticks x-axis)
                     :y-ticks (%chart-axis-ticks y-axis))))
      (plot (max (if y-label 72 56) (%category-room look chart))))))

(defun chart-draw-list (chart &key (measurer (make-fixed-measurer)) (theme *default-theme*)
                                (scheme :light))
  "The draw list of CHART: the lines at its values, its title, x axis, y axis, each series in
order, the values at the ends of its bars and the legend, the parts of CHART-DRAW-PARTS, which has
the arguments."
  (destructuring-bind (&key value-lines title x-axis y-axis series value-labels legend
                       &allow-other-keys)
      (chart-draw-parts chart :measurer measurer :theme theme :scheme scheme)
    (make-draw-list value-lines title x-axis y-axis series value-labels legend)))
