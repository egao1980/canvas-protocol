(in-package #:canvas-protocol)

;;; Subplots (0.16.0, canvas-protocol#22).
;;;
;;; MAKE-CHART-GRID charts &key columns title share-x share-y -> a CHART-GRID, the charts in
;;; rows of COLUMNS (default: the least number that makes the grid at least as wide as high).
;;; A chart keeps its own size, title and legend.
;;; SHARE-X / SHARE-Y T: that axis has one domain in every chart, the least that holds each
;;; chart's own. CHART-GRID-CHARTS are then charts whose axis has it as MIN and MAX, so any
;;; backend draws them alike. Histograms with a shared x axis have the same bins.
;;; INVALID-CHART: :charts (not a non-empty list of charts), :columns (not a positive
;;; integer), :share-x / :share-y (categorical axes, or axes of different scales).
;;;
;;; RENDER of a grid -> <figure data-chart="grid"> with a GRID of what RENDER gives for each
;;; chart, and the title as its caption. CHART-GRID-DRAW-LIST -> one draw list.

(defclass chart-grid ()
  ((charts :initarg :charts :reader chart-grid-charts)
   (columns :initarg :columns :reader chart-grid-columns)
   (title :initarg :title :initform nil :reader chart-grid-title))
  (:documentation "Charts in rows and columns. See MAKE-CHART-GRID."))

(defun chart-grid-p (object)
  (typep object 'chart-grid))

(defun %with-bounds (axis low high)
  "A copy of the model's AXIS from LOW to HIGH."
  (make-axis :label (axis-label axis) :scale (axis-scale axis) :min low :max high
             :ticks (axis-ticks axis) :format (axis-format axis)))

(defun %chart-with-axes (chart x-axis y-axis)
  (make-chart (chart-kind chart) :series (chart-series chart) :x-axis x-axis :y-axis y-axis
                                 :title (chart-title chart)
                                 :description (chart-description chart)
                                 :legend (chart-legend chart) :width (chart-width chart)
                                 :height (chart-height chart) :bins (chart-bins chart)
                                 :color-axis (chart-color-axis chart)
                                 :orientation (chart-orientation chart)
                                 :value-labels (chart-value-labels chart)
                                 :value-lines (chart-value-lines chart)))

(defun %plotted-axis (chart field)
  "The %CHART-AXIS that CHART has for FIELD, :X-AXIS or :Y-AXIS; its positions mean nothing."
  (multiple-value-bind (x-axis y-axis)
      (%chart-plot (chart-kind chart) chart
                   (mapcar (constantly (make-draw-color 0 0 0)) (chart-series chart))
                   0 1 1 0)
    (if (eq field :x-axis) x-axis y-axis)))

(defun %share-axis (charts option field)
  "CHARTS with one domain for the axis FIELD; OPTION names the argument in a condition."
  (let* ((axes (loop for chart in charts collect (%plotted-axis chart field)))
         (scales (remove-duplicates (mapcar #'%chart-axis-scale axes))))
    (cond ((member :band scales)
           (%invalid option "a categorical axis has no domain to share"))
          ((rest scales)
           (%invalid option "the axes have different scales: ~{~S~^, ~}" scales)))
    (let ((low (reduce #'min axes :key #'%chart-axis-d0))
          (high (reduce #'max axes :key #'%chart-axis-d1)))
      (loop for chart in charts
            for x = (chart-x-axis chart)
            for y = (chart-y-axis chart)
            collect (if (eq field :x-axis)
                        (%chart-with-axes chart (%with-bounds x low high) y)
                        (%chart-with-axes chart x (%with-bounds y low high)))))))

(defun make-chart-grid (charts &key columns title share-x share-y)
  "CHARTS as subplots, in rows of COLUMNS. See the file header."
  (unless (and (consp charts) (%proper-list-p charts) (every #'chart-p charts))
    (%invalid :charts "a grid needs a non-empty list of charts"))
  (unless (typep columns '(or null (integer 1)))
    (%invalid :columns "columns must be a positive integer: ~S" columns))
  ;; x first: the counts of a histogram depend on it
  (let* ((charts (if share-x (%share-axis charts :share-x :x-axis) (copy-list charts)))
         (charts (if share-y (%share-axis charts :share-y :y-axis) charts)))
    (make-instance 'chart-grid :charts charts :title title
                               :columns (or columns (values (ceiling (sqrt (length charts))))))))

(defmethod render ((grid chart-grid))
  (el :figure '(:data-chart "grid")
      (grid (chart-grid-charts grid) :columns (chart-grid-columns grid))
      (when (chart-grid-title grid)
        (el :figcaption nil (chart-grid-title grid)))))

(defun chart-grid-draw-list (grid &key (measurer (make-fixed-measurer)) (theme *default-theme*)
                                    (scheme :light))
  "-> (values draw-list width height): the charts of GRID as one draw list (CHART-DRAW-LIST, which
has the arguments), under the title when there is one. A column is as wide as its widest chart, a
row as high as its highest."
  (check-type grid chart-grid)
  (check-type measurer text-measurer)
  (check-type theme theme)
  (let* ((columns (chart-grid-columns grid))
         (rows (loop for rest = (chart-grid-charts grid) then (nthcdr columns rest)
                     while rest
                     collect (loop for chart in rest repeat columns collect chart)))
         (widths (loop for column below (length (first rows))
                       collect (loop for row in rows
                                     for chart = (nth column row)
                                     when chart maximize (chart-width chart))))
         (width (reduce #'+ widths))
         (look (%make-chart-look measurer theme scheme))
         (style (%look-style look :text :fg :weight (%look-value look :weight-bold)))
         (title (chart-grid-title grid))
         (y (if title (+ 16 (nth-value 1 (%look-extent look title style))) 0))
         (operations (when title (list (%text-placed look title style (/ width 2) 1/2 8 0)))))
    (dolist (row rows)
      (loop for chart in row
            for x = 0 then (+ x column-width)
            for column-width in widths
            do (push (list (draw-save) (draw-translate x y)
                           (chart-draw-list chart :measurer measurer :theme theme :scheme scheme)
                           (draw-restore))
                     operations))
      (incf y (reduce #'max row :key #'chart-height)))
    (values (make-draw-list (reverse operations)) width y)))
