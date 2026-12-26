(in-package #:canvas-protocol)

;;; What a chart backend computes from the data of a :STACKED-BAR, :BOX or :HEATMAP chart
;;; (0.16.0, canvas-protocol#22). Every number is exact: a rational.

(defun chart-categories (chart)
  "-> (values x-categories y-categories) of a chart with categorical axes, in the order they
first appear; the second list is a heat map's, else NIL."
  (check-type chart chart)
  (flet ((distinct (names)
           (let ((seen (make-hash-table :test #'equal)))
             (loop for name in names
                   unless (shiftf (gethash name seen) t) collect name))))
    (let ((keys (loop for series in (chart-series chart)
                      append (map 'list #'car (series-points series)))))
      (ecase (chart-kind chart)
        ((:bar :stacked-bar :box) (values (distinct keys) '()))
        (:heatmap (values (distinct (mapcar #'car keys)) (distinct (mapcar #'cdr keys))))))))

(defun chart-stacks (chart)
  "One list a series of the :STACKED-BAR CHART: (category from to) a point. FROM is where the
bar stands, 0 or the end of the bar before it on the same side of 0."
  (check-type chart chart)
  (let ((above (make-hash-table :test #'equal))
        (below (make-hash-table :test #'equal)))
    (loop for series in (chart-series chart)
          collect (loop for (category . value) in (coerce (series-points series) 'list)
                        for ends = (if (minusp value) below above)
                        for from = (gethash category ends 0)
                        collect (list category from
                                      (setf (gethash category ends) (+ from (%rat value))))))))

(defun %quantile (sorted part)
  "The value at PART (0 to 1) of the way through the vector SORTED, between two by proportion."
  (multiple-value-bind (index rest) (floor (* part (1- (length sorted))))
    (let ((value (aref sorted index)))
      (if (zerop rest)
          value
          (+ value (* rest (- (aref sorted (1+ index)) value)))))))

(defun box-summary (samples)
  "What a box plot draws of SAMPLES, a non-empty sequence of reals: (:low :q1 :median :q3 :high
:outliers). Quartiles are interpolated (Hyndman and Fan's type 7, the default of R and NumPy).
LOW and HIGH, the ends of the whiskers, are the last samples within 1.5 times the box's height
of the box (Tukey); OUTLIERS are the samples beyond them, in ascending order."
  (when (zerop (length samples))
    (%canvas-error "a box needs at least one sample"))
  (let* ((sorted (sort (map 'vector #'%rat samples) #'<))
         (q1 (%quantile sorted 1/4))
         (q3 (%quantile sorted 3/4))
         (reach (* 3/2 (- q3 q1)))
         (inside (remove-if-not (lambda (value) (<= (- q1 reach) value (+ q3 reach))) sorted))
         ;; a quartile lies between two samples: the nearest one inside may be past it
         (low (reduce #'min inside :initial-value q1))
         (high (reduce #'max inside :initial-value q3)))
    (list :low low :q1 q1 :median (%quantile sorted 1/2) :q3 q3 :high high
          :outliers (coerce (remove-if (lambda (value) (<= low value high)) sorted) 'list))))

(defun %sequential-color (part)
  "#RRGGBB at PART (0 to 1) of *CHART-SEQUENTIAL-PALETTE*."
  (let ((stops *chart-sequential-palette*))
    (multiple-value-bind (index rest) (floor (* part (1- (length stops))))
      (let ((from (nth index stops))
            (to (or (nth (1+ index) stops) (nth index stops))))
        (format nil "#~{~2,'0X~}"
                (loop for start in '(1 3 5)
                      for a = (parse-integer from :start start :end (+ start 2) :radix 16)
                      for b = (parse-integer to :start start :end (+ start 2) :radix 16)
                      collect (round (+ a (* rest (- b a))))))))))

(defun chart-color-scale (chart)
  "-> (values function low high) of the :HEATMAP CHART. The function gives a value's colour,
\"#RRGGBB\". LOW and HIGH are the bounds of the CHART-COLOR-AXIS, else those of the data; a
value outside takes the end's colour."
  (check-type chart chart)
  (let* ((axis (chart-color-axis chart))
         (values (loop for series in (chart-series chart)
                       append (map 'list (lambda (point) (%rat (cdr point)))
                                   (series-points series))))
         (low (cond ((axis-min axis) (%rat (axis-min axis)))
                    (values (reduce #'min values))
                    (t 0)))
         (high (cond ((axis-max axis) (%rat (axis-max axis)))
                     (values (reduce #'max values))
                     (t 1))))
    (values (lambda (value)
              (%sequential-color (if (< low high)
                                     (/ (- (max low (min high (%rat value))) low) (- high low))
                                     1/2)))
            low (max low high))))
