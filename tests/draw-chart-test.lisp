(in-package #:canvas-protocol/tests)

;;; 0.12.0 (canvas-protocol#40): a chart as a draw list. Structural tests: what
;;; is drawn, where, in which colour. No golden picture and no backend.
;;; With the fixed measurer a label of n characters at size 12 is 6n by 18.

(defun %small-chart (kind series &rest keys)
  (apply #'make-chart kind :series series :width 320 :height 200 keys))

(defun %line-chart (&rest keys)
  (apply #'%small-chart :line (list (make-series "a" '((0 . 0) (1 . 2) (2 . 4)))) keys))

(defun %stack-series ()
  (list (make-series "a" '(("x" . 2) ("y" . 4))) (make-series "b" '(("x" . 3) ("y" . -1)))))

(defun %heat-series ()
  (make-series "h" '((("a" . "p") . 0) (("b" . "p") . 1/2) (("a" . "a long name") . 1))))

(defun %sample-charts ()
  "name -> chart, one of every kind, mark and scale."
  (list
   (cons :line (%line-chart))
   (cons :line-titled (%line-chart :title "Growth" :x-axis (make-axis :label "day")
                                   :y-axis (make-axis :label "size") :legend t))
   (cons :marks (%small-chart :line (list (make-series "s" '((0 . 1) (1 . 3) (2 . 2)) :mark :step)
                                          (make-series "a" '((0 . 2) (1 . 1) (2 . 3)) :mark :area)
                                          (make-series "p" '((0 . 3) (2 . 0)) :mark :scatter))))
   (cons :scatter (%small-chart :scatter (list (make-series "p" '((1 . 5) (2 . -3) (4 . 8))))))
   (cons :bar (%small-chart :bar (list (make-series "a" '(("x" . 2) ("y" . 4)))
                                       (make-series "b" '(("y" . -1) ("z" . 3))))))
   (cons :histogram (%small-chart :histogram (list (make-series "h" '(1 2 2 3 3 3 4))
                                                   (make-series "d" '((1 . 1) (4 . 2)) :mark :line))
                                  :bins 3))
   (cons :stacked-bar (%small-chart :stacked-bar (%stack-series)))
   (cons :box (%small-chart :box (list (make-series "a" '(("x" 1 2 3 4 20) ("y" 5)))
                                       (make-series "b" '(("y" . #(2 4)))))))
   (cons :heatmap (%small-chart :heatmap (list (%heat-series))))
   (cons :log (%small-chart :line (list (make-series "a" '((1 . 1) (10 . 10) (1000 . 100))))
                            :x-axis (make-axis :scale :log) :y-axis (make-axis :scale :log)))
   (cons :time (%small-chart :line (list (make-series "a" (list (cons (encode-universal-time 0 0 0 1 1 2026 0) 1)
                                                                (cons (encode-universal-time 0 0 0 1 3 2026 0) 2))))
                             :x-axis (make-axis :scale :time)))))

(defun %numbers (tree)
  (cond ((numberp tree) (list tree))
        ((consp tree) (append (%numbers (car tree)) (%numbers (cdr tree))))))

(defun %inside-rect-p (bounds rect &optional (slack 0))
  (destructuring-bind (x y w h) bounds
    (destructuring-bind (rx ry rw rh) rect
      (and (>= x (- rx slack)) (>= y (- ry slack))
           (<= (+ x w) (+ rx rw slack)) (<= (+ y h) (+ ry rh slack))))))

(defun %fill (r g b &optional (a 1)) `(:fill (:rgba ,r ,g ,b ,a) :blur 0))

(defparameter *orange* '(:rgba 230 159 0 1) "The first colour of *CHART-PALETTE*.")
(defparameter *sky* '(:rgba 86 180 233 1) "The second.")

(deftest chart-draw-list-is-a-draw-list
  (loop for (name . chart) in (%sample-charts)
        do (let ((draw-list (chart-draw-list chart))
                 (parts (chart-draw-parts chart)))
             (ok (and (consp draw-list) (equal draw-list (validate-draw-list draw-list)))
                 (format nil "~(~A~): a valid draw list" name))
             (ok (equal draw-list (chart-draw-list chart))
                 (format nil "~(~A~): the same chart gives an EQUAL list" name))
             (ok (equal draw-list
                        (append (getf parts :title) (getf parts :x-axis) (getf parts :y-axis)
                                (reduce #'append (getf parts :series)) (getf parts :legend)))
                 (format nil "~(~A~): title, x axis, y axis, each series, legend" name))
             (ok (every #'rationalp (%numbers (remove :text draw-list :key #'first)))
                 (format nil "~(~A~): every coordinate is a rational" name))
             (ok (= (length (chart-series chart)) (length (getf parts :series)))
                 (format nil "~(~A~): one draw list a series" name)))))

(deftest chart-marks-stay-in-the-plot
  (loop for (name . chart) in (%sample-charts)
        do (let* ((parts (chart-draw-parts chart))
                  (plot (getf parts :plot))
                  (size (getf parts :size)))
             (ok (%inside-rect-p plot (list 0 0 (first size) (second size)))
                 (format nil "~(~A~): the plot is inside the chart" name))
             (ok (every (lambda (op) (%inside-rect-p (draw-operation-bounds op) plot 4))
                        (reduce #'append (getf parts :series)))
                 (format nil "~(~A~): every mark is inside the plot, markers by their radius" name))
             (ok (every (lambda (tick) (<= (first plot) (third tick) (+ (first plot) (third plot))))
                        (getf parts :x-ticks))
                 (format nil "~(~A~): x ticks along the plot" name))
             (ok (every (lambda (tick) (<= (second plot) (third tick) (+ (second plot) (fourth plot))))
                        (getf parts :y-ticks))
                 (format nil "~(~A~): y ticks along the plot" name)))))

(deftest-parametrize chart-layout
    ((keys plot)
     ('() '(56 16 248 144))
     ((list :y-axis (make-axis :label "size")) '(72 16 232 144))
     ((list :x-axis (make-axis :label "day")) '(56 16 248 128))
     ('(:legend t) '(56 40 248 120))
     ;; a title of size 13 is 39/2 high; it sits 8 below the top
     ('(:title "Growth") '(56 87/2 248 233/2))
     ('(:title "Growth" :legend t) '(56 135/2 248 185/2)))
  (let ((parts (chart-draw-parts (apply #'%line-chart keys))))
    (ok (equal plot (getf parts :plot)))
    (ok (equal '(320 200) (getf parts :size)))))

(deftest chart-title
  (ok (null (getf (chart-draw-parts (%line-chart)) :title)))
  (let ((op (first (getf (chart-draw-parts (%line-chart :title "Growth")) :title))))
    (ok (equal '(:text "Growth" 281/2 8) (subseq op 0 4)) "centred on the width, 8 below the top")
    (ok (equal (make-text-style :families '("system-ui" "-apple-system" "Segoe UI" "Roboto"
                                            "Helvetica Neue" "sans-serif")
                                :size 13 :weight 600 :color (make-draw-color 24 24 27))
               (fifth op))
        "the theme's :font, :text, :weight-bold and :fg")))

(deftest chart-ticks
  (let ((parts (chart-draw-parts (%line-chart))))
    (ok (equal '((0 "0.0" 56) (1/2 "0.5" 118) (1 "1.0" 180) (3/2 "1.5" 242) (2 "2.0" 304))
               (getf parts :x-ticks))
        "(value label position)")
    (ok (equal '((0 "0" 160) (1 "1" 124) (2 "2" 88) (3 "3" 52) (4 "4" 16)) (getf parts :y-ticks)))
    (ok (equal (multiple-value-bind (ticks lo hi step) (nice-ticks 0 2)
                 (declare (ignore lo hi))
                 (mapcar (lambda (v) (format-tick v step)) ticks))
               (mapcar #'second (getf parts :x-ticks)))
        "labels are FORMAT-TICK of NICE-TICKS"))
  (ok (equal '(("x" "x" 292/3) ("y" "y" 180) ("z" "z" 788/3))
             (getf (chart-draw-parts (cdr (assoc :bar (%sample-charts)))) :x-ticks))
      "a bar chart: one tick a category, at the middle of its band")
  (ok (equal '((1 "1" 56) (10 "10" 416/3) (100 "100" 664/3) (1000 "1000" 304))
             (getf (chart-draw-parts (cdr (assoc :log (%sample-charts)))) :x-ticks))
      "a log axis: decades, evenly spaced")
  (ok (equal '((1 "one" 124) (3 "three" 52))
             (getf (chart-draw-parts
                    (%line-chart :y-axis (make-axis :ticks '(3 1) :format (lambda (v) (if (= v 1) "one" "three")))))
                   :y-ticks))
      "explicit ticks and an axis format"))

(deftest chart-axes
  (let* ((parts (chart-draw-parts (%line-chart)))
         (rule '(:stroke (:rgba 227 227 231 1) :width 1 :cap :butt :join :miter :miter-limit 4
                 :dashes nil :dash-offset 0 :blur 0))
         (x-axis (getf parts :x-axis))
         (y-axis (getf parts :y-axis)))
    (ok (equal `(:line 56 160 304 160 ,rule) (first x-axis)) "the axis line, in the theme's :line")
    (ok (equal `(:line 56 160 56 16 ,rule) (first y-axis)))
    (ok (= 11 (length x-axis)) "the line, then a mark and a label a tick")
    (ok (equal `(:line 118 160 118 166 ,rule) (fourth x-axis)) "a tick mark is 6 long")
    (ok (equal '(:text "0.5" 109 168) (subseq (fifth x-axis) 0 4))
        "the label is centred under its tick, 8 below the axis")
    (ok (equal (make-text-style :families '("system-ui" "-apple-system" "Segoe UI" "Roboto"
                                            "Helvetica Neue" "sans-serif")
                                :size 12 :color (make-draw-color 107 107 118))
               (fifth (fifth x-axis)))
        "tick labels: the theme's :text-s and :muted")
    (ok (equal `(:line 50 124 56 124 ,rule) (fourth y-axis)))
    (ok (equal '(:text "1" 41 115) (subseq (fifth y-axis) 0 4))
        "the label ends 9 left of the axis, centred on its tick"))
  (let ((wide (chart-draw-parts (%line-chart) :measurer (make-fixed-measurer :advance 1))))
    (ok (equal '(:text "0.5" 100 168) (subseq (fifth (getf wide :x-axis)) 0 4))
        "labels are placed with the measurer given"))
  (let* ((parts (chart-draw-parts (%line-chart :x-axis (make-axis :label "day")
                                               :y-axis (make-axis :label "size"))))
         (x-label (car (last (getf parts :x-axis))))
         (y-label (last (getf parts :y-axis) 5)))
    (ok (equal '(:text "day" 179 178) (subseq x-label 0 4))
        "the x label: centred under the plot, 4 above the bottom")
    (ok (equal (make-draw-color 24 24 27) (getf (fifth x-label) :color)) "in :fg")
    (ok (equal '((:save) (:translate 16 80) (:rotate -90) (:text "size" -12 -9) (:restore))
               (mapcar (lambda (op) (if (eq (first op) :text) (subseq op 0 4) op)) y-label))
        "the y label: turned a quarter, centred on (16, the middle of the plot)")))

(deftest chart-line-marks
  (let* ((stroke `(:stroke ,*orange* :width 2 :cap :round :join :round :miter-limit 4 :dashes nil
                   :dash-offset 0 :blur 0))
         (line `(:path ((:move 56 160) (:line 180 88) (:line 304 16)) :nonzero ,stroke)))
    (ok (equal (list (list line
                           `(:oval 53 157 6 6 ,(%fill 230 159 0))
                           `(:oval 177 85 6 6 ,(%fill 230 159 0))
                           `(:oval 301 13 6 6 ,(%fill 230 159 0))))
               (getf (chart-draw-parts (%line-chart)) :series))
        "a line of width 2 through the points, then a marker of radius 3 a point")
    (ok (equal (list (list line))
               (getf (chart-draw-parts
                      (%small-chart :line (list (make-series "a" '((0 . 0) (1 . 2) (2 . 4))
                                                             :markers nil))))
                     :series))
        "no markers")
    (ok (equal (list (list `(:oval 177 85 6 6 ,(%fill 230 159 0))))
               (getf (chart-draw-parts
                      (%small-chart :line (list (make-series "a" '((1 . 2)) :markers nil))
                                    :x-axis (make-axis :min 0 :max 2)
                                    :y-axis (make-axis :min 0 :max 4)))
                     :series))
        "one point has no line: its marker is drawn whatever MARKERS says"))
  (let ((series (getf (chart-draw-parts (cdr (assoc :marks (%sample-charts)))) :series)))
    ;; three series, so a legend: the plot is 120 high from 40.
    ;; x 0 1 2 -> 56 180 304; y 0 1 2 3 -> 160 120 80 40
    (ok (equal '((:move 56 120) (:line 180 120) (:line 180 40) (:line 304 40) (:line 304 80))
               (second (first (first series))))
        "a step holds each value until the next x")
    (ok (equal `(:path ((:move 56 160) (:line 56 80) (:line 180 120) (:line 304 40) (:line 304 160)
                        (:close))
                 :nonzero ,(%fill 86 180 233 1/4))
               (first (second series)))
        "an area: closed down to the base, a quarter of the colour")
    (ok (equal '((:move 56 80) (:line 180 120) (:line 304 40)) (second (second (second series))))
        "then its line")
    (ok (equal `((:oval 52 36 8 8 ,(%fill 0 158 115)) (:oval 300 156 8 8 ,(%fill 0 158 115)))
               (third series))
        "scatter: a dot of radius 4 a point")))

(deftest chart-bar-marks
  (let ((series (getf (chart-draw-parts
                       (%small-chart :bar (list (make-series "a" '(("x" . 2) ("y" . 4))))))
                      :series)))
    (ok (equal (list (list `(:rect 342/5 88 496/5 72 ,(%fill 230 159 0))
                           `(:rect 962/5 16 496/5 144 ,(%fill 230 159 0))))
               series)
        "a band a category, the bar inset a tenth of the band on each side; nothing is rounded")
    (ok (= 2 (/ (fifth (second (first series))) (fifth (first (first series)))))
        "heights are in the exact ratio of the values"))
  (let ((series (getf (chart-draw-parts (cdr (assoc :bar (%sample-charts)))) :series)))
    ;; two series, so a legend: the plot is 120 high from 40. Three bands of 248/3;
    ;; the y domain is -1 .. 4, zero at 136
    (ok (equal '(964/15 88 496/15 48) (subseq (first (first series)) 1 5))
        "two series share the inner four fifths of a band")
    (ok (equal '(180 136 496/15 24) (subseq (first (second series)) 1 5))
        "a negative bar hangs from zero")
    (ok (equal (%fill 86 180 233) (sixth (first (second series)))))))

(deftest chart-histogram-marks
  (let ((series (getf (chart-draw-parts
                       (%small-chart :histogram (list (make-series "h" '(1 2 2 3 3 3 4))) :bins 3))
                      :series)))
    (ok (equal (list (list `(:rect 56 124 248/3 36 ,(%fill 230 159 0))
                           `(:rect 416/3 88 248/3 72 ,(%fill 230 159 0))
                           `(:rect 664/3 16 248/3 144 ,(%fill 230 159 0))))
               series)
        "three bins over [1, 4] with 1, 2 and 4 values: the last bin takes its upper edge"))
  (let ((series (getf (chart-draw-parts (cdr (assoc :histogram (%sample-charts)))) :series)))
    (ok (= 3 (length (first series))))
    (ok (equal '((:move 56 130) (:line 304 100)) (second (first (second series))))
        "a series with a mark is drawn over the bins on the same axes")))

(deftest chart-legend
  (ok (null (getf (chart-draw-parts (%line-chart)) :legend)) "one series: no legend")
  (let ((legend (getf (chart-draw-parts (%line-chart :legend t)) :legend)))
    (ok (equal `(:rect 56 10 10 10 ,(%fill 230 159 0)) (first legend))
        "a swatch of 10 in the series' colour, centred on its name's line")
    (ok (equal '(:text "a" 70 6) (subseq (second legend) 0 4)) "the name 4 right of the swatch")
    (ok (equal (make-draw-color 24 24 27) (getf (fifth (second legend)) :color))))
  (let ((legend (getf (chart-draw-parts
                       (%small-chart :line (list (make-series "first" '((0 . 0) (1 . 1)))
                                                 (make-series "b" '((0 . 1) (1 . 0))))))
                      :legend)))
    (ok (equal '((:rect 56 10 10 10) (:text "first" 70 6) (:rect 116 10 10 10) (:text "b" 130 6))
               (mapcar (lambda (op) (subseq op 0 (if (eq (first op) :text) 4 5))) legend))
        "two series: shown; the next entry starts 16 after the name")
    (ok (equal (%fill 86 180 233) (sixth (third legend)))))
  (ok (null (getf (chart-draw-parts
                   (%small-chart :line (list (make-series "a" '((0 . 0) (1 . 1)))
                                             (make-series "b" '((0 . 1) (1 . 0))))
                                 :legend nil))
                  :legend))
      "switched off")
  (let ((legend (getf (chart-draw-parts (%line-chart :legend t :title "Growth")) :legend)))
    (ok (equal '(:text "a" 70 67/2) (subseq (second legend) 0 4)) "under the title")))

(deftest chart-colors
  (flet ((colors (&rest keys)
           (mapcar (lambda (series) (second (car (last (first series)))))
                   (getf (apply #'chart-draw-parts
                                (%small-chart :scatter
                                              (loop for i below 9
                                                    collect (make-series (format nil "s~D" i)
                                                                         '((0 . 0))
                                                                         :color (and (= i 1)
                                                                                     "#336699"))))
                                keys)
                         :series))))
    (ok (equal '((:rgba 230 159 0 1) (:rgba 51 102 153 1) (:rgba 0 158 115 1) (:rgba 240 228 66 1)
                 (:rgba 0 114 178 1) (:rgba 213 94 0 1) (:rgba 204 121 167 1) (:rgba 0 0 0 1)
                 (:rgba 230 159 0 1))
               (colors))
        "*CHART-PALETTE* in series order, a series' own colour first, round again after eight")
    (ok (equal '(:rgba 230 237 243 1) (eighth (colors :scheme :dark)))
        "dark: the black of the palette becomes #E6EDF3")
    (ok (equal '(:rgba 230 159 0 1) (first (colors :scheme :dark)))))
  (let ((dark (chart-draw-parts (%line-chart :title "Growth") :scheme :dark)))
    (ok (equal (make-draw-color 237 237 240) (getf (fifth (first (getf dark :title))) :color))
        "dark: text in the theme's dark :fg"))
  (ok (eq :series
          (handler-case
              (chart-draw-list (%small-chart :line (list (make-series "a" '((0 . 0) (1 . 1))
                                                                      :color "red"))))
            (invalid-chart (c) (invalid-chart-field c))))
      "a draw colour is numbers: a CSS colour name is refused"))
