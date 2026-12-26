(in-package #:canvas-protocol/tests)

;;; 0.16.0 (canvas-protocol#22): stacked bars, box plots, heat maps and subplots.
;;; What holds for every kind is in draw-chart-test, whose samples include these.

(defun %invalid-field (function)
  (handler-case (progn (funcall function) nil)
    (invalid-chart (c) (invalid-chart-field c))))

(deftest-parametrize new-kinds-refusals
    ((what field function)
     ("a mark on a stack" :series
                          (lambda () (make-chart :stacked-bar
                                                 :series (list (make-series "a" '(("x" . 1)) :mark :line)))))
     ("a log stack" :y-axis (lambda () (make-chart :stacked-bar :series (%stack-series)
                                                                :y-axis (make-axis :scale :log))))
     ("a box of a number" :series (lambda () (make-chart :box :series (list (make-series "a" '(("x" . 1)))))))
     ("a box of nothing" :series (lambda () (make-chart :box :series (list (make-series "a" '(("x")))))))
     ("a box of text" :series (lambda () (make-chart :box :series (list (make-series "a" '(("x" . "ab")))))))
     ("a log box with a 0" :y-axis (lambda () (make-chart :box :series (list (make-series "a" '(("x" 0 1))))
                                                               :y-axis (make-axis :scale :log))))
     ("a cell with one name" :series (lambda () (make-chart :heatmap :series (list (make-series "a" '(("x" . 1)))))))
     ("two heat maps" :series (lambda () (make-chart :heatmap
                                                     :series (list (%heat-series) (make-series "i" '())))))
     ("no colour axis" :color-axis (lambda () (make-chart :heatmap :series (list (%heat-series)) :color-axis 1)))
     ("a log colour axis" :color-axis (lambda () (make-chart :heatmap :series (list (%heat-series))
                                                                      :color-axis (make-axis :scale :log)))))
  (ok (eq field (%invalid-field function)) what))

(deftest stacks
  (let ((chart (%small-chart :stacked-bar (%stack-series))))
    (ok (equal '((("x" 0 2) ("y" 0 4)) (("x" 2 5) ("y" 0 -1))) (chart-stacks chart))
        "a negative value goes below 0")
    (destructuring-bind ((a . rest-a) (b . rest-b)) (getf (chart-draw-parts chart) :series)
      (declare (ignore rest-a rest-b))
      (destructuring-bind (ax ay aw ah) (subseq a 1 5)
        (destructuring-bind (bx by bw bh) (subseq b 1 5)
          (ok (and (= ax bx) (= aw bw)) "one bar a category")
          (ok (= ay (+ by bh)) "b stands on a")
          (ok (= (/ ah 2) (/ bh 3)) "heights as the values")))))
  (ok (equal '((("x" 0 1) ("x" 1 3)))
             (chart-stacks (make-chart :stacked-bar
                                       :series (list (make-series "a" '(("x" . 1) ("x" . 2)))))))
      "a category twice in one series"))

(deftest-parametrize box-summaries
    ;; matplotlib 3's cbook.boxplot_stats of the same samples
    ((samples low q1 median q3 high outliers)
     ('(1 2 3 4 20) 1 2 3 4 4 '(20))
     ('(2 4) 2 5/2 3 7/2 4 '())
     ('(7) 7 7 7 7 7 '())
     ('(1 1 1 1 9) 1 1 1 1 1 '(9))
     ('(0 10 11 12 13 14 40 -30) 0 15/2 23/2 53/4 14 '(-30 40))
     ('#(10 9 8 7 6 5 4 3 2 1) 1 13/4 11/2 31/4 10 '())
     ('(0 0 0 100 101) 0 0 0 100 101 '()))
  (ok (equal (list :low low :q1 q1 :median median :q3 q3 :high high :outliers outliers)
             (box-summary samples))))

(deftest box-summary-refusal
  (ok (signals (box-summary '()) 'canvas-error)))

(deftest box-marks
  (let* ((parts (chart-draw-parts
                 (%small-chart :box (list (make-series "a" '(("x" 1 2 3 4 20)))))))
         (y (lambda (value) (third (assoc value (getf parts :y-ticks)))))
         (marks (first (getf parts :series))))
    (ok (equal '(:line :line :line :line :rect :rect :line :oval) (mapcar #'first marks))
        "whisker, cap, whisker, cap, box, its edge, median, one outlier")
    (destructuring-bind (x top width height) (subseq (fifth marks) 1 5)
      (declare (ignore x width))
      (ok (= height (* 2/5 (- (funcall y 0) (funcall y 5)))) "the box is from 2 to 4")
      (ok (= (third (seventh marks)) (+ top (/ height 2))) "the median 3 is its middle"))
    (destructuring-bind (x top width height) (subseq (eighth marks) 1 5)
      (declare (ignore x width))
      (ok (= (funcall y 20) (+ top (/ height 2)))))))

(deftest heat-map
  (let ((chart (%small-chart :heatmap (list (%heat-series)))))
    (ok (equal '(("a" "b") ("p" "a long name")) (multiple-value-list (chart-categories chart))))
    (multiple-value-bind (color low high) (chart-color-scale chart)
      (ok (equal '(0 1) (list low high)))
      (ok (equal *chart-sequential-palette* (mapcar color '(0 1/4 1/2 3/4 1))))
      (ok (equal "#402A70" (funcall color 1/8)) "halfway between two stops")
      (ok (equal '("#440154" "#FDE725") (mapcar color '(-5 5.0))) "beyond an end"))
    (let* ((parts (chart-draw-parts chart))
           (cells (first (getf parts :series))))
      (destructuring-bind (left top width height) (getf parts :plot)
        (ok (equal (list left top (/ width 2) (/ height 2)) (subseq (first cells) 1 5))
            "the first y category is at the top")
        (ok (= left (+ 17 (* 6 11))) "room for the longest name"))
      (ok (= 3 (length cells)) "a cell without a value is not drawn")
      (ok (= 10 (count :rect (getf parts :legend) :key #'first)) "the colour scale")))
  (let ((chart (%small-chart :heatmap (list (%heat-series))
                             :color-axis (make-axis :label "share" :min -1 :format "~,1F")
                             :legend t)))
    (ok (equal '(-1 1) (rest (multiple-value-list (chart-color-scale chart)))))
    (ok (equal '("share" "-1.0" "1.0")
               (loop for operation in (getf (chart-draw-parts chart) :legend)
                     when (eq :text (first operation)) collect (second operation)))))
  (ok (chart-draw-list (%small-chart :heatmap (list (make-series "none" '())))) "no cells")
  (ok (equal "#21918C" (funcall (chart-color-scale
                                 (%small-chart :heatmap (list (make-series "one" '((("a" . "b") . 3))))))
                                3))
      "one value: the middle"))

(defun %bounds (axis) (list (axis-min axis) (axis-max axis)))

(deftest chart-grids
  (let* ((a (%line-chart))
         (b (%small-chart :scatter (list (make-series "p" '((1 . 5) (4 . 40))))))
         (c (%small-chart :bar (list (make-series "b" '(("x" . -7))))))
         (grid (make-chart-grid (list a b c) :title "All" :share-y t)))
    (ok (chart-grid-p grid))
    (ok (= 2 (chart-grid-columns grid)))
    (ok (equal "All" (chart-grid-title grid)))
    (let ((bounds (mapcar (lambda (chart) (%bounds (chart-y-axis chart))) (chart-grid-charts grid))))
      (ok (every #'equal bounds (rest bounds)) "one domain")
      (ok (<= (first (first bounds)) -7 40 (second (first bounds)))))
    (ok (equal '(nil nil) (%bounds (chart-x-axis (first (chart-grid-charts grid))))) "x is not shared")
    (ok (equal '(nil nil) (%bounds (chart-y-axis a))) "the given chart is not changed")
    (multiple-value-bind (draw-list width height) (chart-grid-draw-list grid)
      (ok (equal draw-list (validate-draw-list draw-list)))
      (ok (= 640 width))
      (ok (< 400 height 440) "two rows and the title")
      (ok (equal (list '(:translate 0 0) '(:translate 320 0) '(:translate 0 200))
                 (loop for (kind x y) in draw-list
                       when (and (eq kind :translate)) collect (list kind x (- y (- height 400)))))
          "where each chart is"))
    (ok (eq :share-x (%invalid-field (lambda () (make-chart-grid (list a c) :share-x t))))
        "categories have no domain"))
  (ok (eq :share-y (%invalid-field
                    (lambda ()
                      (make-chart-grid (list (%line-chart)
                                             (%small-chart :scatter (list (make-series "p" '((1 . 5))))
                                                           :y-axis (make-axis :scale :log)))
                                       :share-y t)))))
  (dolist (bad (list '() (list 1) (%line-chart)))
    (ok (eq :charts (%invalid-field (lambda () (make-chart-grid bad))))))
  (ok (eq :columns (%invalid-field (lambda () (make-chart-grid (list (%line-chart)) :columns 0))))))

(deftest shared-histogram-bins
  (let* ((grid (make-chart-grid
                (list (%small-chart :histogram (list (make-series "a" '(0 1 2))) :bins 4)
                      (%small-chart :histogram (list (make-series "b" '(5 6 8 8))) :bins 4))
                :share-x t :share-y t)))
    (ok (equal '((0 8) (0 8))
               (mapcar (lambda (chart) (%bounds (chart-x-axis chart))) (chart-grid-charts grid))))
    (ok (equal '((2 1 0 0) (0 0 1 3))
               (loop for chart in (chart-grid-charts grid)
                     for parts = (chart-draw-parts chart)
                     for unit = (- (third (assoc 0 (getf parts :y-ticks)))
                                   (third (assoc 1 (getf parts :y-ticks))))
                     collect (loop for bar in (first (getf parts :series))
                                   collect (/ (fifth bar) unit)))))))

(deftest render-chart-grid
  (let* ((grid (make-chart-grid (list (%line-chart :title "one") (%line-chart :title "two"))
                                :title "Both"))
         (*chart-backend* nil)
         (html (to-html (handler-bind ((chart-backend-missing
                                         (lambda (c)
                                           (invoke-restart (find-restart 'use-placeholder c)))))
                          (render grid)))))
    (ok (contains "<figure data-chart=\"grid\">" html))
    (ok (contains "<figcaption>one</figcaption>" html))
    (ok (contains "<figcaption>two</figcaption>" html))
    (ok (contains "<figcaption>Both</figcaption></figure>" html))))
