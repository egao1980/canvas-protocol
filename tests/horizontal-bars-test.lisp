(in-package #:canvas-protocol/tests)

;;; 0.19.0 (canvas-protocol#80): horizontal bars, values at the ends of bars, lines at the
;;; ticks of the value axis; and no label outside the picture.

(defun %ranking (&rest keys)
  (apply #'make-chart :bar :orientation :horizontal
         :series (list (make-series "done" '(("core-readability" . 67) ("wasm-3" . 38) ("x" . 0))))
         keys))

(defun %stacked-ranking (&rest keys)
  (apply #'make-chart :stacked-bar :orientation :horizontal
         :series (list (make-series "done" '(("a" . 3) ("b" . 1)))
                       (make-series "open" '(("a" . 2) ("b" . -1))))
         keys))

(defun %rects (operations)
  "(x y width height) of the rectangles in OPERATIONS."
  (loop for op in operations when (eq :rect (first op)) collect (subseq op 1 5)))

(defun %texts (operations)
  "(string x y) of the texts in OPERATIONS."
  (loop for op in operations when (eq :text (first op)) collect (subseq op 1 4)))

(deftest value-labels-leave-the-bars-at-the-axis
  (let ((parts (chart-draw-parts (%ranking :value-labels t))))
    (ok (= (first (getf parts :plot)) (first (first (%rects (first (getf parts :series)))))))))

(deftest-parametrize bar-option-refusals
    ((what field function)
     ("an orientation that is none" :orientation (lambda () (make-chart :bar :orientation :up :series (list (make-series "s" '(("a" . 1)))))))
     ("a line that lies" :orientation
                         (lambda () (make-chart :line :orientation :horizontal
                                                      :series (list (make-series "s" '((0 . 1)))))))
     ("values on a line" :value-labels
                         (lambda () (make-chart :line :value-labels t
                                                      :series (list (make-series "s" '((0 . 1)))))))
     ("labels of a third kind" :value-labels (lambda () (%ranking :value-labels :auto)))
     ("lines of a third kind" :value-lines (lambda () (%ranking :value-lines 1)))
     ("lines over a heat map" :value-lines
                              (lambda () (make-chart :heatmap :value-lines t :series (list (%heat-series)))))
     ("a lying log stack" :x-axis (lambda () (%stacked-ranking :x-axis (make-axis :scale :log))))
     ("a 0 on a log scale" :x-axis (lambda () (%ranking :x-axis (make-axis :scale :log)))))
  (ok (eq field (%invalid-field function)) what))

(deftest horizontal-model
  (let ((chart (%ranking)))
    (ok (eq :horizontal (chart-orientation chart)))
    (ok (eq (chart-x-axis chart) (chart-value-axis chart)) "the values are on the x axis")
    (multiple-value-bind (x y) (chart-categories chart)
      (ok (null x))
      (ok (equal '("core-readability" "wasm-3" "x") y)))
    (ok (= (+ 16 (* 3 26) 40) (chart-height chart)) "a row of 26 for a category unless told otherwise")
    (ok (= 360 (chart-height (%ranking :height 360)))))
  (ok (= (+ 40 (* 2 26) 56) (chart-height (%stacked-ranking :x-axis (make-axis :label "items")))))
  (let ((chart (make-chart :bar :series (list (make-series "s" '(("a" . 1)))))))
    (ok (eq :vertical (chart-orientation chart)))
    (ok (eq (chart-y-axis chart) (chart-value-axis chart)))
    (ok (not (chart-value-labels chart)))
    (ok (not (chart-value-lines chart)))
    (ok (= 360 (chart-height chart)))))

(deftest bar-labels
  (ok (equal '((0 "core-readability" 67 "67") (0 "wasm-3" 38 "38") (0 "x" 0 "0"))
             (chart-bar-labels (%ranking))))
  (ok (equal '((nil "a" 5 "5") (nil "b" 1 "1") (nil "b" -1 "-1")) (chart-bar-labels (%stacked-ranking)))
      "a stack has the total of each side of 0")
  (ok (equal "67 %" (fourth (first (chart-bar-labels (%ranking :x-axis (make-axis :format "~D %")))))))
  (ok (signals (chart-bar-labels (make-chart :line :series (list (make-series "s" '((0 . 1))))))
               'invalid-chart)))

(deftest horizontal-bars
  (let* ((parts (chart-draw-parts (%ranking :width 640)))
         (bars (%rects (first (getf parts :series)))))
    (destructuring-bind (left top width height) (getf parts :plot)
      (declare (ignore width))
      (ok (every (lambda (bar) (= left (first bar))) bars) "every bar starts at 0, at the left")
      (ok (= (/ 67 38) (/ (third (first bars)) (third (second bars)))) "lengths are in the ratio of the values")
      (ok (zerop (third (third bars))))
      (ok (= (+ top (/ height 30)) (second (first bars))) "the first category is at the top")
      (ok (< (second (first bars)) (second (second bars)) (second (third bars)))))
    (ok (equal '("core-readability" "wasm-3" "x") (mapcar #'first (%texts (getf parts :y-axis)))))
    (ok (zerop (first (first (getf parts :x-ticks)))) "the value scale starts at 0"))
  (testing "series of a category lie below each other"
    (let* ((chart (make-chart :bar :orientation :horizontal
                                   :series (list (make-series "a" '(("x" . 1))) (make-series "b" '(("x" . -1))))))
           (series (getf (chart-draw-parts chart) :series))
           (a (first (%rects (first series)))) (b (first (%rects (second series)))))
      (ok (= (+ (second a) (fourth a)) (second b)))
      (ok (= (+ (first b) (third b)) (first a)) "a negative bar goes left from 0")))
  (testing "a stack goes on where the last bar ends"
    (let* ((series (getf (chart-draw-parts (%stacked-ranking)) :series))
           (done (%rects (first series))) (open (%rects (second series))))
      (ok (= (+ (first (first done)) (third (first done))) (first (first open))))
      (ok (= (+ (first (second open)) (third (second open))) (first (second done)))))))

(deftest long-names
  (let* ((long (make-string 80 :initial-element #\m))
         (chart (make-chart :bar :orientation :horizontal :width 400
                                 :series (list (make-series "s" (list (cons "fix-schema-protocol-json" 1) (cons long 2))))))
         (parts (chart-draw-parts chart)))
    (destructuring-bind ((name x y) (cut cut-x cut-y)) (%texts (getf parts :y-axis))
      (declare (ignore y cut-y))
      (ok (equal "fix-schema-protocol-json" name) "read whole")
      (ok (<= 0 x))
      (ok (<= 0 cut-x))
      (ok (char= #\… (char cut (1- (length cut)))))
      (ok (eql 0 (search (subseq cut 0 (1- (length cut))) long))))
    (ok (equal long (first (second (getf parts :y-ticks)))) "the tick keeps the whole name")
    (ok (<= (first (getf parts :plot)) (+ 17 (* 2/5 400))) "names take two fifths at most")))

(deftest value-labels
  (flet ((labels-of (chart) (%texts (getf (chart-draw-parts chart) :value-labels))))
    (let* ((chart (%stacked-ranking :value-labels t :width 400))
           (parts (chart-draw-parts chart))
           (texts (labels-of chart)))
      (ok (equal '("5" "1" "-1") (mapcar #'first texts)))
      (loop for (text x) in texts
            do (ok (<= 0 x (+ x (* 6 (length text))) 400) "inside the picture"))
      (destructuring-bind (x y width height) (first (last (%rects (second (getf parts :series))) 2))
        (declare (ignore y height))
        (ok (< (+ x width) (second (first texts))) "after the end of the stack"))
      (ok (< (+ (second (third texts)) 12) (first (second (%rects (second (getf parts :series))))))
          "left of a bar that goes left"))
    (testing "above standing bars"
      (let* ((chart (%small-chart :bar (list (make-series "a" '(("x" . 2) ("y" . 4)))) :value-labels t))
             (parts (chart-draw-parts chart)))
        (ok (equal '("2" "4") (mapcar #'first (labels-of chart))))
        (loop for (nil nil y) in (labels-of chart)
              for (nil top) in (%rects (first (getf parts :series)))
              do (ok (<= (second (getf parts :plot)) y (+ y 18) top)))))
    (testing "left out where they would lie on each other"
      (ok (null (labels-of (%ranking :value-labels t :height 80))))
      (ok (null (labels-of (%small-chart :bar (list (make-series "a" (loop for i below 60 collect (cons (princ-to-string i) 12345))))
                                         :value-labels t)))))))

(deftest value-lines
  (flet ((lines (chart)
           (loop for op in (getf (chart-draw-parts chart) :value-lines) collect (subseq op 1 5))))
    (let* ((chart (%ranking :value-lines t))
           (parts (chart-draw-parts chart)))
      (destructuring-bind (left top width height) (getf parts :plot)
        (declare (ignore left width))
        (ok (equal (loop for (nil nil x) in (getf parts :x-ticks) collect (list x top x (+ top height)))
                   (lines chart))
            "standing lines at the ticks of the x axis"))
      (ok (equal (getf parts :value-lines)
                 (subseq (chart-draw-list chart) 0 (length (getf parts :value-lines))))
          "behind everything else"))
    (let* ((chart (%line-chart :value-lines t)) (parts (chart-draw-parts chart)))
      (ok (equal (loop for (nil nil y) in (getf parts :y-ticks) collect (list 56 y 304 y)) (lines chart))))
    (ok (null (lines (%line-chart))))))

(deftest horizontal-grid
  (let* ((grid (make-chart-grid (list (%ranking) (%stacked-ranking :value-labels t :value-lines t)) :share-x t))
         (charts (chart-grid-charts grid)))
    (ok (equal '(:horizontal :horizontal) (mapcar #'chart-orientation charts)))
    (ok (equal (mapcar #'axis-max (mapcar #'chart-x-axis charts))
               (list (axis-max (chart-x-axis (first charts))) (axis-max (chart-x-axis (first charts)))))
        "one value scale")
    (ok (chart-value-labels (second charts)))
    (ok (chart-value-lines (second charts)))
    (ok (eq :share-y (%invalid-field (lambda () (make-chart-grid (list (%ranking) (%ranking)) :share-y t)))))))

(defclass plain-backend (chart-backend) ())
(defmethod render-chart ((backend plain-backend) chart &key) (el :figure nil (chart-title chart)))
(defclass able-backend (plain-backend) ())
(defmethod chart-backend-capabilities ((backend able-backend)) '(:horizontal-bars :value-labels :value-lines))

(deftest a-backend-that-cannot
  (let ((plain (make-instance 'plain-backend)) (able (make-instance 'able-backend)))
    (ok (null (chart-backend-capabilities plain)))
    (ok (render-chart plain (make-chart :bar :series (list (make-series "s" '(("a" . 1)))))))
    (loop for (field . chart) in (list (cons :orientation (%ranking))
                                       (cons :value-labels (%small-chart :bar (%stack-series) :value-labels t))
                                       (cons :value-lines (%line-chart :value-lines t)))
          do (ok (eq field (%invalid-field (lambda () (render-chart plain chart)))))
             (ok (render-chart able chart)))
    (ok (search "PLAIN-BACKEND does not draw horizontal bars"
                (handler-case (render-chart plain (%ranking)) (invalid-chart (c) (princ-to-string c)))))
    (ok (handler-bind ((invalid-chart (lambda (c) (use-value able c))))
          (chart-node (%ranking) :backend plain))
        "the restart USE-VALUE takes another backend")))

(deftest labels-stay-inside
  (flet ((outside (chart)
           (loop for (text x) in (%texts (append (getf (chart-draw-parts chart) :x-axis)
                                                 (unless (axis-label (chart-y-axis chart))
                                                   (getf (chart-draw-parts chart) :y-axis))))
                 when (or (minusp x) (< (chart-width chart) (+ x (* 6 (length text)))))
                   collect text)))
    (ok (null (outside (make-chart :line :width 480 :x-axis (make-axis :scale :time)
                                         :series (list (make-series "s" (loop for n to 14 collect (cons (+ (encode-universal-time 0 0 0 1 12 2026 0) (* n 86400)) n))))))))
    (ok (null (outside (%line-chart :x-axis (make-axis :format "~D of a long unit")))))
    (ok (null (outside (%small-chart :bar (list (make-series "s" '(("a" . 800000000000))))))))))
