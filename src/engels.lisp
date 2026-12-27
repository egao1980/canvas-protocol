(in-package #:canvas-protocol)

;;; canvas-protocol/engels (0.15.0, #5): the engels sheet as a canvas theme.
;;;   (asdf:load-system "canvas-protocol/engels")  (setf *canvas-theme* :engels)
;;; The sheet is engels:css, a page container and CHART-CSS (engels has no chart
;;; rules, engels#4). It is a system of its own and not the default theme: engels
;;; styles plain HTML, and knows nothing of the data-* vocabulary (tree, split,
;;; badge ...) or of the tokens that the default theme covers.
;;; Page container: engels gives <main> a width and a padding. PAGE and FREEZE put
;;; the canvas straight into <body>, so a <body> with no <main> gets the same.

(defun %engels-sheet ()
  (stack-encoding:encode
   (format nil "~A~%~A~%~A~A~A~%~A"
           (engels:css :minify t)
           "body:not(:has(>main)){margin:0 auto;max-width:768px;padding:16px;box-sizing:border-box}"
           ;; as canvas.css: a chart scrolls in its figure before its text gets too small (#74)
           "figure[data-chart]{overflow-x:auto}figure[data-chart] svg{min-width:320px}figure[data-chart-width=\"wide\"] svg{min-width:480px}"
           ;; and a grid with charts has as many columns as fit, at most those asked for (#76);
           ;; 80px: the browser's margins of a figure, which engels keeps
           "[data-layout=\"grid\"]:has(figure[data-chart]){--chart-columns:2;--chart-least:320px;grid-template-columns:repeat(auto-fill,minmax(min(100%,max(var(--chart-least) + 80px,100% / (var(--chart-columns) + 1) + 1px)),1fr))}"
           (format nil "~{[data-columns=\"~D\"]:has(figure[data-chart]){--chart-columns:~:*~D}~}[data-layout=\"grid\"]:has(figure[data-chart-width=\"wide\"]){--chart-least:480px}@media print{figure[data-chart] svg{min-width:0}[data-layout=\"grid\"]:has(figure[data-chart]){--chart-least:0px}}"
                   '(1 3 4 5 6))
           (chart-css))
   :encoding :utf-8))

(defparameter *engels-sheet* (%engels-sheet)
  "The octets of the theme :ENGELS, made once.")

(defmethod theme-stylesheet ((theme (eql :engels)))
  *engels-sheet*)
