(in-package #:canvas-protocol/tests)

;;; canvas-protocol/engels (0.15.0, #5).

(deftest engels-theme
  (ok (eq :placeholder *canvas-theme*) "loading it does not change the default")
  (let* ((*canvas-theme* :engels)
         (css (canvas-stylesheet)))
    (ok (contains "--engels-bg" css))
    (ok (contains (chart-css) css) "with the chart rules")
    (ok (contains "body:not(:has(>main)){" css) "a canvas with no <main> is not flush left")
    (ok (contains "figure[data-chart]{overflow-x:auto}" css) "a chart scrolls in its figure (#74)")
    (ok (contains "figure[data-chart] svg{min-width:320px}" css))
    (ok (contains "figure[data-chart-width=\"wide\"] svg{min-width:480px}" css))
    (ok (string= (sha256-hex (theme-stylesheet :engels)) (asset-sha256 "canvas.css")))
    (ok (contains "@media print{figure[data-chart] svg{min-width:0}" css) "no least width in print (#76)")
    (ok (contains "[data-layout=\"grid\"]:has(figure[data-chart]){--chart-columns:2;--chart-least:320px;" css)
        "a grid with charts: columns as they fit (#76)")
    (ok (contains "[data-columns=\"6\"]:has(figure[data-chart]){--chart-columns:6}" css))
    (ok (eq (theme-stylesheet :engels) (theme-stylesheet :engels)) "made once")
    (ok (contains css (freeze (lambda () (el :p nil "x")))))))
