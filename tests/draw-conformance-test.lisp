(in-package #:canvas-protocol/tests)

;;; 0.12.0 (canvas-protocol#40): conformance for drawing backends, as data plus
;;; a judge. The cases are plain data; the judge is a small logic-protocol
;;; program over measured values and allowed intervals; no test framework is
;;; needed to run them. No GPU is used here: the judge is proved with the
;;; reference oracle of draw-oracle.lisp and with deliberately wrong oracles.

(defparameter *conformance-case-names*
  '(:rect-fill :rect-stroke :rounded-rect :oval :painter-order
    :line-butt :line-square :line-round :stroke-dashes :join-miter :join-bevel
    :path-triangle :path-nonzero :path-evenodd :path-quad :path-cubic :path-arc
    :translate :scale :rotate :transform :transform-order :save-restore
    :clip-rect :clip-rounded-rect :clip-path :clip-intersect :clip-transformed
    :layer :alpha
    :linear-gradient :linear-gradient-ends :gradient-stops :radial-gradient
    :shadow :shadow-offset :blur
    :text :text-wrap
    :image :image-source-rect))

(defun %constant-pixels (r g b &optional (a 255))
  (lambda (x y) (declare (ignore x y)) (values r g b a)))

(defun %judge (probe pixels) (multiple-value-list (judge-draw-probe probe pixels)))

(defun %accepted-p (probe pixels) (first (%judge probe pixels)))

(defun %failing-cases (failures)
  (remove-duplicates (mapcar (lambda (f) (getf f :case)) failures) :from-end t))

(defun %case-named (name &rest keys)
  (find name (apply #'draw-conformance-cases keys) :key (lambda (c) (getf c :name))))

(defun %plain-data-p (x)
  (if (consp x)
      (and (%plain-data-p (car x)) (%plain-data-p (cdr x)))
      (typep x '(or null keyword real string))))

;;; The cases

(deftest draw-conformance-cases-are-data
  (ok (equal *conformance-case-names*
             (mapcar (lambda (c) (getf c :name)) (draw-conformance-cases))))
  (ok (equal (draw-conformance-cases) (draw-conformance-cases)) "the same every time")
  (ok (%plain-data-p (draw-conformance-cases))
      "keywords, numbers, strings and lists: a case can be printed, sent and read back")
  (ok (every (lambda (c)
               (and (typep (getf c :width) '(integer 1 256))
                    (typep (getf c :height) '(integer 1 256))
                    (consp (getf c :probes))
                    (equal (getf c :draw-list) (validate-draw-list (getf c :draw-list)))))
             (draw-conformance-cases))
      "a small picture size, a valid draw list, probes")
  (ok (every (lambda (c)
               (equal (first (getf c :draw-list))
                      `(:rect 0 0 ,(getf c :width) ,(getf c :height)
                              (:fill (:rgba 255 255 255 1) :blur 0))))
             (draw-conformance-cases))
      "every case starts by filling the picture with opaque white"))

(deftest draw-conformance-cases-cover-the-model
  (let* ((operations (loop for c in (draw-conformance-cases) append (getf c :draw-list)))
         (features (remove-duplicates (loop for op in operations
                                            append (draw-operation-features op))))
         (strokes (loop for op in operations
                        for paint = (car (last op))
                        when (and (consp paint) (eq (first paint) :stroke)) collect paint))
         (probes (loop for c in (draw-conformance-cases) append (getf c :probes))))
    (ok (null (set-difference '(:rect :rounded-rect :oval :line :path :text :image :save :restore
                                :translate :scale :rotate :transform :clip-rect
                                :clip-rounded-rect :clip-path :layer :shadow
                                :linear-gradient :radial-gradient :dashes :blur)
                              features))
        "every operation and every paint feature is drawn by some case")
    (ok (null (set-difference '(:butt :round :square)
                              (mapcar (lambda (p) (getf (cddr p) :cap)) strokes))))
    (ok (null (set-difference '(:miter :bevel)
                              (mapcar (lambda (p) (getf (cddr p) :join)) strokes))))
    (ok (null (set-exclusive-or '(:solid :mix :between :ordered :ink)
                                (remove-duplicates (mapcar (lambda (p) (getf p :rule)) probes))))
        "the judge has five rules and the cases use each")
    (ok (find :evenodd operations :key #'third))
    (ok (find-if (lambda (op) (and (eq (first op) :path)
                                   (subsetp '(:quad :cubic :arc :close :move :line)
                                            (mapcar #'first (second op)))))
                 (list (list :path (loop for op in operations
                                         when (eq (first op) :path) append (second op)))))
        "every kind of path segment")))

(deftest draw-conformance-probes-are-well-formed
  (dolist (c (draw-conformance-cases))
    (let ((w (getf c :width)) (h (getf c :height)))
      (flet ((point-p (p) (and (typep (first p) `(integer 0 ,(1- w)))
                               (typep (second p) `(integer 0 ,(1- h)))
                               (null (cddr p))))
             (rgb-p (c) (and (= 3 (length c)) (every (lambda (v) (typep v '(integer 0 255))) c))))
        (ok (every (lambda (probe)
                     (ecase (getf probe :rule)
                       (:solid (and (point-p (getf probe :at)) (rgb-p (getf probe :color))))
                       (:mix (and (point-p (getf probe :at)) (rgb-p (getf probe :from))
                                  (rgb-p (getf probe :to))
                                  (typep (getf probe :amount) '(rational 0 1))))
                       (:between (and (point-p (getf probe :at)) (rgb-p (getf probe :from))
                                      (rgb-p (getf probe :to))))
                       (:ordered (and (>= (length (getf probe :points)) 2)
                                      (every #'point-p (getf probe :points))
                                      (member (getf probe :channel) '(:red :green :blue))
                                      (member (getf probe :direction) '(:increasing :decreasing))))
                       (:ink (destructuring-bind (x y rw rh) (getf probe :rect)
                               (and (typep x '(integer 0)) (typep y '(integer 0))
                                    (typep rw '(integer 1)) (typep rh '(integer 1))
                                    (<= (+ x rw) w) (<= (+ y rh) h)
                                    (rgb-p (getf probe :background))
                                    (member (getf probe :expect) '(:some :none)))))))
                   (getf c :probes))
            (string (getf c :name)))))))

(deftest draw-conformance-cases-take-a-measurer-and-an-image
  ;; the text cases are measured by the backend's own measurer
  (ok (equal '(:rule :ink :rect (16 12 16 24) :background (255 255 255) :expect :some)
             (first (getf (%case-named :text) :probes)))
      "with the fixed measurer: \"Hg\" at size 16 is 16 by 24 at (16, 12)")
  (ok (equal '(:rule :ink :rect (16 12 32 24) :background (255 255 255) :expect :some)
             (first (getf (%case-named :text :measurer (make-fixed-measurer :advance 1)) :probes)))
      "another measurer moves the probes")
  (ok (equal '((:some (16 12 16 24))
               ;; "." "'" "L" "O O" at size 32: where these letters have ink and where not
               (:none (48 20 16 22)) (:some (48 45 16 23))
               (:some (80 20 16 20)) (:none (80 43 16 25))
               (:some (112 20 8 20)) (:none (124 20 4 22)) (:some (120 45 8 23))
               (:some (144 37 7 7)) (:none (151 40 2 2)) (:some (156 32 4 8))
               (:some (176 37 7 7)) (:none (183 40 2 2)) (:some (188 32 4 8))
               (:none (162 20 12 48))
               (:none (0 0 8 96)) (:none (208 0 48 96)) (:none (0 0 256 4)) (:none (0 84 256 12)))
             (mapcar (lambda (p) (list (getf p :expect) (getf p :rect)))
                     (getf (%case-named :text) :probes)))
      "ink inside the measured box, the parts of four glyphs, none farther than half the font size outside a box")
  (ok (equal '((:some (8 4 40 24)) (:some (8 28 40 24))
               (:some (8 4 32 7)) (:none (41 4 7 5)) (:some (40 12 8 16))
               (:some (8 28 32 7)) (:none (41 28 7 5)) (:some (40 36 8 16))
               (:none (60 0 68 96)) (:none (0 60 128 36)))
             (mapcar (lambda (p) (list (getf p :expect) (getf p :rect)))
                     (getf (%case-named :text-wrap) :probes)))
      "wrapped at half its width: ink on each line, \"hell\" taller than the \"o\" after it")
  ;; the image a case draws is described as data and handed to the backend's converter
  (let ((source (second (second (getf (%case-named :image) :draw-list)))))
    (ok (equal '(4 4) (list (getf source :width) (getf source :height))))
    (ok (equal '((255 0 0 255) (255 0 0 255) (0 255 0 255) (0 255 0 255)
                 (255 0 0 255) (255 0 0 255) (0 255 0 255) (0 255 0 255)
                 (0 0 255 255) (0 0 255 255) (255 255 0 255) (255 255 0 255)
                 (0 0 255 255) (0 0 255 255) (255 255 0 255) (255 255 0 255))
               (getf source :pixels))
        "four quadrants, rows from the top: red, green / blue, yellow")
    (ok (equal (list :texture source)
               (second (second (getf (%case-named :image :image (lambda (d) (list :texture d)))
                                     :draw-list))))
        ":image turns the description into the backend's own source")
    (ok (equal '(2 0 2 2) (seventh (second (getf (%case-named :image-source-rect) :draw-list)))))))

;;; The judge: five rules, each an interval for a measured value

(deftest judge-solid
  ;; rule: an opaque solid interior equals the expected colour within one unit a channel,
  ;; the rounding of two 8-bit conversions
  (let ((probe '(:rule :solid :at (3 4) :color (200 40 20))))
    (ok (equal '(t nil) (%judge probe (%constant-pixels 200 40 20))))
    (ok (equal '(t nil) (%judge probe (%constant-pixels 201 39 21))) "one unit off is rounding")
    (ok (equal '(nil ((:sample 0 :channel :green :value 42 :low 39 :high 41 :why :rounding)))
               (%judge probe (%constant-pixels 200 42 20)))
        "two units off is refused, and the refusal says what was measured and what was allowed")
    (ok (equal '(nil ((:sample 0 :channel :red :value 20 :low 199 :high 201 :why :rounding)
                      (:sample 0 :channel :blue :value 200 :low 19 :high 21 :why :rounding)))
               (%judge probe (%constant-pixels 20 40 200)))
        "red and blue exchanged")
    (ok (equal '(nil ((:sample 0 :channel :alpha :value 128 :low 254 :high 255 :why :opaque)))
               (%judge probe (%constant-pixels 200 40 20 128)))
        "every case is opaque")
    (ok (equal '(t nil) (%judge probe (%constant-pixels 200 40 20 254))))
    (ok (equal '(t nil)
               (%judge probe (lambda (x y) (if (and (= x 3) (= y 4))
                                               (values 200 40 20 255)
                                               (values 0 0 0 255)))))
        "the pixel asked for is the probe's point")))

(deftest judge-mix
  ;; rule: a colour at an amount over another is their mix on the encoded values,
  ;; rounded either way, then within one unit
  (let ((probe '(:rule :mix :at (0 0) :from (255 255 255) :to (0 0 0) :amount 1/2)))
    (ok (%accepted-p probe (%constant-pixels 127 127 127)))
    (ok (%accepted-p probe (%constant-pixels 128 128 128)))
    (ok (%accepted-p probe (%constant-pixels 126 129 127)) "127.5 rounds to 127 or 128, then one unit")
    (ok (equal '(nil ((:sample 0 :channel :red :value 125 :low 126 :high 129 :why :rounding)))
               (%judge probe (%constant-pixels 125 127 127))))
    (ok (not (%accepted-p probe (%constant-pixels 127 130 127))))
    (ok (not (%accepted-p probe (%constant-pixels 0 0 0))) "the colour at full strength is not the mix")
    (ok (not (%accepted-p probe (%constant-pixels 188 188 188)))
        "mixing in linear light gives 188: the model mixes encoded values, as CSS and SVG do"))
  (let ((probe '(:rule :mix :at (0 0) :from (255 255 255) :to (255 0 0) :amount 1/4)))
    (ok (%accepted-p probe (%constant-pixels 255 191 191)) "255 - 63.75 = 191.25")
    (ok (%accepted-p probe (%constant-pixels 255 193 190)))
    (ok (not (%accepted-p probe (%constant-pixels 255 194 191))))
    (ok (not (%accepted-p probe (%constant-pixels 255 191 189))))))

(deftest judge-between
  ;; rule: a point of a gradient lies between the colours of the stops around it
  (let ((probe '(:rule :between :at (0 0) :from (255 0 0) :to (0 0 255))))
    (ok (%accepted-p probe (%constant-pixels 128 0 128)))
    (ok (%accepted-p probe (%constant-pixels 255 0 0)) "the ends are inside")
    (ok (%accepted-p probe (%constant-pixels 0 1 255)))
    (ok (equal '(nil ((:sample 0 :channel :green :value 5 :low -1 :high 1 :why :between-stops)))
               (%judge probe (%constant-pixels 128 5 128)))
        "a channel both stops agree on has to stay")
    (ok (not (%accepted-p probe (%constant-pixels 128 0 128 0))))))

(deftest judge-ordered
  ;; rule: along the points a channel never goes back by more than rounding, and from the
  ;; first to the last it changes by more than rounding can explain
  (flet ((along (values)
           (lambda (x y) (declare (ignore y)) (values (nth x values) 0 0 255)))
         (probe (direction n)
           (list :rule :ordered :points (loop for i below n collect (list i 0))
                 :channel :red :direction direction)))
    (ok (%accepted-p (probe :increasing 4) (along '(10 60 120 250))))
    (ok (%accepted-p (probe :increasing 3) (along '(10 9 20))) "one unit back is rounding")
    (ok (equal '(nil ((:sample 1 :channel :red :value 8 :low 9 :high 255
                       :why :not-before-previous)))
               (%judge (probe :increasing 3) (along '(10 8 20)))))
    (ok (equal '(nil ((:sample 2 :channel :red :value 12 :low 13 :high 255
                       :why :changes-more-than-rounding)))
               (%judge (probe :increasing 3) (along '(10 11 12))))
        "two units in all could be two roundings")
    (ok (%accepted-p (probe :increasing 3) (along '(10 11 13))))
    (ok (not (%accepted-p (probe :increasing 3) (along '(100 100 100)))) "flat is not a gradient")
    (ok (not (%accepted-p (probe :increasing 3) (along '(200 100 20)))))
    (ok (%accepted-p (probe :decreasing 3) (along '(200 100 20))))
    (ok (%accepted-p (probe :decreasing 3) (along '(200 201 197))))
    (ok (equal '(nil ((:sample 1 :channel :red :value 203 :low 0 :high 201
                       :why :not-before-previous)))
               (%judge (probe :decreasing 3) (along '(200 203 20)))))
    (ok (equal '(nil ((:sample 2 :channel :red :value 198 :low 0 :high 197
                       :why :changes-more-than-rounding)))
               (%judge (probe :decreasing 3) (along '(200 199 198)))))
    (ok (%accepted-p (probe :decreasing 2) (along '(255 187))) "two points are enough"))
  (ok (%accepted-p '(:rule :ordered :points ((0 0) (1 0)) :channel :blue :direction :increasing)
                   (lambda (x y) (declare (ignore y)) (values 0 0 (* 100 x) 255)))
      "the channel named is the one read"))

(deftest judge-ink
  ;; rule: text is judged by counting the pixels that differ from the background by more
  ;; than rounding
  (flet ((dots (&rest points)
           (lambda (x y)
             (if (member (list x y) points :test #'equal)
                 (values 0 0 0 255)
                 (values 255 255 255 255))))
         (probe (expect) (list :rule :ink :rect '(2 2 4 4) :background '(255 255 255) :expect expect)))
    (ok (%accepted-p (probe :none) (dots)))
    (ok (%accepted-p (probe :none) (dots '(1 3) '(6 3) '(3 1) '(3 6))) "ink outside the rectangle")
    (ok (equal '(nil ((:sample 0 :channel :ink :value 2 :low 0 :high 0 :why :ink)))
               (%judge (probe :none) (dots '(2 2) '(5 5)))))
    (ok (%accepted-p (probe :some) (dots '(4 4))))
    (ok (equal '(nil ((:sample 0 :channel :ink :value 0 :low 1 :high 16 :why :ink)))
               (%judge (probe :some) (dots '(1 1)))))
    (ok (%accepted-p (probe :none) (%constant-pixels 254 255 254))
        "one unit from the background is not ink")
    (ok (not (%accepted-p (probe :none) (%constant-pixels 253 255 255))))
    (ok (%accepted-p (probe :some) (%constant-pixels 255 200 255)) "any channel counts")))

(deftest judge-is-a-logic-program
  ;; measured values and allowed intervals are facts; "refused" and "accepted" are derived
  (let* ((probe '(:rule :solid :at (3 4) :color (200 40 20)))
         (facts (draw-probe-facts probe (%constant-pixels 200 42 20)))
         (program (draw-judge-program)))
    (ok (null (set-exclusive-or
               '((:probe 0)
                 (:value 0 0 :red 200) (:allowed 0 0 :red 199 201 :rounding)
                 (:value 0 0 :green 42) (:allowed 0 0 :green 39 41 :rounding)
                 (:value 0 0 :blue 20) (:allowed 0 0 :blue 19 21 :rounding)
                 (:value 0 0 :alpha 255) (:allowed 0 0 :alpha 254 255 :opaque))
               facts :test #'equal))
        "(:value probe sample channel value) and (:allowed probe sample channel low high why)")
    (ok (equal '(:probe 7)
               (first (draw-probe-facts probe (%constant-pixels 200 42 20) :id 7))))
    (ok (every (lambda (f) (eql 7 (second f)))
               (draw-probe-facts probe (%constant-pixels 200 42 20) :id 7))
        ":id names the probe, so the facts of many probes go into one query")
    (ok (typep program 'logic-protocol:program))
    (ok (eq program (draw-judge-program)) "built once")
    (ok (null (logic-protocol:query program '(:accepted 0) :assume facts)))
    (ok (equal '(((?value . 42) (?low . 39) (?high . 41)))
               (logic-protocol:query program '(:refused 0 0 :green ?value ?low ?high :rounding)
                                     :assume facts)))
    (ok (typep (logic-protocol:explain program '(:refused 0 0 :green 42 39 41 :rounding)
                                       :assume facts)
               'logic-protocol:proof)
        "why it was refused, as a proof")
    (ok (logic-protocol:query program '(:accepted 0)
                              :assume (draw-probe-facts probe (%constant-pixels 200 40 20))))
    (ok (equal '(((?probe . 1)))
               (logic-protocol:query
                program '(:accepted ?probe)
                :assume (append facts (draw-probe-facts probe (%constant-pixels 200 40 20) :id 1))))
        "two probes in one query: one is accepted")
    (ok (null (logic-protocol:query program '(:accepted ?probe))) "no facts, no verdict"))
  (let ((facts (draw-probe-facts
                '(:rule :ordered :points ((0 0) (1 0) (2 0)) :channel :red :direction :increasing)
                (lambda (x y) (declare (ignore y)) (values (* 50 x) 0 0 255)))))
    (ok (null (set-exclusive-or
               '((:probe 0) (:value 0 0 :red 0) (:value 0 1 :red 50) (:value 0 2 :red 100)
                 (:allowed 0 1 :red -1 255 :not-before-previous)
                 (:allowed 0 2 :red 49 255 :not-before-previous)
                 (:allowed 0 2 :red 3 255 :changes-more-than-rounding))
               facts :test #'equal))
        "an ordered probe: each point's interval comes from the value before it")))

;;; The reference oracle passes, wrong renderers do not

(deftest draw-conformance-oracle-passes
  (ok (null (run-draw-conformance #'oracle-render)) "no failure: the empty list")
  (let ((m (make-fixed-measurer :advance 3/4 :line-height 2)))
    (ok (null (run-draw-conformance (lambda (draw-list width height)
                                      (oracle-render draw-list width height :measurer m))
                                    :measurer m))
        "with the backend's measurer on both sides"))
  (let ((*oracle-bug* :plus-one))
    (ok (null (run-draw-conformance #'oracle-render))
        "a renderer that is one unit off in every channel passes: that is rounding")))

(deftest draw-conformance-probes-keep-away-from-edges
  ;; A solid or mixed probe never sits within 2 pixels of an edge: in the reference
  ;; picture every pixel whose centre is within 2 of the probe's has the probe's colour.
  (dolist (c (draw-conformance-cases))
    (let ((pixels (oracle-render (getf c :draw-list) (getf c :width) (getf c :height))))
      (ok (every (lambda (probe)
                   (or (not (member (getf probe :rule) '(:solid :mix)))
                       (destructuring-bind (x y) (getf probe :at)
                         (let ((here (multiple-value-list (funcall pixels x y))))
                           (loop for dx from -2 to 2
                                 always (loop for dy from -2 to 2
                                              always (or (> (+ (* dx dx) (* dy dy)) 4)
                                                         (equal here
                                                                (multiple-value-list
                                                                 (funcall pixels (+ x dx)
                                                                          (+ y dy)))))))))))
                 (getf c :probes))
          (string (getf c :name))))))

(deftest-parametrize draw-conformance-catches
    ((bug cases)
     (:ignore-clip '(:clip-rect :clip-rounded-rect :clip-path :clip-intersect :clip-transformed))
     (:swap-red-blue '(:rect-fill :rect-stroke :rounded-rect :oval :layer :linear-gradient
                       :linear-gradient-ends :radial-gradient :blur :image))
     (:flip-rows '(:rounded-rect :path-triangle :path-arc :translate :scale :save-restore
                   :clip-path :text-wrap :image))
     (:ignore-transform '(:translate :scale :rotate :transform :transform-order :save-restore
                          :clip-transformed))
     (:counter-clockwise '(:rotate :path-arc))
     (:row-major-transform '(:transform))
     (:restore-ignored '(:save-restore :clip-rect))
     (:layer-per-operation '(:layer))
     (:ignore-fill-rule '(:path-evenodd))
     (:control-polygon '(:path-quad :path-cubic))
     (:stroke-as-fill '(:rect-stroke :line-butt :stroke-dashes))
     (:no-dashes '(:stroke-dashes))
     (:butt-caps-only '(:line-square :line-round))
     (:bevel-joins-only '(:join-miter))
     (:miter-joins-only '(:join-bevel))
     (:two-stop-gradients '(:gradient-stops))
     (:no-gradient-ends '(:linear-gradient-ends :radial-gradient))
     (:no-blur '(:shadow :blur))
     (:shadow-not-offset '(:shadow-offset))
     (:image-ignores-source-rect '(:image-source-rect))
     (:no-text '(:text :text-wrap))
     (:text-overflows '(:text :text-wrap))
     (:plus-two '(:rect-fill :line-butt :path-triangle :alpha :image))
     (:transparent (set-difference *conformance-case-names* '(:text :text-wrap))))
  (let ((failing (let ((*oracle-bug* bug))
                   (%failing-cases (run-draw-conformance #'oracle-render)))))
    (ok (null (set-difference cases failing))
        (format nil "~(~A~) fails ~(~{~A~^, ~}~)" bug cases))))

(deftest run-draw-conformance-interface
  (let* ((calls '())
         (white (lambda (draw-list width height)
                  (push (list draw-list width height) calls)
                  (%constant-pixels 255 255 255)))
         (failures (run-draw-conformance white)))
    (ok (equal (mapcar (lambda (c) (list (getf c :draw-list) (getf c :width) (getf c :height)))
                       (draw-conformance-cases))
               (reverse calls))
        "the backend's function is called once a case with the draw list and the size")
    (ok (equal '(:case :rect-fill
                 :probe (:rule :solid :at (32 28) :color (200 40 20))
                 :refusals ((:sample 0 :channel :red :value 255 :low 199 :high 201 :why :rounding)
                            (:sample 0 :channel :green :value 255 :low 39 :high 41 :why :rounding)
                            (:sample 0 :channel :blue :value 255 :low 19 :high 21 :why :rounding)))
               (first failures))
        "a failure names the case, the probe and each refused value with its interval")
    (ok (%plain-data-p failures) "failures are data")
    (ok (equal *conformance-case-names* (%failing-cases failures))
        "a white picture fails every case, in the order of the cases"))
  (let ((two (list (%case-named :rect-fill) (%case-named :oval))))
    (ok (null (run-draw-conformance #'oracle-render :cases two)))
    (ok (equal '(:oval)
               (%failing-cases
                (run-draw-conformance
                 (lambda (draw-list width height)
                   (if (find :oval draw-list :key #'first)
                       (%constant-pixels 255 255 255)
                       (oracle-render draw-list width height)))
                 :cases two)))
        ":cases runs the cases given")
    (ok (null (run-draw-conformance #'oracle-render :cases '())))))
