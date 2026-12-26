(in-package #:canvas-protocol/tests)

;;; canvas-protocol#55: the two text cases want glyphs. A renderer that draws anything else
;;; where the text is fails, one that draws real letters passes, whatever their weight,
;;; serifs, antialiasing and rounding.

(defun %text-failures (painter &key (measurer (make-fixed-measurer)))
  "The names of the text cases that the reference rasteriser fails with PAINTER."
  (let ((*oracle-text* painter))
    (%failing-cases
     (run-draw-conformance (lambda (draw-list width height)
                             (oracle-render draw-list width height :measurer measurer))
                           :cases (list (%case-named :text :measurer measurer)
                                        (%case-named :text-wrap :measurer measurer))))))

(deftest-parametrize patterns-are-no-text
    ((pattern)
     (:solid) (:outline) (:bar) (:middle-bar) (:underline) (:frame-and-bar) (:crossed-frame)
     (:hatch) (:checkerboard))
  (ok (equal '(:text :text-wrap) (%text-failures (pattern-text :lines pattern)))
      "in the box of each line")
  (ok (member :text (%text-failures (pattern-text :clusters pattern)))
      "in the box of each character")
  (ok (member :text (%text-failures (pattern-text :ink pattern)))
      "even where each glyph has its ink"))

(defun %as-character (char)
  "Every cell with the glyph of CHAR."
  (lambda (cells) (loop for cell in cells collect (cons char (rest cell)))))

(defun %flipped (top-for-bottom)
  "A text painter with each glyph mirrored, TOP-FOR-BOTTOM or else left for right."
  (lambda (operation measurer)
    (let ((glyphs (loop for cell in (%ink-cells operation measurer)
                        collect (list cell (funcall (glyph-text :change (constantly (list cell)))
                                                    operation measurer)))))
      (lambda (x y)
        (loop for ((nil left nil width nil baseline size) covers) in glyphs
              maximize (if top-for-bottom
                           (funcall covers x (- (* 2 (- baseline (* 0.35 size))) y))
                           (funcall covers (- (* 2 (+ left (/ width 2))) x) y)))))))

(deftest-parametrize wrong-glyphs-are-caught
    ((what cases painter)
     ("the glyph H for every character" '(:text :text-wrap) (glyph-text :change (%as-character #\H)))
     ("the glyph O for every character" '(:text) (glyph-text :change (%as-character #\O)))
     ("the glyph L for every character" '(:text :text-wrap) (glyph-text :change (%as-character #\L)))
     ("the glyph o for every character" '(:text :text-wrap) (glyph-text :change (%as-character #\o)))
     ("a full stop for every character" '(:text :text-wrap) (glyph-text :change (%as-character #\.)))
     ("the first character over again" '(:text-wrap)
      (glyph-text :change (lambda (cells) (funcall (%as-character (first (first cells))) cells))))
     ("only the first character" '(:text)
      (glyph-text :change (lambda (cells) (subseq cells 0 1))))
     ("every character on the first one's place" '(:text :text-wrap)
      (glyph-text :change (lambda (cells)
                            (loop for (char nil . place) in cells
                                  collect (list* char (second (first cells)) place)))))
     ("characters closer together than measured" '(:text)
      (glyph-text :change (lambda (cells)
                            (loop with start = (second (first cells))
                                  for (char x . place) in cells
                                  collect (list* char (+ start (* 3/4 (- x start))) place)))))
     ("glyphs upside down" '(:text) (%flipped t))
     ("glyphs left for right" '(:text) (%flipped nil))
     ("glyphs with filled counters" '(:text) (filled-text)))
  (ok (null (set-difference cases (%text-failures painter))) what))

(deftest a-space-is-a-gap
  ;; something in the place of a space: the measured box of every character, blank or not
  (let ((glyphs (glyph-text)))
    (ok (member :text
                (%text-failures
                 (lambda (operation measurer)
                   (let ((covers (funcall glyphs operation measurer))
                         (blanks (remove #\Space (%text-cells operation measurer)
                                         :key #'first :test-not #'eql)))
                     (lambda (x y)
                       (if (loop for (nil left top width height) in blanks
                                 thereis (and (< (+ left 3) x (+ left width -3))
                                              (< (+ top 12) y (+ top height -12))))
                           1
                           (funcall covers x y))))))))))

;;; What an independent review drew instead of glyphs

(defun %rule-text (low &optional (from 0) (to 0))
  "A text painter of a rule 1 high, LOW above the baseline, through every character that is not
blank, or through each line but for FROM to TO of its width."
  (lambda (operation measurer)
    (let ((cells (%ink-cells operation measurer))
          (lines (%text-boxes :lines operation measurer)))
      (lambda (x y)
        (if (loop for (nil left nil width nil baseline) in cells
                  thereis (and (<= left x) (< x (+ left width)) (<= low (- baseline y) (1+ low))
                               (loop for (left nil width) in lines
                                       thereis (or (= from to)
                                                   (not (< from (/ (- x left) width) to))))))
            1
            0)))))

(deftest-parametrize a-rule-is-no-text
    ((options) ('()) ('(:advance 3/4 :line-height 2)) ('(:advance 1))
     ('(:advance 3/5 :line-height 6/5 :ascent 19/20))
     ('(:advance 3/5 :line-height 23/20 :ascent 93/100)))
  ;; where the zone with ink and the one without meet, a row of pixels touches both
  (let ((measurer (apply #'make-fixed-measurer options)))
    (ok (loop for low from -3 to 24
              always (and (member :text (%text-failures (%rule-text low) :measurer measurer))
                          (member :text (%text-failures (%rule-text low 0.36 0.64)
                                                        :measurer measurer))))
        "at no height")
    (ok (equal '(:text :text-wrap) (%text-failures (%rule-text 9) :measurer measurer)))))

(deftest-parametrize one-shape-for-every-letter
    ((char) (#\H) (#\L) (#\O) (#\g) (#\h) (#\e) (#\l) (#\o))
  (ok (member :text (%text-failures
                     (glyph-text :change (lambda (cells)
                                           (loop for cell in cells
                                                 collect (if (alpha-char-p (first cell))
                                                             (cons char (rest cell))
                                                             cell))))))
      "with the right full stop and apostrophe it is still not text"))

(deftest one-shape-made-to-fit-every-letter
  (let ((marks (glyph-text)))
    (ok (equal '(:text :text-wrap)
               (%text-failures
                (lambda (operation measurer)
                  (let ((covers (funcall marks operation measurer))
                        (cells (remove-if-not #'alpha-char-p (%ink-cells operation measurer)
                                              :key #'first)))
                    (lambda (x y)
                      (if cells
                          (if (loop for (nil left nil width nil baseline size) in cells
                                    for u = (/ (- x left) width)
                                    for v = (/ (- baseline y) size)
                                    thereis (loop for (x0 x1 y0 y1)
                                                    in '((0 0.25 0.1 0.72) (0 0.6 0.1 0.15)
                                                         (0.8 1 0.1 0.29) (0.5 1 0.1 0.15))
                                                  thereis (and (<= x0 u x1) (<= y0 v y1))))
                              1
                              0)
                          (funcall covers x y)))))))
        "a stem, a foot and a low right side: L must be empty where O has ink")))

(deftest-parametrize real-glyphs-pass
    ((what painter)
     ("regular" (glyph-text))
     ("light" (glyph-text :half 0.025))
     ("bold" (glyph-text :half 0.065))
     ("serif" (glyph-text :serif t))
     ("antialiased" (glyph-text :soft t))
     ("antialiased, light" (glyph-text :soft t :half 0.02))
     ("antialiased, bold serif" (glyph-text :soft t :half 0.06 :serif t))
     ("half a pixel off" (glyph-text :soft t :shift 1/2))
     ("half a pixel off, the other way" (glyph-text :soft t :shift -1/2)))
  (loop for (name . options) in '(("the fixed measurer")
                                  ("wide" :advance 3/4 :line-height 2)
                                  ("as wide as high" :advance 1)
                                  ("tight lines" :advance 3/5 :line-height 6/5 :ascent 19/20))
        do (ok (null (%text-failures painter :measurer (apply #'make-fixed-measurer options)))
               (format nil "~A, ~A" what name))))

(deftest glyph-probes-say-what-they-want
  (let ((probes (getf (%case-named :text) :probes)))
    (ok (equal '(:rule :ink :rect (124 20 4 22) :background (255 255 255) :expect :none
                 :about "L: nothing right of the stem")
               (find '(124 20 4 22) probes :key (lambda (p) (getf p :rect)) :test #'equal))
        "a failure names the glyph and the part of it")
    (ok (every (lambda (p) (stringp (getf p :about))) (subseq probes 1 15)))))

(deftest-parametrize text-probes-stay-in-the-picture
    ((options) ('()) ('(:advance 1)) ('(:advance 2 :line-height 4)) ('(:advance 2/5 :line-height 1)))
  (let ((measurer (apply #'make-fixed-measurer options)))
    (dolist (name '(:text :text-wrap))
      (let ((case (%case-named name :measurer measurer)))
        (ok (every (lambda (probe)
                     (destructuring-bind (x y width height) (getf probe :rect)
                       (and (<= 0 x (+ x width) (getf case :width))
                            (<= 0 y (+ y height) (getf case :height))
                            (plusp width) (plusp height))))
                   (getf case :probes))
            "the picture grows with the text")
        (ok (null (%text-failures (glyph-text :half 0.03) :measurer measurer))
            "and real glyphs pass there")))))

;;; Measurers as engines are

(defclass shifted-measurer (text-measurer)
  ((fixed :initform (make-fixed-measurer) :reader shifted-measurer-fixed)
   (up :initarg :up :initform 0 :reader shifted-measurer-up)
   (blank-line :initarg :blank-line :initform nil :reader shifted-measurer-blank-line))
  (:documentation "The fixed measurer with its first line UP above the origin; with BLANK-LINE a
space that does not fit goes to a line of its own."))

(defclass shifted-layout (text-layout)
  ((fixed :initarg :fixed :reader shifted-layout-fixed)
   (lines :initarg :lines :reader text-layout-lines)))

(defmethod layout-text ((measurer shifted-measurer) string style width)
  (let ((fixed (layout-text (shifted-measurer-fixed measurer) string style width))
        (down (- (shifted-measurer-up measurer)))
        (lines '()))
    (flet ((add (start end line-width height baseline)
             (push (list :start start :end end :x 0 :y down :width line-width :height height
                         :baseline (+ down baseline))
                   lines)
             (incf down height)))
      (dolist (line (text-layout-lines fixed))
        (destructuring-bind (&key start end y width height baseline &allow-other-keys) line
          (let ((space (and (shifted-measurer-blank-line measurer)
                            (< start end (length string))
                            (char= #\Space (char string (1- end))))))
            (add start (if space (1- end) end) width height (- baseline y))
            (when space (add (1- end) end 0 height (- baseline y)))))))
    (make-instance 'shifted-layout :measurer measurer :string string :style style
                                   :wrap-width width :fixed fixed :lines (nreverse lines))))

(defmethod text-layout-width ((layout shifted-layout))
  (text-layout-width (shifted-layout-fixed layout)))

(defmethod text-layout-height ((layout shifted-layout))
  (reduce #'+ (text-layout-lines layout) :key (lambda (line) (getf line :height))))

(defmethod text-index-box ((layout shifted-layout) index)
  (destructuring-bind (x y width height) (text-index-box (shifted-layout-fixed layout) index)
    (declare (ignore y))
    (let ((line (find-if (lambda (line) (< (1- (getf line :start)) index (getf line :end)))
                         (text-layout-lines layout))))
      (list x (getf line :y) width height))))

(deftest a-line-that-starts-above-the-origin
  (let ((measurer (make-instance 'shifted-measurer :up 9/2)))
    (dolist (name '(:text :text-wrap))
      (ok (every (lambda (probe) (every (lambda (n) (<= 0 n)) (getf probe :rect)))
                 (getf (%case-named name :measurer measurer) :probes))
          "no probe above the picture"))
    (ok (null (%text-failures (glyph-text) :measurer measurer)))))

(deftest a-space-on-its-own-line
  (let ((measurer (make-instance 'shifted-measurer :blank-line t)))
    (ok (= 3 (with-text-layout (layout measurer "hello hello" (make-text-style) 45)
               (length (text-layout-lines layout)))))
    (ok (null (%text-failures (glyph-text) :measurer measurer))
        "nothing is asked of a blank line")))

;;; The two smaller points of the issue

(deftest-parametrize state-operations-are-not-refusable
    ((entry) (:save) (:restore) ('(:save :save)))
  (ok (eq :canvas-error (%outcome (lambda () (make-recording-renderer :unsupported (list entry)))))
      "without them the list no longer balances"))

(deftest placeholder-of-a-text-nobody-can-measure
  (let* ((text (draw-text "abc" 0 0 (make-text-style :direction :rtl)))
         (scene (list (draw-rect 0 0 5 5 *red*) text)))
    (ok (equal (list (first scene))
               (%render-choosing (make-recording-renderer :unsupported '(:text)) scene
                                 'use-placeholder))
        "no bounds, no outline: nothing, and no second error from inside the restart")
    (ok (signals (draw-operation-placeholder text) 'text-measurement-unsupported)
        "asked for directly it still says so")))
