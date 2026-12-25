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
  (ok (equal '(:text :text-wrap) (%text-failures (pattern-text :clusters pattern)))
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
