(in-package #:canvas-protocol/tests)

;;; 0.12.0 (canvas-protocol#40): a drawing as plain data. Colours, paints, text
;;; styles, one constructor per operation, VALIDATE-DRAW-LIST for a list that
;;; came from outside, bounds, the placeholder and the features of an operation.
;;; The contract is docs/capabilities/canvas.md, "canvas-protocol 0.12.0".

(defvar *draw-sink* nil
  "Keeps a call's value alive so the compiler cannot drop the call.")

(defparameter *red* '(:rgba 255 0 0 1))
(defparameter *blue* '(:rgba 0 0 255 1))
(defparameter *red-fill* '(:fill (:rgba 255 0 0 1) :blur 0))
(defparameter *red-stroke*
  '(:stroke (:rgba 255 0 0 1) :width 1 :cap :butt :join :miter :miter-limit 4
    :dashes nil :dash-offset 0 :blur 0))
(defparameter *default-style*
  '(:families ("sans-serif") :size 13 :weight 400 :slant :normal :color (:rgba 0 0 0 1)
    :decoration nil :align :start :direction :ltr :max-lines nil :ellipsis nil
    :locale nil :line-height nil))

(defun %draw-refusal (thunk)
  "The INVALID-DRAW-LIST that THUNK signals, or NIL when it returns."
  (handler-case (progn (setf *draw-sink* (funcall thunk)) nil)
    (invalid-draw-list (c) c)))

;;; Colours

(deftest draw-colors
  (ok (equal '(:rgba 255 0 0 1) (make-draw-color 255 0 0)))
  (ok (equal '(:rgba 1 2 3 1/2) (make-draw-color 1 2 3 1/2)))
  (ok (equal '(:rgba 24 24 27 1) (ensure-draw-color (theme-value *default-theme* :fg)))
      "a theme token feeds a paint")
  (ok (equal '(:rgba 1 2 3 1/4) (ensure-draw-color (make-theme-color 1 2 3 1/4))))
  (ok (equal '(:rgba 9 8 7 1) (ensure-draw-color '(:rgba 9 8 7 1))))
  (ok (equal (make-draw-color 1 2 3) (make-draw-color 1 2 3)))
  (ok (subtypep 'invalid-draw-list 'canvas-error)))

(deftest-parametrize draw-color-refusals
    ((what thunk)
     ("a channel above 255" (lambda () (make-draw-color 256 0 0)))
     ("a negative channel" (lambda () (make-draw-color 0 -1 0)))
     ("a channel that is not an integer" (lambda () (make-draw-color 0 0 1/2)))
     ("alpha above 1" (lambda () (make-draw-color 0 0 0 2)))
     ("negative alpha" (lambda () (make-draw-color 0 0 0 -1/2)))
     ("a string channel" (lambda () (make-draw-color "ff" 0 0)))
     ("a CSS text is not a colour" (lambda () (ensure-draw-color "#ff0000")))
     ("another head" (lambda () (ensure-draw-color '(:rgb 1 2 3))))
     ("too few channels" (lambda () (ensure-draw-color '(:rgba 1 2 3)))))
  (ok (typep (%draw-refusal thunk) 'invalid-draw-list) what))

;;; Paints

(deftest draw-paints
  (ok (equal *red-fill* (make-fill-paint *red*)))
  (ok (equal '(:fill (:rgba 1 2 3 1) :blur 4) (make-fill-paint (make-theme-color 1 2 3) :blur 4)))
  (ok (equal *red-stroke* (make-stroke-paint *red*)))
  (ok (equal '(:stroke (:rgba 255 0 0 1) :width 2 :cap :round :join :bevel :miter-limit 10
               :dashes (4 2) :dash-offset 1 :blur 3)
             (make-stroke-paint *red* :blur 3 :dash-offset 1 :dashes '(4 2) :miter-limit 10
                                      :join :bevel :cap :round :width 2))
      "the keys come out in one order, whatever order they went in")
  (ok (equal '(:linear-gradient 0 0 10 0 ((0 (:rgba 255 0 0 1)) (1 (:rgba 0 0 255 1))))
             (make-linear-gradient 0 0 10 0 (list (list 0 *red*)
                                                  (list 1 (make-theme-color 0 0 255))))))
  (ok (equal '(:radial-gradient 5 5 4 ((0 (:rgba 255 0 0 1)) (1/2 (:rgba 0 0 255 1))
                                       (1 (:rgba 255 0 0 1))))
             (make-radial-gradient 5 5 4 (list (list 0 *red*) (list 1/2 *blue*) (list 1 *red*)))))
  (ok (equal '(:fill (:linear-gradient 0 0 10 0 ((0 (:rgba 255 0 0 1)) (1 (:rgba 0 0 255 1))))
               :blur 0)
             (make-fill-paint (make-linear-gradient 0 0 10 0 (list (list 0 *red*) (list 1 *blue*))))))
  (ok (equal *red-fill* (ensure-paint *red*)) "a colour is a fill")
  (ok (equal *red-fill* (ensure-paint (make-theme-color 255 0 0))))
  (ok (equal *red-fill* (ensure-paint '(:fill (:rgba 255 0 0 1)))) "defaults are filled in")
  (ok (equal *red-stroke* (ensure-paint '(:stroke (:rgba 255 0 0 1)))))
  (ok (equal *red-stroke* (ensure-paint *red-stroke*)))
  (ok (equal '(:fill (:radial-gradient 5 5 4 ((0 (:rgba 255 0 0 1)) (1 (:rgba 0 0 255 1)))) :blur 0)
             (ensure-paint (make-radial-gradient 5 5 4 (list (list 0 *red*) (list 1 *blue*)))))
      "a gradient is a fill"))

(deftest-parametrize draw-paint-refusals
    ((what thunk)
     ("a stroke of width 0" (lambda () (make-stroke-paint *red* :width 0)))
     ("an unknown cap" (lambda () (make-stroke-paint *red* :cap :flat)))
     ("an unknown join" (lambda () (make-stroke-paint *red* :join :sharp)))
     ("a miter limit below 1" (lambda () (make-stroke-paint *red* :miter-limit 1/2)))
     ("an odd number of dashes" (lambda () (make-stroke-paint *red* :dashes '(4 2 1))))
     ("a dash of length 0" (lambda () (make-stroke-paint *red* :dashes '(4 0))))
     ("a negative blur" (lambda () (make-fill-paint *red* :blur -1)))
     ("a source that is no colour" (lambda () (make-fill-paint :red)))
     ("one stop" (lambda () (make-linear-gradient 0 0 1 0 (list (list 0 *red*)))))
     ("stops that go back" (lambda () (make-linear-gradient 0 0 1 0 (list (list 1/2 *red*)
                                                                         (list 1/4 *blue*)))))
     ("a stop beyond 1" (lambda () (make-linear-gradient 0 0 1 0 (list (list 0 *red*)
                                                                      (list 2 *blue*)))))
     ("a stop with no colour" (lambda () (make-linear-gradient 0 0 1 0 (list (list 0 *red*)
                                                                            (list 1 :blue)))))
     ("a radius of 0" (lambda () (make-radial-gradient 0 0 0 (list (list 0 *red*)
                                                                  (list 1 *blue*)))))
     ("a paint with an unknown head" (lambda () (ensure-paint '(:paint (:rgba 0 0 0 1)))))
     ("a fill with an unknown key" (lambda () (ensure-paint '(:fill (:rgba 0 0 0 1) :width 2)))))
  (ok (typep (%draw-refusal thunk) 'invalid-draw-list) what))

;;; Text styles

(deftest draw-text-style
  (ok (equal *default-style* (make-text-style)))
  (ok (equal '(:families ("Segoe UI" "sans-serif") :size 12 :weight 600 :slant :italic
               :color (:rgba 24 24 27 1) :decoration (:underline :line-through) :align :center
               :direction :rtl :max-lines 2 :ellipsis "..." :locale "ar" :line-height 3/2)
             (make-text-style :line-height 3/2 :locale "ar" :ellipsis "..." :max-lines 2
                              :direction :rtl :align :center
                              :decoration '(:line-through :underline)
                              :color (theme-value *default-theme* :fg) :slant :italic
                              :weight 600 :size 12 :families '("Segoe UI" "sans-serif")))
      "one key order, a draw colour, the decorations in a fixed order")
  (ok (equal '("monospace") (getf (make-text-style :families "monospace") :families))
      "one family may be given as a string")
  (ok (equal '(:underline) (getf (make-text-style :decoration :underline) :decoration)))
  (ok (equal (make-text-style :size 20 :weight 600)
             (apply #'make-text-style :size 20 (make-text-style :weight 600)))
      "a style is a plist: a changed copy is APPLY with the changes first")
  (ok (equal (theme-value *default-theme* :font)
             (getf (make-text-style :families (theme-value *default-theme* :font)) :families)))
  (let ((style (make-text-style :size 10)))
    (ok (eq style (validate-text-style style)))
    (ok (equal style (validate-text-style (copy-tree style))))))

(deftest-parametrize draw-text-style-refusals
    ((what thunk)
     ("size 0" (lambda () (make-text-style :size 0)))
     ("a size that is no number" (lambda () (make-text-style :size "12")))
     ("weight 0" (lambda () (make-text-style :weight 0)))
     ("weight 1001" (lambda () (make-text-style :weight 1001)))
     ("an unknown slant" (lambda () (make-text-style :slant :oblique)))
     ("an unknown alignment" (lambda () (make-text-style :align :middle)))
     ("an unknown direction" (lambda () (make-text-style :direction :up)))
     ("no family" (lambda () (make-text-style :families '())))
     ("an empty family name" (lambda () (make-text-style :families '(""))))
     ("an unknown decoration" (lambda () (make-text-style :decoration :wavy)))
     ("max-lines 0" (lambda () (make-text-style :max-lines 0)))
     ("a line height of 0" (lambda () (make-text-style :line-height 0)))
     ("a colour that is none" (lambda () (make-text-style :color :black)))
     ("validate: keys in another order"
      (lambda () (validate-text-style '(:size 13 :families ("sans-serif")))))
     ("validate: an unknown key"
      (lambda () (validate-text-style (append *default-style* '(:colour 1)))))
     ("validate: a family given as a string"
      (lambda () (validate-text-style (list* :families "sans-serif" (cddr *default-style*)))))
     ("validate: not a list" (lambda () (validate-text-style 13))))
  (ok (typep (%draw-refusal thunk) 'invalid-draw-list) what))

;;; Operations

(deftest-parametrize draw-operations-canonical
    ((what thunk expected)
     ("rect" (lambda () (draw-rect 1 2 3 4 *red-fill*)) `(:rect 1 2 3 4 ,*red-fill*))
     ("rect, a colour as the paint" (lambda () (draw-rect 1 2 3 4 *red*))
      `(:rect 1 2 3 4 ,*red-fill*))
     ("rect, a theme colour as the paint" (lambda () (draw-rect 1 2 3 4 (make-theme-color 255 0 0)))
      `(:rect 1 2 3 4 ,*red-fill*))
     ("rect, exact and float numbers are kept" (lambda () (draw-rect 1/2 0.25 3 4 *red*))
      `(:rect 1/2 0.25 3 4 ,*red-fill*))
     ("rect of no size" (lambda () (draw-rect 0 0 0 0 *red*)) `(:rect 0 0 0 0 ,*red-fill*))
     ("rounded rect, one radius" (lambda () (draw-rounded-rect 1 2 30 40 5 *red*))
      `(:rounded-rect 1 2 30 40 (5 5 5 5) ,*red-fill*))
     ("rounded rect, a radius per corner"
      (lambda () (draw-rounded-rect 1 2 30 40 '(1 2 3 4) *red-stroke*))
      `(:rounded-rect 1 2 30 40 (1 2 3 4) ,*red-stroke*))
     ("oval" (lambda () (draw-oval 1 2 3 4 *red*)) `(:oval 1 2 3 4 ,*red-fill*))
     ("line" (lambda () (draw-line 1 2 3 4 *red-stroke*)) `(:line 1 2 3 4 ,*red-stroke*))
     ("line, a colour is a stroke of width 1" (lambda () (draw-line 1 2 3 4 *red*))
      `(:line 1 2 3 4 ,*red-stroke*))
     ("path"
      (lambda ()
        (draw-path (list (path-move 0 0) (path-line 10 0) (path-quad 15 5 10 10)
                         (path-cubic 8 12 2 12 0 10) (path-arc 0 0 10 10 180 90) (path-close))
                   *red* :fill-rule :evenodd))
      `(:path ((:move 0 0) (:line 10 0) (:quad 15 5 10 10) (:cubic 8 12 2 12 0 10)
               (:arc 0 0 10 10 180 90) (:close))
              :evenodd ,*red-fill*))
     ("path, segments written as data, the default fill rule"
      (lambda () (draw-path '((:move 0 0) (:line 4 0) (:line 4 4)) *red-stroke*))
      `(:path ((:move 0 0) (:line 4 0) (:line 4 4)) :nonzero ,*red-stroke*))
     ("text" (lambda () (draw-text "Hi" 5 6 (make-text-style)))
      `(:text "Hi" 5 6 ,*default-style* nil))
     ("text, a partial style and a wrap width" (lambda () (draw-text "Hi" 5 6 '() :width 80))
      `(:text "Hi" 5 6 ,*default-style* 80))
     ("image, a named asset" (lambda () (draw-image "logo.png" 1 2 30 40))
      '(:image "logo.png" 1 2 30 40 nil))
     ("image, a source rectangle"
      (lambda () (draw-image "logo.png" 1 2 30 40 :source-rect '(0 0 8 8)))
      '(:image "logo.png" 1 2 30 40 (0 0 8 8)))
     ("save" (lambda () (draw-save)) '(:save))
     ("restore" (lambda () (draw-restore)) '(:restore))
     ("translate" (lambda () (draw-translate 3 -4)) '(:translate 3 -4))
     ("scale, one factor" (lambda () (draw-scale 2)) '(:scale 2 2))
     ("scale, two factors" (lambda () (draw-scale 2 3)) '(:scale 2 3))
     ("rotate" (lambda () (draw-rotate 90)) '(:rotate 90))
     ("transform" (lambda () (draw-transform 1 0 0 1 5 6)) '(:transform 1 0 0 1 5 6))
     ("clip by a rectangle" (lambda () (draw-clip-rect 1 2 3 4)) '(:clip-rect 1 2 3 4))
     ("clip by a rounded rectangle" (lambda () (draw-clip-rounded-rect 1 2 30 40 3))
      '(:clip-rounded-rect 1 2 30 40 (3 3 3 3)))
     ("clip by a path"
      (lambda () (draw-clip-path (list (path-move 0 0) (path-line 4 0) (path-line 4 4) (path-close))))
      '(:clip-path ((:move 0 0) (:line 4 0) (:line 4 4) (:close)) :nonzero))
     ("clip by a path, even-odd"
      (lambda () (draw-clip-path '((:move 0 0) (:line 4 0) (:line 4 4)) :fill-rule :evenodd))
      '(:clip-path ((:move 0 0) (:line 4 0) (:line 4 4)) :evenodd))
     ("layer" (lambda () (draw-layer 1/2)) '(:layer 1/2))
     ("shadow of an operation: its shape without the paint"
      (lambda () (draw-shadow (draw-rounded-rect 1 2 30 40 5 *red*) *blue* :blur 6 :dx 1 :dy 2))
      '(:shadow (:rounded-rect 1 2 30 40 (5 5 5 5)) (:rgba 0 0 255 1) 6 1 2))
     ("shadow of a bare shape, the defaults"
      (lambda () (draw-shadow '(:rect 1 2 3 4) (make-theme-color 0 0 255 1/2)))
      '(:shadow (:rect 1 2 3 4) (:rgba 0 0 255 1/2) 0 0 0))
     ("shadow of an oval" (lambda () (draw-shadow (draw-oval 1 2 3 4 *red*) *blue* :blur 2))
      '(:shadow (:oval 1 2 3 4) (:rgba 0 0 255 1) 2 0 0))
     ("shadow of a path"
      (lambda () (draw-shadow (draw-path '((:move 0 0) (:line 4 0) (:line 4 4)) *red*) *blue*))
      '(:shadow (:path ((:move 0 0) (:line 4 0) (:line 4 4)) :nonzero) (:rgba 0 0 255 1) 0 0 0)))
  (ok (equal expected (funcall thunk)) what)
  (ok (equal (funcall thunk) (funcall thunk)) "equal arguments give EQUAL lists")
  (ok (let ((op (funcall thunk)))
        (validate-draw-list (case (first expected)
                              ((:save :layer) (list op '(:restore)))
                              (:restore (list '(:save) op))
                              (t (list op)))))
      "what a constructor returns is valid"))

(deftest draw-operations-are-fresh
  ;; A caller may keep and change what it gave: the operation does not share it.
  (let* ((radii (list 1 2 3 4))
         (dashes (list 4 2))
         (op (draw-rounded-rect 0 0 9 9 radii (make-stroke-paint *red* :dashes dashes))))
    (setf (first radii) 99 (first dashes) 99)
    (ok (equal '(1 2 3 4) (sixth op)))
    (ok (equal '(4 2) (getf (cddr (seventh op)) :dashes)))))

(deftest-parametrize draw-operation-refusals
    ((what thunk)
     ("rect of negative width" (lambda () (draw-rect 0 0 -1 1 *red*)))
     ("rect at a string" (lambda () (draw-rect "0" 0 1 1 *red*)))
     ("rect with a complex number" (lambda () (draw-rect #c(0 1) 0 1 1 *red*)))
     ("rect with no paint" (lambda () (draw-rect 0 0 1 1 nil)))
     ("rect with a keyword as the paint" (lambda () (draw-rect 0 0 1 1 :red)))
     ("rounded rect with three radii" (lambda () (draw-rounded-rect 0 0 9 9 '(1 2 3) *red*)))
     ("rounded rect with a negative radius" (lambda () (draw-rounded-rect 0 0 9 9 -1 *red*)))
     ("oval of negative height" (lambda () (draw-oval 0 0 1 -1 *red*)))
     ("line with a fill" (lambda () (draw-line 0 0 1 1 *red-fill*)))
     ("path with no segment" (lambda () (draw-path '() *red*)))
     ("path that does not start with a move" (lambda () (draw-path '((:line 1 1)) *red*)))
     ("path with an unknown segment" (lambda () (draw-path '((:move 0 0) (:curve 1 1)) *red*)))
     ("path with a segment of the wrong length"
      (lambda () (draw-path '((:move 0 0) (:quad 1 1 2)) *red*)))
     ("path with an unknown fill rule"
      (lambda () (draw-path '((:move 0 0) (:line 1 1)) *red* :fill-rule :winding)))
     ("a path segment at a string" (lambda () (path-line "1" 2)))
     ("an arc of negative width" (lambda () (path-arc 0 0 -1 1 0 90)))
     ("text that is not a string" (lambda () (draw-text :hi 0 0 (make-text-style))))
     ("text with a width of 0" (lambda () (draw-text "hi" 0 0 (make-text-style) :width 0)))
     ("text with a bad style" (lambda () (draw-text "hi" 0 0 '(:size -1))))
     ("image with no source" (lambda () (draw-image nil 0 0 1 1)))
     ("image with a source rectangle of three numbers"
      (lambda () (draw-image "a" 0 0 1 1 :source-rect '(0 0 1))))
     ("translate by a keyword" (lambda () (draw-translate :left 0)))
     ("rotate by a string" (lambda () (draw-rotate "90")))
     ("clip by a rectangle of negative size" (lambda () (draw-clip-rect 0 0 -1 1)))
     ("layer of opacity 2" (lambda () (draw-layer 2)))
     ("layer of negative opacity" (lambda () (draw-layer -1/2)))
     ("shadow of a line" (lambda () (draw-shadow (draw-line 0 0 1 1 *red*) *blue*)))
     ("shadow of a text" (lambda () (draw-shadow (draw-text "a" 0 0 '()) *blue*)))
     ("shadow with a negative blur" (lambda () (draw-shadow '(:rect 0 0 1 1) *blue* :blur -1)))
     ("shadow with no colour" (lambda () (draw-shadow '(:rect 0 0 1 1) nil))))
  (let ((c (%draw-refusal thunk)))
    (ok (typep c 'invalid-draw-list) what)
    (ok (and c (null (invalid-draw-list-index c))) "a constructor has no index to report")
    (ok (and c (stringp (invalid-draw-list-reason c))))))

;;; A list from outside

(defparameter *outside-list*
  '((:save)
    (:translate 10 10)
    (:clip-rect 0 0 100 50)
    (:rect 0 0 100 50 (:fill (:rgba 255 255 255 1) :blur 0))
    (:layer 1/2)
    (:text "Hi" 4 4 (:families ("sans-serif") :size 13 :weight 400 :slant :normal
                     :color (:rgba 0 0 0 1) :decoration nil :align :start :direction :ltr
                     :max-lines nil :ellipsis nil :locale nil :line-height nil)
     nil)
    (:restore)
    (:restore))
  "A draw list written by hand, as an agent or a file would give it.")

(deftest draw-list-validate
  (ok (eq *outside-list* (validate-draw-list *outside-list*)) "a valid list is returned as it is")
  (ok (null (validate-draw-list '())) "the empty list draws nothing and is valid")
  (ok (equal *outside-list*
             (list (draw-save) (draw-translate 10 10) (draw-clip-rect 0 0 100 50)
                   (draw-rect 0 0 100 50 (make-draw-color 255 255 255)) (draw-layer 1/2)
                   (draw-text "Hi" 4 4 (make-text-style)) (draw-restore) (draw-restore)))
      "the constructors give exactly the written form")
  (ok (equal *outside-list*
             (validate-draw-list
              (with-standard-io-syntax
                (read-from-string (prin1-to-string *outside-list*)))))
      "printed and read back, it is the same drawing")
  (ok (equal '((:image 42 0 0 1 1 nil)) (validate-draw-list '((:image 42 0 0 1 1 nil))))
      "an image source may be any object but NIL"))

(deftest-parametrize draw-list-refusals
    ((what draw-list index)
     ("a paint that is none" '((:rect 0 0 1 1 :red)) 0)
     ("an unknown operation" '((:save) (:fill-everything) (:restore)) 1)
     ("an operation that is a string" '("rect") 0)
     ("an operation headed by a symbol that is no keyword" '((rect 0 0 1 1)) 0)
     ("too few arguments" '((:translate 1)) 0)
     ("too many arguments" '((:save 1)) 0)
     ("a constructor's shorthand is not the canonical form: one radius"
      `((:rounded-rect 0 0 4 4 2 ,*red-fill*)) 0)
     ("not canonical: a colour where the paint goes" `((:rect 0 0 1 1 ,*red*)) 0)
     ("not canonical: a fill without its blur" '((:rect 0 0 1 1 (:fill (:rgba 0 0 0 1)))) 0)
     ("not canonical: a partial text style" '((:text "a" 0 0 (:size 10) nil)) 0)
     ("not canonical: scale with one factor" '((:scale 2)) 0)
     ("a bad value deep inside: a channel of 256"
      '((:save) (:restore) (:rect 0 0 1 1 (:fill (:rgba 256 0 0 1) :blur 0))) 2)
     ("a negative size" `((:oval 0 0 -1 1 ,*red-fill*)) 0)
     ("a path that does not start with a move" `((:path ((:line 1 1)) :nonzero ,*red-fill*)) 0)
     ("a shadow of a line" `((:shadow (:line 0 0 1 1) ,*red* 0 0 0)) 0)
     ("a restore with nothing open" '((:save) (:restore) (:restore)) 2)
     ("a restore first" '((:restore) (:save)) 0)
     ("a save that is never restored" '((:save) (:translate 1 1)) 0)
     ("a layer that is never restored" '((:layer 1/2)) 0)
     ("two open: the last one opened is reported" '((:save) (:save)) 1)
     ("a save open across a closed layer" '((:save) (:layer 1/2) (:restore)) 0)
     ("an improper list" '((:translate 1 1) . 5) nil)
     ("not a list" 42 nil)
     ("an improper operation" '((:translate 1 . 1)) 0))
  (let ((c (%draw-refusal (lambda () (validate-draw-list draw-list)))))
    (ok (typep c 'invalid-draw-list) what)
    (ok (and c (eql index (invalid-draw-list-index c))) "the index of the operation")
    (ok (and c (stringp (invalid-draw-list-reason c))))
    (ok (and c (or (null index)
                   (equal (nth index draw-list) (invalid-draw-list-operation c))))
        "the operation itself")))

(deftest draw-list-make
  (let ((a (draw-save)) (b (draw-rect 0 0 1 1 *red*)) (c (draw-restore)))
    (ok (equal (list a b c) (make-draw-list a b c)))
    (ok (equal (list a b c) (make-draw-list a (list b c))) "a list of operations is spliced")
    (ok (equal (list a b b c) (make-draw-list nil (list a (list b nil b)) nil c))
        "NIL is dropped, nesting is flattened")
    (ok (null (make-draw-list)))
    (ok (typep (%draw-refusal (lambda () (make-draw-list a b))) 'invalid-draw-list)
        "the result is validated: an open save is refused")
    (ok (typep (%draw-refusal (lambda () (make-draw-list a 5 c))) 'invalid-draw-list))))

;;; Bounds, placeholder, features

(deftest draw-operation-bounds-cases
  (let ((measurer (make-fixed-measurer)))
    (ok (equal '(1 2 3 4) (draw-operation-bounds (draw-rect 1 2 3 4 *red*))))
    (ok (equal '(1 2 30 40) (draw-operation-bounds (draw-rounded-rect 1 2 30 40 5 *red*))))
    (ok (equal '(1 2 3 4) (draw-operation-bounds (draw-oval 1 2 3 4 *red*))))
    (ok (equal '(0 5 10 15) (draw-operation-bounds (draw-line 10 20 0 5 *red*)))
        "a line: the box of its two ends, the stroke's width is not added")
    (ok (equal '(0 -5 20 15)
               (draw-operation-bounds
                (draw-path '((:move 0 0) (:cubic 5 -5 15 -5 20 0) (:line 10 10) (:close)) *red*)))
        "a path: the box of its points, control points included")
    (ok (equal '(0 0 10 8)
               (draw-operation-bounds (draw-path '((:move 5 4) (:arc 0 0 10 8 0 90)) *red*)))
        "an arc counts as its whole oval")
    (ok (equal '(5 7 15 15)
               (draw-operation-bounds (draw-text "abc" 5 7 (make-text-style :size 10))
                                      :measurer measurer))
        "text: the measurer's layout at the point")
    (ok (equal '(5 7 100 15)
               (draw-operation-bounds (draw-text "abc" 5 7 (make-text-style :size 10) :width 100)
                                      :measurer measurer))
        "wrapped text is as wide as its wrap width")
    (ok (equal '(5 7 20 30)
               (draw-operation-bounds (draw-text "ab cd" 5 7 (make-text-style :size 10) :width 20)
                                      :measurer measurer)))
    (ok (equal '(1 2 30 40) (draw-operation-bounds (draw-image "a" 1 2 30 40))))
    (ok (equal '(4 7 3 4) (draw-operation-bounds (draw-shadow '(:rect 1 2 3 4) *red* :blur 9
                                                                             :dx 3 :dy 5)))
        "a shadow: the shape moved by the offset; the blur is not added")
    (ok (null (draw-operation-bounds (draw-save))))
    (ok (null (draw-operation-bounds (draw-translate 1 1))))
    (ok (null (draw-operation-bounds (draw-clip-rect 1 2 3 4))))
    (ok (null (draw-operation-bounds (draw-layer 1/2))))))

(deftest draw-operation-placeholder-cases
  (let ((gradient (make-linear-gradient 0 0 1 0 (list (list 0 *blue*) (list 1 *red*))))
        (blue-stroke '(:stroke (:rgba 0 0 255 1) :width 1 :cap :butt :join :miter :miter-limit 4
                       :dashes nil :dash-offset 0 :blur 0)))
    (ok (equal `((:rect 1 2 3 4 ,*red-stroke*))
               (draw-operation-placeholder (draw-oval 1 2 3 4 (make-fill-paint *red* :blur 3))))
        "the outline of the bounds, in the operation's colour")
    (ok (equal `((:rect 0 5 10 15 ,blue-stroke))
               (draw-operation-placeholder
                (draw-line 10 20 0 5 (make-stroke-paint gradient :width 4))))
        "a gradient gives its first stop's colour")
    (ok (equal `((:rect 5 7 15 15 ,blue-stroke))
               (draw-operation-placeholder
                (draw-text "abc" 5 7 (make-text-style :size 10 :color *blue*))
                :measurer (make-fixed-measurer))))
    (ok (equal '((:rect 1 2 30 40 (:stroke (:rgba 128 128 128 1) :width 1 :cap :butt :join :miter
                                   :miter-limit 4 :dashes nil :dash-offset 0 :blur 0)))
               (draw-operation-placeholder (draw-image "a" 1 2 30 40)))
        "an image has no colour: mid grey")
    (ok (equal `((:rect 4 7 3 4 ,blue-stroke))
               (draw-operation-placeholder (draw-shadow '(:rect 1 2 3 4) *blue* :blur 9
                                                                                :dx 3 :dy 5))))
    (ok (equal '((:save)) (draw-operation-placeholder (draw-layer 1/2)))
        "a layer becomes a save, so its restore still has something to close")
    (ok (null (draw-operation-placeholder (draw-clip-rect 1 2 3 4))))
    (ok (null (draw-operation-placeholder (draw-rotate 30))))))

(deftest draw-operation-features-cases
  (let ((linear (make-linear-gradient 0 0 1 0 (list (list 0 *blue*) (list 1 *red*))))
        (radial (make-radial-gradient 0 0 1 (list (list 0 *blue*) (list 1 *red*)))))
    (ok (equal '(:rect) (draw-operation-features (draw-rect 0 0 1 1 *red*))))
    (ok (equal '(:line :linear-gradient :dashes :blur)
               (draw-operation-features
                (draw-line 0 0 1 1 (make-stroke-paint linear :blur 2 :dashes '(1 1))))))
    (ok (equal '(:oval :radial-gradient) (draw-operation-features (draw-oval 0 0 1 1 radial))))
    (ok (equal '(:path :blur)
               (draw-operation-features
                (draw-path '((:move 0 0) (:line 1 1)) (make-fill-paint *red* :blur 1)))))
    (ok (equal '(:shadow :blur) (draw-operation-features (draw-shadow '(:rect 0 0 1 1) *red* :blur 2))))
    (ok (equal '(:shadow) (draw-operation-features (draw-shadow '(:rect 0 0 1 1) *red*))))
    (ok (equal '(:text) (draw-operation-features (draw-text "a" 0 0 '()))))
    (ok (equal '(:layer) (draw-operation-features (draw-layer 1/2))))
    (ok (equal '(:clip-path)
               (draw-operation-features (draw-clip-path '((:move 0 0) (:line 1 1))))))))

(deftest draw-exports
  (dolist (name '("MAKE-DRAW-COLOR" "ENSURE-DRAW-COLOR"
                  "MAKE-FILL-PAINT" "MAKE-STROKE-PAINT" "MAKE-LINEAR-GRADIENT"
                  "MAKE-RADIAL-GRADIENT" "ENSURE-PAINT"
                  "MAKE-TEXT-STYLE" "VALIDATE-TEXT-STYLE"
                  "PATH-MOVE" "PATH-LINE" "PATH-QUAD" "PATH-CUBIC" "PATH-ARC" "PATH-CLOSE"
                  "DRAW-RECT" "DRAW-ROUNDED-RECT" "DRAW-OVAL" "DRAW-LINE" "DRAW-PATH" "DRAW-TEXT"
                  "DRAW-IMAGE" "DRAW-SAVE" "DRAW-RESTORE" "DRAW-TRANSLATE" "DRAW-SCALE"
                  "DRAW-ROTATE" "DRAW-TRANSFORM" "DRAW-CLIP-RECT" "DRAW-CLIP-ROUNDED-RECT"
                  "DRAW-CLIP-PATH" "DRAW-LAYER" "DRAW-SHADOW"
                  "MAKE-DRAW-LIST" "VALIDATE-DRAW-LIST"
                  "INVALID-DRAW-LIST" "INVALID-DRAW-LIST-INDEX" "INVALID-DRAW-LIST-OPERATION"
                  "INVALID-DRAW-LIST-REASON"
                  "DRAW-OPERATION-BOUNDS" "DRAW-OPERATION-PLACEHOLDER" "DRAW-OPERATION-FEATURES"
                  "TEXT-MEASURER" "MEASURER-CAPABILITIES" "MEASURER-SUPPORTS-P" "LAYOUT-TEXT"
                  "TEXT-LAYOUT" "TEXT-LAYOUT-STRING" "TEXT-LAYOUT-STYLE" "TEXT-LAYOUT-WRAP-WIDTH"
                  "TEXT-LAYOUT-MEASURER" "TEXT-LAYOUT-WIDTH" "TEXT-LAYOUT-HEIGHT"
                  "TEXT-LAYOUT-BASELINE" "TEXT-LAYOUT-LINES" "TEXT-INDEX-BOX" "TEXT-INDEX-AT"
                  "TEXT-WORD-RANGE" "RELEASE-TEXT-LAYOUT" "WITH-TEXT-LAYOUT"
                  "TEXT-MEASUREMENT-UNSUPPORTED" "TEXT-MEASUREMENT-UNSUPPORTED-CAPABILITY"
                  "TEXT-MEASUREMENT-UNSUPPORTED-MEASURER"
                  "FIXED-MEASURER" "MAKE-FIXED-MEASURER" "FIXED-MEASURER-ADVANCE"
                  "FIXED-MEASURER-LINE-HEIGHT" "FIXED-MEASURER-ASCENT"
                  "STRING-INDEX-UTF-16-OFFSET" "UTF-16-OFFSET-STRING-INDEX"
                  "DRAW-RENDERER" "RENDER-DRAW-LIST" "RENDERER-MEASURER"
                  "RENDERER-UNSUPPORTED-FEATURES" "RESOLVE-DRAW-LIST" "RENDER-UNSUPPORTED"
                  "UNSUPPORTED-DRAW-OPERATION" "UNSUPPORTED-DRAW-OPERATION-OPERATION"
                  "UNSUPPORTED-DRAW-OPERATION-INDEX" "UNSUPPORTED-DRAW-OPERATION-RENDERER"
                  "UNSUPPORTED-DRAW-OPERATION-FEATURE" "SKIP-OPERATION" "USE-PLACEHOLDER"
                  "RECORDING-RENDERER" "MAKE-RECORDING-RENDERER" "RECORDING-RENDERER-CALLS"
                  "RECORDING-RENDERER-OPERATIONS" "RESET-RECORDING-RENDERER"
                  "DRAW-CONFORMANCE-CASES" "RUN-DRAW-CONFORMANCE" "JUDGE-DRAW-PROBE"
                  "DRAW-PROBE-FACTS" "DRAW-JUDGE-PROGRAM"
                  "MEASURER-CONFORMANCE-SAMPLES" "RUN-MEASURER-CONFORMANCE"
                  "CHART-DRAW-LIST" "CHART-DRAW-PARTS"
                  "NICE-TICKS" "LOG-TICKS" "TIME-TICKS" "FORMAT-NUMBER" "FORMAT-TICK"
                  "FORMAT-LOG-TICK" "FORMAT-TIME-TICK" "FORMAT-TIME"))
    (ok (eq :external (nth-value 1 (find-symbol name :canvas-protocol))) name))
  (ok (null (intersection (let (all) (do-external-symbols (s :canvas-protocol all) (push (symbol-name s) all)))
                          (let (all) (do-external-symbols (s :rove all) (push (symbol-name s) all)))
                          :test #'string=))
      "no export has the name of a Rove export: a test package may use both"))
