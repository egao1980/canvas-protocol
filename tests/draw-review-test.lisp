(in-package #:canvas-protocol/tests)

;;; 0.12.0 (canvas-protocol#40): what an independent review of the draw lists found. The number
;;; before a group is the review's.

(defun %outcome (thunk)
  "What a call of THUNK comes to: :RETURNED, :CANVAS-ERROR, :TYPE-ERROR, or the type of any
other serious condition. On SBCL a call that has not returned after 5 seconds is a timeout."
  (flet ((call () (setf *draw-sink* (funcall thunk)) :returned))
    (handler-case (progn #+sbcl (sb-ext:with-timeout 5 (call))
                         #-sbcl (call))
      (canvas-error () :canvas-error)
      (type-error () :type-error)
      (serious-condition (c) (type-of c)))))

(defun %conses (tree)
  "Every cons of TREE."
  (loop for rest on tree
        collect rest
        when (consp (car rest)) append (%conses (car rest))))

(defun %shares-p (a b)
  "T when some cons is part of both trees."
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (cons (%conses a)) (setf (gethash cons seen) t))
    (and (some (lambda (cons) (gethash cons seen)) (%conses b)) t)))

;;; 3: a feature on some kinds only

(defclass declaring-renderer (draw-renderer)
  ((features :initarg :features :reader renderer-unsupported-features))
  (:documentation "A renderer of someone else's: it declares FEATURES and nothing checks them early."))

(deftest unsupported-feature-on-some-kinds
  (let* ((dashed (make-stroke-paint *red* :dashes '(2 2)))
         (scene (list (draw-line 0 0 9 9 dashed) (draw-rect 0 0 5 5 dashed)
                      (draw-rect 0 0 5 5 *red*)))
         (some-kinds '((:dashes :rect :rounded-rect :oval :path))))
    (multiple-value-bind (drawn seen)
        (%render-choosing (make-recording-renderer :unsupported some-kinds) scene 'skip-operation)
      (ok (equal '((1 :dashes t t)) seen) "the dashed rect alone is refused, for its dashes")
      (ok (equal (list (first scene) (third scene)) drawn)))
    (multiple-value-bind (drawn seen)
        (%render-choosing (make-recording-renderer :unsupported '(:dashes)) scene 'skip-operation)
      (ok (equal '((0 :dashes t t) (1 :dashes t t)) seen) "a bare keyword means every kind")
      (ok (equal (list (third scene)) drawn)))
    (ok (equal '(0 1)
               (mapcar #'first
                       (nth-value 1 (%render-choosing
                                     (make-recording-renderer
                                      :unsupported '((:dashes :line) (:dashes :rect)))
                                     scene 'skip-operation))))
        "several entries add up")
    (ok (equal some-kinds
               (renderer-unsupported-features (make-recording-renderer :unsupported some-kinds))))))

(deftest-parametrize unsupported-entry-refusals
    ((what entry)
     ("a name that is no feature" :dash)
     ("a string" "dashes")
     ("a number" 5)
     ("NIL" nil)
     ("a feature on no kind" '(:dashes))
     ("a dotted entry" '(:dashes . :rect))
     ("an unknown kind" '(:dashes :rectangle))
     ("a paint feature for a kind" '(:dashes :blur))
     ("an unknown feature on a kind" '(:dash :rect)))
  (ok (eq :canvas-error (%outcome (lambda () (make-recording-renderer :unsupported (list entry)))))
      (format nil "the recording renderer refuses ~A" what))
  (ok (eq :canvas-error
          (%outcome (lambda ()
                      (resolve-draw-list
                       (make-instance 'declaring-renderer :features (list :blur entry)) '()))))
      "and RESOLVE-DRAW-LIST refuses it from any renderer, whatever the list"))

(deftest unsupported-features-are-a-list
  (ok (eq :canvas-error (%outcome (lambda () (make-recording-renderer :unsupported :dashes))))))

;;; 4: conformance of a measurer never wraps narrower than one cluster

(defclass engine-measurer (text-measurer)
  ((defect :initarg :defect :initform nil :reader %engine-defect)
   (wraps :initform '() :accessor %engine-wraps
          :documentation "(string . width) of every layout that wrapped."))
  (:documentation "A measurer as a text engine is: an emoji of several characters is 5/4 of the
size wide, any other cluster 1/2, and a cluster wider than the wrap width is broken into its
characters, one a line, which stick out. DEFECT is a true fault at every width."))

(defclass engine-layout (text-layout)
  ((pieces :initarg :pieces :reader %engine-pieces
           :documentation "(start end line x width), in the order of the text.")))

(defun %engine-clusters (string)
  "(start end) of each grapheme cluster: the fixed measurer has one box for each."
  (with-text-layout (layout (make-fixed-measurer) string (make-text-style))
    (let ((starts (loop for index below (length string)
                        for before = nil then box
                        for box = (values (text-index-box layout index))
                        unless (equal box before) collect index)))
      (loop for (start next) on starts collect (list start (or next (length string)))))))

(defmethod measurer-capabilities ((m engine-measurer)) '(:cluster-boxes))

(defmethod layout-text ((m engine-measurer) string style width)
  (when width (push (cons string width) (%engine-wraps m)))
  (let ((pieces '()) (line 0) (x 0) (size (getf style :size)))
    (loop for (start end) in (%engine-clusters string)
          for advance = (* size (if (= 1 (- end start)) 1/2 5/4))
          for broken = (and width (< width advance))
          do (loop for (from to) in (if broken
                                        (loop for i from start below end collect (list i (1+ i)))
                                        (list (list start end)))
                   do (when (and width (plusp x) (< width (+ x advance)))
                        (incf line)
                        (setf x 0))
                      (push (list from to line x advance) pieces)
                      (incf x advance)))
    (make-instance 'engine-layout :measurer m :string string :style style :wrap-width width
                                  :pieces (nreverse pieces))))

(defun %engine-line-height (layout) (* 3/2 (getf (text-layout-style layout) :size)))

(defun %engine-lines (layout)
  (1+ (reduce #'max (%engine-pieces layout) :key #'third :initial-value 0)))

(defmethod text-layout-width ((l engine-layout))
  (let ((widest (loop for (nil nil nil x width) in (%engine-pieces l) maximize (+ x width))))
    (min widest (or (text-layout-wrap-width l) widest))))

(defmethod text-layout-height ((l engine-layout))
  (* (%engine-lines l) (%engine-line-height l)))

(defmethod text-layout-baseline ((l engine-layout)) (getf (text-layout-style l) :size))

(defmethod text-layout-lines ((l engine-layout))
  (let* ((defect (%engine-defect (text-layout-measurer l)))
         (height (%engine-line-height l))
         (lines (loop for line below (%engine-lines l)
                      for pieces = (remove line (%engine-pieces l) :key #'third :test-not #'eql)
                      for (nil end nil x width) = (first (last pieces))
                      collect (list :start (first (first pieces)) :end end :x 0
                                    :y (* line height) :width (+ x width) :height height
                                    :baseline (+ (* line height) (text-layout-baseline l))))))
    (cond ((and (eq defect :gap) (rest lines))
           (list* (list* :start 1 (cddr (first lines))) (rest lines)))
          ((and (eq defect :fewer) (< 3 (length lines)))
           (list (list* :start 0 :end (length (text-layout-string l)) (cddddr (first lines)))))
          (t lines))))

(defmethod text-index-box ((l engine-layout) index)
  (check-type index (integer 0))
  (let* ((length (length (text-layout-string l)))
         (piece (if (= index length)
                    (first (last (%engine-pieces l)))
                    (find-if (lambda (piece) (< -1 (- index (first piece))
                                                (- (second piece) (first piece))))
                             (%engine-pieces l)))))
    (unless piece (error 'type-error :datum index :expected-type `(integer 0 ,length)))
    (destructuring-bind (start end line x width) piece
      (declare (ignore start end))
      (let ((height (%engine-line-height l))
            (shift (if (and (text-layout-wrap-width l)
                            (eq :outside (%engine-defect (text-layout-measurer l))))
                       (text-layout-wrap-width l)
                       0)))
        (values (if (= index length)
                    (list (+ x width) (* line height) 0 height)
                    (list (+ x shift) (* line height) width height))
                :ltr)))))

(defun %wraps-hold-a-cluster-p (measurer)
  "Every wrap width MEASURER was given, at the size 13, held the widest cluster of its text."
  (loop for (string . width) in (%engine-wraps measurer)
        always (<= (loop for (start end) in (%engine-clusters string)
                         maximize (* 13 (if (= 1 (- end start)) 1/2 5/4)))
                   width)))

(deftest measurer-conformance-wraps-no-cluster-apart
  (let ((engine (make-instance 'engine-measurer)))
    (ok (null (run-measurer-conformance engine))
        "a measurer that breaks inside a cluster only when it has less room than one conforms")
    (ok (%wraps-hold-a-cluster-p engine))
    (ok (= 9 (length (remove-duplicates (mapcar #'car (%engine-wraps engine)) :test #'equal)))
        "every sample is still wrapped")))

(deftest-parametrize measurer-conformance-catches-at-legal-widths
    ((defect property samples)
     (:gap :lines-partition '(:latin :emoji-family :emoji-flag))
     (:fewer :narrower-not-fewer '(:latin))
     (:outside :boxes-inside '(:latin :emoji-family :emoji-flag)))
  (let* ((engine (make-instance 'engine-measurer :defect defect))
         (failures (run-measurer-conformance engine)))
    (ok (equal (list property)
               (remove-duplicates (mapcar (lambda (f) (getf f :property)) failures)))
        "the defect fails its own property and no other")
    (ok (subsetp samples (mapcar (lambda (f) (getf f :sample)) failures)))
    (ok (%wraps-hold-a-cluster-p engine) "at widths that hold a cluster")))

;;; 1 and 12: what a pixel function may answer

(defparameter *white-probes*
  '((:rule :solid :at (0 0) :color (255 255 255))
    (:rule :mix :at (0 0) :from (255 255 255) :to (255 255 255) :amount 1/2)
    (:rule :between :at (0 0) :from (0 0 0) :to (255 255 255))
    (:rule :ordered :points ((0 0) (1 0)) :channel :red :direction :increasing)
    (:rule :ink :rect (0 0 2 2) :background (0 0 0) :expect :some)
    (:rule :ink :rect (0 0 2 2) :background (255 255 255) :expect :none))
  "One probe a rule. A white picture passes all but the ordered one.")

(defun %verdict (probe pixels)
  "(accepted-p refusals), or (:signalled type)."
  (handler-case (%judge probe pixels)
    (error (c) (list :signalled (type-of c)))))

(deftest-parametrize judge-refuses-what-is-no-pixel
    ((what channels)
     ("no alpha" '(255 255 255))
     ("one channel" '(255))
     ("no value" '())
     ("NIL" '(nil))
     ("a list for the channels" '((255 255 255 255)))
     ("NIL for the alpha" '(255 255 255 nil))
     ("a string" '("255" 255 255 255))
     ("a float" '(255.0 255 255 255))
     ("a ratio" '(509/2 255 255 255))
     ("one above the bytes" '(256 255 255 255))
     ("one below the bytes" '(255 -1 255 255))
     ("an alpha above the bytes" '(255 255 255 256)))
  (let ((pixels (lambda (x y) (declare (ignore x y)) (values-list channels))))
    (dolist (probe *white-probes*)
      (destructuring-bind (accepted refusals) (%verdict probe pixels)
        (ok (and (null accepted)
                 (equal '(:four-bytes) (mapcar (lambda (r) (getf r :why)) refusals)))
            (format nil "~A: a ~(~A~) probe refuses it, and says why" what (getf probe :rule)))))))

(deftest judge-says-which-pixel-is-none
  (ok (equal '(nil ((:sample 0 :channel :bytes :value 3 :low 4 :high 4 :why :four-bytes)))
             (%verdict (first *white-probes*)
                       (lambda (x y) (declare (ignore x y)) (values 255 255 255))))
      "how many of the four channels are integers from 0 to 255, and how many must be")
  (let ((broken-at-1 (lambda (x y) (declare (ignore y))
                       (if (= x 1) (values 9 0 nil 300) (values 0 0 0 255)))))
    (ok (equal '(nil ((:sample 1 :channel :bytes :value 2 :low 4 :high 4 :why :four-bytes)))
               (%verdict '(:rule :ordered :points ((0 0) (1 0) (2 0)) :channel :red
                           :direction :increasing)
                         broken-at-1))
        "the sample is the point")
    (ok (equal '(nil ((:sample 3 :channel :bytes :value 2 :low 4 :high 4 :why :four-bytes)))
               (%verdict '(:rule :ink :rect (0 5 2 2) :background (0 0 0) :expect :none)
                         (lambda (x y) (if (= y 6) (funcall broken-at-1 x y) (values 0 0 0 255)))))
        "in a rectangle, the first such pixel, counted row by row")
    (let ((facts (handler-case (draw-probe-facts '(:rule :solid :at (1 0) :color (9 0 0)) broken-at-1)
                   (error () '()))))
      (ok (typep (ignore-errors
                  (logic-protocol:explain (draw-judge-program)
                                          '(:refused 0 0 :bytes 2 4 4 :four-bytes) :assume facts))
                 'logic-protocol:proof)
          "the refusal is derived like every other"))))

(deftest run-draw-conformance-needs-an-alpha
  (let ((failures (run-draw-conformance
                   (lambda (draw-list width height)
                     (let ((pixels (oracle-render draw-list width height)))
                       (lambda (x y)
                         (multiple-value-bind (r g b) (funcall pixels x y) (values r g b))))))))
    (ok (equal *conformance-case-names* (%failing-cases failures))
        "the right picture without its alpha fails every case")
    (ok (every (lambda (f) (equal '(:four-bytes)
                                  (mapcar (lambda (r) (getf r :why)) (getf f :refusals))))
               failures)
        "for that reason alone")))

;;; 5 and 10: nothing shared

(deftest draw-conformance-cases-share-nothing
  (ok (not (%shares-p (draw-conformance-cases) (draw-conformance-cases)))
      "a case may be changed in place: the next call has its own"))

(deftest make-draw-list-copies
  (let* ((source (list :texture 1))
         (rect (draw-rect 0 0 1 1 *red*))
         (image (draw-image source 0 0 1 1))
         (drawing (make-draw-list rect (list image))))
    (ok (equal (list rect image) drawing))
    (ok (not (%shares-p (list rect) drawing)))
    (setf (fourth rect) 99)
    (ok (eql 1 (fourth (first drawing))) "the list does not change with what it was made of")
    (ok (eq source (second (second drawing))) "an image's source is the renderer's own object")))

(deftest recording-is-a-copy
  (let* ((r (make-recording-renderer))
         (given (list (draw-rect 0 0 1 1 *red*) (draw-rect 0 0 2 2 *red*)))
         (reference (copy-tree given))
         (drawn (render-draw-list r given :window)))
    (setf (fourth (first given)) 99 (cdr given) nil)
    (setf (fourth (first drawn)) 98)
    (ok (equal reference (recording-renderer-operations r)))
    (ok (equal (list (list :window reference)) (recording-renderer-calls r)))
    (setf (fourth (first (recording-renderer-operations r))) 97
          (fourth (first (second (first (recording-renderer-calls r))))) 96)
    (ok (and (equal reference (recording-renderer-operations r))
             (equal (list (list :window reference)) (recording-renderer-calls r)))
        "what the readers answer is the caller's"))
  (let* ((features (list :blur))
         (r (make-recording-renderer :unsupported features)))
    (setf (first features) :rect)
    (ok (equal '(:blur) (renderer-unsupported-features r)))))

;;; 7 and 11: bad input is a condition of the protocol

(deftest-parametrize draw-constructor-key-refusals
    ((what constructor arguments)
     ("a text style, unknown key" #'make-text-style '(:bogus 1))
     ("a text style, odd" #'make-text-style '(:size))
     ("a text style, no keyword" #'make-text-style '("size" 1))
     ("a fill, a stroke's key" #'make-fill-paint '((:rgba 0 0 0 1) :width 2))
     ("a fill, odd" #'make-fill-paint '((:rgba 0 0 0 1) :blur))
     ("a stroke, unknown key" #'make-stroke-paint '((:rgba 0 0 0 1) :colour 2))
     ("a stroke, odd" #'make-stroke-paint '((:rgba 0 0 0 1) :width 2 :cap))
     ("a path, unknown key" #'draw-path '(((:move 0 0)) (:rgba 0 0 0 1) :rule :evenodd))
     ("a path, odd" #'draw-path '(((:move 0 0)) (:rgba 0 0 0 1) :fill-rule))
     ("a text, unknown key" #'draw-text '("a" 0 0 () :height 2))
     ("a text, odd" #'draw-text '("a" 0 0 () :width))
     ("an image, unknown key" #'draw-image '("a" 0 0 1 1 :source (0 0 1 1)))
     ("an image, odd" #'draw-image '("a" 0 0 1 1 :source-rect))
     ("a shadow, unknown key" #'draw-shadow '((:rect 0 0 1 1) (:rgba 0 0 0 1) :spread 1))
     ("a shadow, odd" #'draw-shadow '((:rect 0 0 1 1) (:rgba 0 0 0 1) :blur))
     ("a clip path, unknown key" #'draw-clip-path '(((:move 0 0)) :rule :evenodd))
     ("a clip path, odd" #'draw-clip-path '(((:move 0 0)) :fill-rule)))
  (ok (eq :canvas-error (%outcome (lambda () (apply constructor arguments)))) what)
  (ok (typep (handler-case (%draw-refusal (lambda () (apply constructor arguments)))
               (error () nil))
             'invalid-draw-list)
      "it is INVALID-DRAW-LIST"))

(deftest-parametrize draw-operation-reader-refusals
    ((what operation)
     ("a number" 5)
     ("NIL" nil)
     ("an unknown kind" '(:bogus 1))
     ("too few parts" '(:rect 0 0))
     ("no paint" '(:rect 0 0 1 1))
     ("a dotted operation" '(:rect 0 0 1 . 1))
     ("a state operation with too many parts" '(:save 1)))
  (ok (equal '(:canvas-error :canvas-error :canvas-error)
             (mapcar (lambda (reader) (%outcome (lambda () (funcall reader operation))))
                     (list #'draw-operation-features #'draw-operation-bounds
                           #'draw-operation-placeholder)))
      (format nil "features, bounds and placeholder refuse ~A" what)))

(deftest-parametrize draw-reader-measurer-refusals
    ((reader) (#'draw-operation-bounds) (#'draw-operation-placeholder))
  (ok (eq :type-error
          (%outcome (lambda () (funcall reader (draw-text "a" 0 0 '()) :measurer nil))))))

(deftest-parametrize judge-probe-refusals
    ((what probe)
     ("a number" 5)
     ("an odd list" '(:rule :solid :at (0 0) :color (255 255 255) :id))
     ("no point" '(:rule :solid :color (255 255 255)))
     ("a point of one number" '(:rule :solid :at (0) :color (255 255 255)))
     ("a point between pixels" '(:rule :solid :at (1/2 0) :color (255 255 255)))
     ("no colour" '(:rule :solid :at (0 0)))
     ("a colour of two channels" '(:rule :solid :at (0 0) :color (255 255)))
     ("a draw colour" '(:rule :solid :at (0 0) :color (:rgba 255 255 255 1)))
     ("a mix without an amount" '(:rule :mix :at (0 0) :from (255 255 255) :to (0 0 0)))
     ("a mix past its end" '(:rule :mix :at (0 0) :from (0 0 0) :to (255 255 255) :amount 2))
     ("a between with one end" '(:rule :between :at (0 0) :from (255 255 255)))
     ("no points in order" '(:rule :ordered :points () :channel :red :direction :increasing))
     ("one point in order"
      '(:rule :ordered :points ((0 0)) :channel :red :direction :increasing))
     ("an unknown channel"
      '(:rule :ordered :points ((0 0) (1 0)) :channel :cyan :direction :increasing))
     ("an unknown direction"
      '(:rule :ordered :points ((0 0) (1 0)) :channel :red :direction :upwards))
     ("an unknown expectation"
      '(:rule :ink :rect (0 0 2 2) :background (255 255 255) :expect :typo))
     ("ink without a background" '(:rule :ink :rect (0 0 2 2) :expect :none))
     ("a rectangle of three numbers"
      '(:rule :ink :rect (0 0 2) :background (255 255 255) :expect :none))
     ("a rectangle of negative width"
      '(:rule :ink :rect (0 0 -2 2) :background (255 255 255) :expect :none)))
  (ok (eq :canvas-error
          (%outcome (lambda () (judge-draw-probe probe (%constant-pixels 255 255 255)))))
      (format nil "a malformed probe: ~A" what)))

(deftest-parametrize chart-draw-argument-refusals
    ((what arguments)
     ("no theme" (list (%line-chart) :theme nil))
     ("no measurer" (list (%line-chart) :measurer nil))
     ("no chart" (list 5)))
  (dolist (function (list #'chart-draw-list #'chart-draw-parts))
    (ok (eq :type-error (%outcome (lambda () (apply function arguments)))) what)))

;;; 8: a renderer that cannot draw a shape gets no shadow of it

(deftest unsupported-shape-of-a-shadow
  (let* ((path (draw-shadow '(:path ((:move 0 0) (:line 4 6)) :nonzero) *red* :blur 1 :dx 1))
         (rounded (draw-shadow '(:rounded-rect 0 0 4 4 1) *red*))
         (rect (draw-shadow '(:rect 0 0 4 4) *red*))
         (scene (list path rounded rect))
         (r (make-recording-renderer :unsupported '(:path :rounded-rect))))
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'skip-operation)
      (ok (equal '((0 :path t t) (1 :rounded-rect t t)) seen) "the feature is the shape's kind")
      (ok (equal (list rect) drawn)))
    (ok (equal `((:rect 1 0 4 6 ,*red-stroke*) (:rect 0 0 4 4 ,*red-stroke*) ,rect)
               (%render-choosing r scene 'use-placeholder)))
    (ok (equal '(0)
               (mapcar #'first
                       (nth-value 1 (%render-choosing
                                     (make-recording-renderer :unsupported '((:path :shadow)))
                                     (list path (draw-path '((:move 0 0) (:line 4 6)) *red*))
                                     'skip-operation))))
        "(:path :shadow) is a path as a shadow's shape, and no other path")
    (ok (equal (list path)
               (%render-choosing (make-recording-renderer :unsupported '((:path :path)))
                                 (list path) 'skip-operation))
        "(:path :path) leaves the shadows")))

;;; 9: what is drawn instead

(deftest placeholder-a-renderer-cannot-draw
  (let ((scene (list (draw-layer 1/2) (draw-oval 0 0 4 4 *red*) (draw-restore))))
    (ok (equal '((:save) (:restore))
               (%render-choosing (make-recording-renderer :unsupported '(:rect :oval :layer))
                                 scene 'use-placeholder))
        "no outline for a renderer without rects; the layer keeps its save")
    (ok (equal `((:layer 1/2) (:rect 0 0 4 4 ,*red-stroke*) (:restore))
               (%render-choosing (make-recording-renderer :unsupported '(:oval (:rect :shadow)))
                                 scene 'use-placeholder))
        "an entry for other kinds does not count")
    (ok (null (handler-bind ((unsupported-draw-operation
                               (lambda (c) (invoke-restart (find-restart 'use-placeholder c)))))
                (render-unsupported (make-recording-renderer :unsupported '(:rect))
                                    (draw-oval 0 0 4 4 *red*) 0)))
        "also when a renderer calls RENDER-UNSUPPORTED itself")))

(deftest unsupported-clip-keeps-a-clip
  (let* ((triangle '((:move 1 2) (:line 5 2) (:line 1 8)))
         (rect (draw-rect 0 0 100 100 *red*))
         (scene (list (draw-save) (draw-clip-path triangle)
                      (draw-clip-rounded-rect 0 0 4 4 1) rect (draw-restore))))
    (flet ((drawn (restart &rest unsupported)
             (%render-choosing (make-recording-renderer :unsupported unsupported) scene restart)))
      (ok (equal `((:save) (:clip-rect 1 2 4 6) (:clip-rect 0 0 4 4) ,rect (:restore))
                 (drawn 'use-placeholder :clip-path :clip-rounded-rect))
          "the clip becomes its bounds: nothing is drawn outside them")
      (ok (equal `((:save) (:clip-rounded-rect 0 0 4 4 (1 1 1 1)) ,rect (:restore))
                 (drawn 'use-placeholder :clip-path :clip-rect))
          "no clip in a kind the renderer lacks either")
      (ok (equal `((:save) ,rect (:restore)) (drawn 'skip-operation :clip-path :clip-rounded-rect))
          "SKIP-OPERATION leaves it out, as it says"))))

;;; 13: lists that do not end

(defun %circular (&rest items)
  (let ((items (copy-list items)))
    (setf (cdr (last items)) items)
    items))

(deftest draw-lists-that-do-not-end
  (flet ((refused (value &optional (function #'validate-draw-list))
           (%outcome (lambda () (funcall function value)))))
    (ok (eq :canvas-error (refused (%circular (draw-save) (draw-restore)))) "a circular list")
    (ok (eq :canvas-error (refused (%circular (draw-save)))) "a circle of one")
    (ok (eq :canvas-error (refused (list* (draw-save) (%circular (draw-restore)))))
        "a circle after a head")
    (ok (eq :canvas-error (refused (list* (draw-save) (draw-restore) :end))) "a dotted list")
    (ok (eq :canvas-error (refused (list (%circular :rect 0 0 1 1)))) "a circular operation")
    (ok (eq :canvas-error (refused (list (list :clip-path (%circular (path-move 0 0)) :nonzero))))
        "a circular part")
    (ok (eq :canvas-error (refused (%circular :size 1) #'validate-text-style)))
    (ok (eq :canvas-error (refused (%circular (draw-rotate 1)) #'make-draw-list)))
    (ok (eq :canvas-error (refused (let ((inside (list nil))) (setf (first inside) inside))
                                   #'make-draw-list))
        "a list that holds itself")
    (ok (eq :returned
            (%outcome (lambda ()
                        (princ-to-string
                         (%draw-refusal (lambda () (validate-draw-list (%circular (draw-save)))))))))
        "the report ends too")))
