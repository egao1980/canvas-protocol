(in-package #:canvas-protocol/tests)

;;; 0.12.0 (canvas-protocol#40): the renderer generic, the condition for an
;;; operation a renderer cannot draw with its two restarts, and the recording
;;; renderer that tests of drawn widgets use instead of a backend.

(defun %scene ()
  (list (draw-save)
        (draw-shadow '(:rect 4 4 20 10) *blue* :blur 3 :dy 2)
        (draw-rect 4 4 20 10 *red*)
        (draw-text "abc" 6 6 (make-text-style :size 10))
        (draw-restore)))

(defun %render-choosing (renderer draw-list restart)
  "Render DRAW-LIST, answering every UNSUPPORTED-DRAW-OPERATION with RESTART.
-> the result and the conditions seen, as (index feature restarts-found)."
  (let ((seen '()))
    (values
     (handler-bind ((unsupported-draw-operation
                      (lambda (c)
                        (push (list (unsupported-draw-operation-index c)
                                    (unsupported-draw-operation-feature c)
                                    (and (find-restart 'skip-operation c) t)
                                    (and (find-restart 'use-placeholder c) t))
                              seen)
                        (invoke-restart (find-restart restart c)))))
       (render-draw-list renderer draw-list :target))
     (nreverse seen))))

(deftest recording-renderer-records
  (let ((r (make-recording-renderer))
        (scene (%scene)))
    (ok (typep r 'recording-renderer))
    (ok (typep r 'draw-renderer))
    (ok (typep (renderer-measurer r) 'fixed-measurer) "it measures with the fixed measurer")
    (ok (null (renderer-unsupported-features r)))
    (ok (null (recording-renderer-calls r)))
    (ok (equal scene (render-draw-list r scene :window)) "it answers what it drew")
    (ok (equal (list (list :window scene)) (recording-renderer-calls r)))
    (ok (equal scene (recording-renderer-operations r)))
    (ok (equal '((:rect 0 0 1 1 (:fill (:rgba 255 0 0 1) :blur 0)))
               (render-draw-list r (list (draw-rect 0 0 1 1 *red*)) "another target" :scale 2))
        "keys a renderer does not know are allowed")
    (ok (equal '(:window "another target") (mapcar #'first (recording-renderer-calls r)))
        "calls in the order they were made, each with its target")
    (ok (equal (append scene (list (draw-rect 0 0 1 1 *red*))) (recording-renderer-operations r))
        "the operations of every call, in order")
    (ok (eq r (reset-recording-renderer r)))
    (ok (and (null (recording-renderer-calls r)) (null (recording-renderer-operations r))))
    (ok (null (render-draw-list r '() :window)) "the empty list is a drawing")
    (ok (equal '((:window nil)) (recording-renderer-calls r))))
  (let ((m (make-fixed-measurer :advance 1)))
    (ok (eq m (renderer-measurer (make-recording-renderer :measurer m))))))

(deftest recording-renderer-validates
  (let ((r (make-recording-renderer)))
    (ok (signals (setf *draw-sink* (render-draw-list r '((:restore)) :window)) 'invalid-draw-list))
    (ok (signals (setf *draw-sink* (render-draw-list r '((:rect 0 0 1 1 :red)) :window))
            'invalid-draw-list))
    (ok (and (null (recording-renderer-calls r)) (null (recording-renderer-operations r)))
        "an invalid list is not recorded")))

(deftest renderer-refuses-an-operation
  (let ((r (make-recording-renderer :unsupported '(:shadow)))
        (scene (%scene)))
    (ok (equal '(:shadow) (renderer-unsupported-features r)))
    (ok (subtypep 'unsupported-draw-operation 'canvas-error))
    (ok (signals (setf *draw-sink* (render-draw-list r scene :window)) 'unsupported-draw-operation)
        "unhandled, it is an error")
    (ok (null (recording-renderer-operations r)) "and nothing was recorded")
    (ok (equal (list (second scene) 1 r :shadow)
               (handler-case (render-draw-list r scene :window)
                 (unsupported-draw-operation (c)
                   (list (unsupported-draw-operation-operation c)
                         (unsupported-draw-operation-index c)
                         (unsupported-draw-operation-renderer c)
                         (unsupported-draw-operation-feature c)))))
        "the operation, its index, the renderer, the feature")
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'skip-operation)
      (ok (equal '((1 :shadow t t)) seen) "both restarts are there")
      (ok (equal (remove :shadow scene :key #'first) drawn) "skip: the operation is left out")
      (ok (equal drawn (recording-renderer-operations r)) "what was drawn is what is recorded")
      (ok (equal (list (list :target scene)) (recording-renderer-calls r))
          "the call keeps the list as it was given"))
    (reset-recording-renderer r)
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'use-placeholder)
      (ok (equal '((1 :shadow t t)) seen))
      (ok (equal (list (first scene)
                       '(:rect 4 6 20 10 (:stroke (:rgba 0 0 255 1) :width 1 :cap :butt :join :miter
                                          :miter-limit 4 :dashes nil :dash-offset 0 :blur 0))
                       (third scene) (fourth scene) (fifth scene))
                 drawn)
          "use-placeholder: the outline of its bounds, the same from every renderer")
      (ok (equal drawn (validate-draw-list drawn))))))

(deftest renderer-refuses-by-feature
  ;; a feature is an operation kind or a property of its paint
  (let* ((r (make-recording-renderer :unsupported '(:blur :text :layer)))
         (blurred (draw-oval 0 0 8 8 (make-fill-paint *red* :blur 2)))
         (plain (draw-oval 10 0 8 8 *red*))
         (text (draw-text "abc" 0 20 (make-text-style :size 10 :color *blue*)))
         (scene (list (draw-layer 1/2) blurred plain text (draw-restore))))
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'skip-operation)
      (ok (equal '((0 :layer t t) (1 :blur t t) (3 :text t t)) seen)
          "each one is signalled, in the order of the list")
      (ok (equal (list '(:save) plain '(:restore)) drawn)
          "a skipped layer leaves a save, so the list stays balanced")
      (ok (equal drawn (validate-draw-list drawn))))
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'use-placeholder)
      (declare (ignore seen))
      (ok (equal (list '(:save)
                       `(:rect 0 0 8 8 ,*red-stroke*)
                       plain
                       '(:rect 0 20 15 15 (:stroke (:rgba 0 0 255 1) :width 1 :cap :butt
                                           :join :miter :miter-limit 4 :dashes nil
                                           :dash-offset 0 :blur 0))
                       '(:restore))
                 drawn))))
  (let ((r (make-recording-renderer :measurer (make-fixed-measurer :advance 1)
                                    :unsupported '(:text))))
    (ok (equal '(0 20 30 15)
               (subseq (first (%render-choosing
                               r (list (draw-text "abc" 0 20 (make-text-style :size 10)))
                               'use-placeholder))
                       1 5))
        "a text's placeholder is measured by the renderer's measurer")))

(deftest restart-functions
  ;; 0.15.0 (#58): skip-operation and use-placeholder are functions too, as CONTINUE is
  (let* ((r (make-recording-renderer :unsupported '(:oval)))
         (scene (list (draw-oval 0 0 8 8 *red*) (draw-rect 0 0 4 4 *red*))))
    (flet ((drawn (restart)
             (handler-bind ((unsupported-draw-operation restart))
               (render-draw-list r scene :target))))
      (ok (equal (rest scene) (drawn #'skip-operation)))
      (ok (equal (%render-choosing r scene 'use-placeholder) (drawn #'use-placeholder)))
      (ok (equal (rest scene) (drawn (lambda (c) (declare (ignore c)) (skip-operation))))
          "the condition is optional")))
  (ok (null (skip-operation)) "no such restart: NIL, as from CONTINUE")
  (ok (null (use-placeholder (make-condition 'unsupported-draw-operation)))))

(deftest unsupported-operation-report
  ;; 0.15.0 (#58): the same text in every run
  (ok (string= "RECORDING-RENDERER cannot draw operation 1, :SHADOW: no support for :SHADOW"
               (handler-case (render-draw-list (make-recording-renderer :unsupported '(:shadow))
                                               (%scene) :window)
                 (unsupported-draw-operation (c)
                   (let ((*package* (find-package :keyword)))
                     (princ-to-string c)))))
      "the class of the renderer, no address and no package"))

;;; A renderer written against the public protocol: it cannot draw ovals and
;;; says so through RENDER-UNSUPPORTED, with no restart code of its own.

(defclass no-ovals-renderer (draw-renderer)
  ((measurer :initform (make-fixed-measurer) :reader renderer-measurer)))

(defmethod render-draw-list ((r no-ovals-renderer) draw-list target &key feature)
  (declare (ignore target))
  (loop for operation in (validate-draw-list draw-list)
        for index from 0
        append (if (eq (first operation) :oval)
                   (if feature
                       (render-unsupported r operation index :feature feature)
                       (render-unsupported r operation index))
                   (list operation))))

(deftest render-unsupported-is-the-protocols
  (let* ((r (make-instance 'no-ovals-renderer))
         (oval (draw-oval 1 2 3 4 *red*))
         (rect (draw-rect 0 0 1 1 *red*))
         (scene (list rect oval)))
    (ok (null (renderer-unsupported-features r)) "nothing is declared by default")
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'use-placeholder)
      (ok (equal '((1 :oval t t)) seen) "the feature defaults to the operation's kind")
      (ok (equal (list rect `(:rect 1 2 3 4 ,*red-stroke*)) drawn)))
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'skip-operation)
      (declare (ignore seen))
      (ok (equal (list rect) drawn)))
    (ok (eq :antialiasing
            (handler-case (render-draw-list r scene :target :feature :antialiasing)
              (unsupported-draw-operation (c) (unsupported-draw-operation-feature c)))))
    (ok (equal '((:save))
               (handler-bind ((unsupported-draw-operation
                                (lambda (c) (invoke-restart (find-restart 'skip-operation c)))))
                 (render-unsupported r (draw-layer 1/2) 0)))
        "called directly: it returns what to draw instead")
    (ok (null (handler-bind ((unsupported-draw-operation
                               (lambda (c) (invoke-restart (find-restart 'use-placeholder c)))))
                (render-unsupported r (draw-clip-rect 0 0 1 1) 7)))))
  (let ((r (make-recording-renderer)))
    (ok (equal (%scene) (resolve-draw-list r (%scene)))
        "RESOLVE-DRAW-LIST: the list with every unsupported operation replaced")
    (ok (signals (setf *draw-sink* (resolve-draw-list r '((:save)))) 'invalid-draw-list)
        "it validates first")
    (ok (null (recording-renderer-calls r)) "and draws nothing"))
  (let ((r (make-recording-renderer :unsupported '(:rect))))
    (ok (equal '((:oval 0 0 1 1 (:fill (:rgba 255 0 0 1) :blur 0)))
               (handler-bind ((unsupported-draw-operation
                                (lambda (c) (invoke-restart (find-restart 'skip-operation c)))))
                 (resolve-draw-list r (list (draw-rect 0 0 1 1 *red*) (draw-oval 0 0 1 1 *red*))))))))

;; 0.15.0 (#57): a renderer that draws no text with a "!" in it, which no entry of
;; RENDERER-UNSUPPORTED-FEATURES can say, and no blurs, which one can.
(defclass no-shouting-renderer (recording-renderer) ()
  (:default-initargs :measurer (make-fixed-measurer) :unsupported '(:blur)))

(defmethod renderer-operation-unsupported-feature ((r no-shouting-renderer) operation)
  (or (call-next-method)
      (when (and (eq :text (first operation)) (find #\! (second operation))) :shouting)))

(deftest renderer-refuses-by-value
  (let* ((r (make-instance 'no-shouting-renderer))
         (style (make-text-style :size 10))
         (blurred (draw-oval 0 0 8 8 (make-fill-paint *red* :blur 2)))
         (loud (draw-text "no!" 0 0 style))
         (calm (draw-text "no" 0 0 style))
         (scene (list (draw-save) blurred loud calm loud (draw-restore))))
    (ok (eq :shouting (renderer-operation-unsupported-feature r loud)))
    (ok (eq :blur (renderer-operation-unsupported-feature r blurred)) "the declared ones still count")
    (ok (null (renderer-operation-unsupported-feature r calm)))
    (ok (eq :text (renderer-operation-unsupported-feature
                   (make-recording-renderer :unsupported '(:text)) loud))
        "the default: what the renderer declares")
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'skip-operation)
      (ok (equal '((1 :blur t t) (2 :shouting t t) (4 :shouting t t)) seen)
          "one pass, in the order of the list, with the indices of the list as given")
      (ok (equal (list (draw-save) calm (draw-restore)) drawn)))
    (multiple-value-bind (drawn seen) (%render-choosing r scene 'use-placeholder)
      (declare (ignore seen))
      (ok (equal '(:save :rect :rect :text :rect :restore) (mapcar #'first drawn))))))

(defclass refuses-all-renderer (draw-renderer) ())

(defmethod renderer-operation-unsupported-feature ((r refuses-all-renderer) operation)
  (first operation))

(deftest renderer-refuses-all
  (let ((r (make-instance 'refuses-all-renderer))
        (scene (list (draw-layer 1/2) (draw-rect 0 0 1 1 *red*) (draw-restore))))
    (ok (equal '((:save) (:restore))
               (handler-bind ((unsupported-draw-operation #'use-placeholder))
                 (resolve-draw-list r scene)))
        "a restore is not asked about, and no refused thing stands in for another")))
