(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 6 of 8: the judge and the two
;;; conformance runs. No test framework: a run answers a list of failures.
;;;
;;; A probe and the pixels become facts: measured values and, for each, the
;;; interval it is allowed (DRAW-PROBE-FACTS, arithmetic only). Whether a probe
;;; is refused or accepted is derived from them by a logic program.

(defparameter *draw-judge-rules*
  '((rule (:refused ?p ?s ?c ?v ?low ?high ?why) :-
     (:value ?p ?s ?c ?v) (:allowed ?p ?s ?c ?low ?high ?why) (< ?v ?low))
    (rule (:refused ?p ?s ?c ?v ?low ?high ?why) :-
     (:value ?p ?s ?c ?v) (:allowed ?p ?s ?c ?low ?high ?why) (> ?v ?high))
    (rule (:failed ?p) :- (:refused ?p ?s ?c ?v ?low ?high ?why))
    (rule (:accepted ?p) :- (:probe ?p) (not (:failed ?p))))
  "What is good enough: every measured value inside every interval it is allowed.")

(defvar *draw-judge-program*
  ;; The backend is named, so a caller's *LOGIC-BACKEND* cannot change a verdict.
  (logic-protocol:make-program :backend (logic-backend-datalog:make-datalog-backend)
                               :rules *draw-judge-rules*))

(defun draw-judge-program ()
  "The logic-protocol program that judges probes, the same one on every call; pass
DRAW-PROBE-FACTS as :ASSUME. It derives (:refused probe sample channel value low high why),
(:failed probe) and (:accepted probe). Copy it before you add a rule."
  *draw-judge-program*)

;;; Facts

(defparameter *draw-channels* '(:red :green :blue :alpha))

(defun %draw-byte-p (value) (typep value '(integer 0 255)))

(defun %refuse-probe (probe control &rest args)
  (error 'canvas-error :message (let ((*print-circle* t)) ; PROBE may be circular
                                  (format nil "~?: ~S" control args probe))))

(defun %probe-part (probe key predicate what)
  "The value of KEY in PROBE when PREDICATE holds of it, else a CANVAS-ERROR."
  (let ((value (getf probe key)))
    (unless (funcall predicate value) (%refuse-probe probe "~S must be ~A" key what))
    value))

(defun %pixel-point-p (value)
  (and (%proper-list-p value) (= 2 (length value)) (every #'integerp value)))

(defun %probe-point (probe)
  (%probe-part probe :at #'%pixel-point-p "the (x y) of a pixel, integers"))

(defun %check-probe-colors (probe &rest keys)
  (dolist (key keys)
    (%probe-part probe key
                 (lambda (value)
                   (and (%proper-list-p value) (= 3 (length value)) (every #'%draw-byte-p value)))
                 "a colour (red green blue) of integers 0-255")))

(defgeneric %probe-points (rule probe)
  (:documentation "The points (x y) of the pixels that PROBE, whose rule is RULE, is judged by.
A malformed probe is a CANVAS-ERROR.")
  (:method (rule probe) (%refuse-probe probe "no judge rule ~S" rule))
  (:method ((rule (eql :solid)) probe)
    (%check-probe-colors probe :color)
    (list (%probe-point probe)))
  (:method ((rule (eql :mix)) probe)
    (%check-probe-colors probe :from :to)
    (%probe-part probe :amount (lambda (value) (typep value '(real 0 1))) "a real 0-1")
    (list (%probe-point probe)))
  (:method ((rule (eql :between)) probe)
    (%check-probe-colors probe :from :to)
    (list (%probe-point probe)))
  (:method ((rule (eql :ordered)) probe)
    (%probe-part probe :channel (lambda (value) (member value *draw-channels*)) "a channel")
    (%probe-part probe :direction (lambda (value) (member value '(:increasing :decreasing)))
                 ":INCREASING or :DECREASING")
    (%probe-part probe :points
                 (lambda (value)
                   (and (%proper-list-p value) (<= 2 (length value)) (every #'%pixel-point-p value)))
                 "two or more (x y), integers"))
  (:method ((rule (eql :ink)) probe)
    (%check-probe-colors probe :background)
    (%probe-part probe :expect (lambda (value) (member value '(:some :none))) ":SOME or :NONE")
    (destructuring-bind (x y width height)
        (%probe-part probe :rect
                     (lambda (value)
                       (and (%proper-list-p value) (= 4 (length value)) (every #'integerp value)
                            (every (lambda (size) (<= 0 size)) (cddr value))))
                     "(x y width height), integers, no negative size")
      (loop for row from y below (+ y height)
            append (loop for column from x below (+ x width) collect (list column row))))))

(defgeneric %probe-facts (rule id probe pixels)
  (:documentation "The facts of PROBE, whose rule is RULE, but for (:probe ID). PIXELS has the
(red green blue alpha) of each of %PROBE-POINTS."))

(defun %pixel-facts (id pixels why intervals)
  "The one pixel of PIXELS: INTERVALS, (low high) for red, green and blue, and opaque."
  (loop for channel in *draw-channels*
        for value in (first pixels)
        for (low high reason) in (append (loop for (low high) in intervals
                                               collect (list low high why))
                                         '((254 255 :opaque)))
        collect (list :value id 0 channel value)
        collect (list :allowed id 0 channel low high reason)))

(defmethod %probe-facts ((rule (eql :solid)) id probe pixels)
  (%pixel-facts id pixels :rounding
                (loop for c in (getf probe :color) collect (list (1- c) (1+ c)))))

(defmethod %probe-facts ((rule (eql :mix)) id probe pixels)
  (%pixel-facts id pixels :rounding
                (loop with amount = (getf probe :amount)
                      for from in (getf probe :from)
                      for to in (getf probe :to)
                      for exact = (+ from (* amount (- to from)))
                      collect (list (1- (floor exact)) (1+ (ceiling exact))))))

(defmethod %probe-facts ((rule (eql :between)) id probe pixels)
  (%pixel-facts id pixels :between-stops
                (loop for from in (getf probe :from)
                      for to in (getf probe :to)
                      collect (list (1- (min from to)) (1+ (max from to))))))

(defmethod %probe-facts ((rule (eql :ordered)) id probe pixels)
  (destructuring-bind (&key channel direction &allow-other-keys) probe
    (let* ((position (position channel *draw-channels*))
           (values (loop for pixel in pixels collect (nth position pixel)))
           (final (1- (length values))))
      (flet ((allowed (sample from slack why)
               ;; at least SLACK beyond FROM, in DIRECTION
               (if (eq direction :increasing)
                   (list :allowed id sample channel (+ from slack) 255 why)
                   (list :allowed id sample channel 0 (- from slack) why))))
        (append (loop for value in values
                      for sample from 0
                      collect (list :value id sample channel value))
                (loop for previous in values
                      for sample from 1 to final
                      collect (allowed sample previous -1 :not-before-previous))
                (list (allowed final (first values) 3 :changes-more-than-rounding)))))))

(defmethod %probe-facts ((rule (eql :ink)) id probe pixels)
  (destructuring-bind (&key background expect &allow-other-keys) probe
    (list (list :value id 0 :ink
                (count-if (lambda (pixel)
                            (some (lambda (value ground) (< 1 (abs (- value ground))))
                                  pixel background))
                          pixels))
          (if (eq expect :some)
              (list :allowed id 0 :ink 1 (length pixels) :ink)
              (list :allowed id 0 :ink 0 0 :ink)))))

(defun draw-probe-facts (probe pixels &key (id 0))
  "The facts of PROBE and of what PIXELS, a function of a pixel's x and y that returns its red,
green, blue and alpha, gives for it: (:probe ID), (:value ID sample channel value) and
(:allowed ID sample channel low high why). ID names the probe, so the facts of many probes go
into one query of DRAW-JUDGE-PROGRAM. A malformed PROBE is a CANVAS-ERROR.

What PIXELS returns is a pixel when its first four values are integers 0-255. The first that is
none is all that is stated: (:value ID sample :bytes n) and (:allowed ID sample :bytes 4 4
:four-bytes), N the number of the four that are, SAMPLE its place among the pixels the probe
reads, a rectangle's row by row. So the program refuses the probe."
  (unless (and (consp probe) (%proper-list-p probe) (evenp (length probe)))
    (%refuse-probe probe "a probe is a property list"))
  (let* ((rule (getf probe :rule))
         (answers (loop for (x y) in (%probe-points rule probe)
                        collect (multiple-value-list (funcall pixels x y)))))
    (flet ((bytes (answer)
             (loop for nil in *draw-channels* for value in answer count (%draw-byte-p value))))
      (let ((sample (position-if (lambda (answer) (/= 4 (bytes answer))) answers)))
        (cons (list :probe id)
              (if sample
                  (list (list :value id sample :bytes (bytes (nth sample answers)))
                        (list :allowed id sample :bytes 4 4 :four-bytes))
                  (%probe-facts rule id probe answers)))))))

;;; Verdicts

(defun %judge-facts (facts)
  "-> (values accepted refused): the ids of the accepted probes, and (id . refusal) for each
refused value, in the order of the intervals in FACTS."
  (flet ((answers (pattern)
           (loop for bindings in (logic-protocol:query (draw-judge-program) pattern :assume facts)
                 collect (mapcar #'cdr bindings))))
    (let ((refused (answers '(:refused ?p ?s ?c ?v ?low ?high ?why))))
      (values
       (mapcar #'first (answers '(:accepted ?p)))
       (loop for (relation . interval) in facts
             when (eq relation :allowed)
               append (loop for (id sample channel value low high why) in refused
                            when (equal interval (list id sample channel low high why))
                              collect (list id :sample sample :channel channel :value value
                                               :low low :high high :why why)))))))

(defun judge-draw-probe (probe pixels)
  "-> (values accepted-p refusals): whether PIXELS (see DRAW-PROBE-FACTS) passes PROBE, and
each value that was refused as (:sample s :channel c :value v :low l :high h :why reason). An
answer that is no pixel, four integers 0-255, is refused with the reason :FOUR-BYTES."
  (multiple-value-bind (accepted refused) (%judge-facts (draw-probe-facts probe pixels))
    (values (and accepted t) (mapcar #'rest refused))))

(defun run-draw-conformance (render &key (measurer (make-fixed-measurer)) (image #'identity)
                                      (cases (draw-conformance-cases :measurer measurer
                                                                     :image image)))
  "Judge a renderer. RENDER is called once a case with the draw list, the width and the height
of the picture, and answers a function of a pixel's x and y (row 0 is the top) that returns its
red, green, blue and alpha, integers 0-255; a probe that meets anything else, no alpha say, is
refused with the reason :FOUR-BYTES (DRAW-PROBE-FACTS). -> the failures, each (:case name :probe
probe :refusals refusals); NIL means that the renderer conforms. MEASURER and IMAGE as for
DRAW-CONFORMANCE-CASES."
  (loop for case in cases
        for probes = (getf case :probes)
        for pixels = (funcall render (getf case :draw-list) (getf case :width) (getf case :height))
        append (multiple-value-bind (accepted refused)
                   (%judge-facts (loop for probe in probes
                                       for id from 0
                                       append (draw-probe-facts probe pixels :id id)))
                 (loop for probe in probes
                       for id from 0
                       unless (member id accepted)
                         collect (list :case (getf case :name) :probe probe
                                       :refusals (loop for (refused-id . refusal) in refused
                                                       when (eql id refused-id)
                                                         collect refusal))))))

;;; Conformance of a measurer

(defun %code-string (&rest codes)
  (map 'string #'code-char codes))

(defparameter *measurer-samples*
  `((:latin "The quick brown fox jumps" :direction :ltr)
    (:cyrillic ,(%code-string #x41F #x440 #x438 #x432 #x435 #x442 32 #x43C #x438 #x440)
     :direction :ltr)
    (:cjk ,(%code-string #x65E5 #x672C #x8A9E #x306E #x6587 #x7AE0) :direction :ltr)
    (:arabic ,(%code-string #x645 #x631 #x62D #x628 #x627 32 #x639 #x627 #x644 #x645)
     :direction :rtl)
    ;; :CLUSTER is the extent of the emoji between two letters
    (:emoji-family ,(%code-string 97 #x1F468 #x200D #x1F469 #x200D #x1F467 98)
     :direction :ltr :cluster (1 6))
    (:emoji-flag ,(%code-string 97 #x1F1E9 #x1F1EA 98) :direction :ltr :cluster (1 3))
    (:emoji-skin-tone ,(%code-string 97 #x1F44D #x1F3FD 98) :direction :ltr :cluster (1 3))
    ;; :SINGLE: every character is a cluster of its own
    (:astral ,(%code-string 97 #x1F600 98 32 99) :direction :ltr :single t)
    (:multiline ,(format nil "first line~%second~%~%last") :direction :ltr))
  "name -> the text and what is known about it.")

(defun measurer-conformance-samples ()
  "The texts RUN-MEASURER-CONFORMANCE measures: an alist of name -> string."
  (loop for (name string) in *measurer-samples* collect (cons name (copy-seq string))))

(defun %blank-char-p (char)
  (member char '(#\Space #\Newline #\Return #\Tab)))

(defun %widest-cluster (measurer string style)
  "The width of the widest grapheme cluster of STRING, each measured alone. A float is rounded
up, so that a text engine's own rounding leaves the cluster its room."
  (let ((width (loop for text in (remove-duplicates
                                  (loop for cluster across (%text-clusters string)
                                        when (eq :word (%cluster-kind cluster))
                                          collect (subseq string (%cluster-start cluster)
                                                          (%cluster-end cluster)))
                                  :test #'string=)
                     maximize (with-text-layout (layout measurer text style)
                                (text-layout-width layout)))))
    (cond ((null width) 0)
          ((floatp width) (ceiling width))
          (t width))))

(defun %call-with-wrapped-layouts (function measurer string style)
  "Call FUNCTION with the layout of STRING unwrapped, then at half and at a quarter of that
width, but never narrower than the widest cluster. -> the values, widest layout first."
  (let ((width (with-text-layout (layout measurer string style) (text-layout-width layout)))
        (cluster (%widest-cluster measurer string style)))
    (loop for wrap in (if (plusp width)
                          (list nil (max (/ width 2) cluster) (max (/ width 4) cluster))
                          '(nil))
          collect (with-text-layout (layout measurer string style wrap)
                    (funcall function layout)))))

;;; Each property answers NIL or a string that says what is wrong.

(defun %check-positive-size (measurer string style facts)
  (declare (ignore facts))
  (with-text-layout (layout measurer string style)
    (let ((width (text-layout-width layout)) (height (text-layout-height layout)))
      (unless (or (every #'%blank-char-p string) (and (plusp width) (plusp height)))
        (format nil "the text is ~A by ~A" width height)))))

(defun %lines-gap (layout)
  (let ((end 0) (length (length (text-layout-string layout))))
    (dolist (line (text-layout-lines layout)
                  (unless (eql end length)
                    (format nil "at width ~A the last line ends at ~A of ~D"
                            (text-layout-wrap-width layout) end length)))
      (unless (eql end (getf line :start))
        (return (format nil "at width ~A a line starts at ~A, not at ~A"
                        (text-layout-wrap-width layout) (getf line :start) end)))
      (setf end (getf line :end)))))

(defun %check-lines-partition (measurer string style facts)
  (declare (ignore facts))
  (find-if #'identity (%call-with-wrapped-layouts #'%lines-gap measurer string style)))

(defun %check-narrower-not-fewer (measurer string style facts)
  (declare (ignore facts))
  (let ((counts (%call-with-wrapped-layouts (lambda (layout) (length (text-layout-lines layout)))
                                            measurer string style)))
    (unless (apply #'<= counts)
      (format nil "unwrapped and then wrapped narrower and narrower there are ~{~D~^, ~} lines"
              counts))))

(defun %box-outside (layout)
  (loop with right = (max (text-layout-width layout) (or (text-layout-wrap-width layout) 0))
        with bottom = (text-layout-height layout)
        for char across (text-layout-string layout)
        for index from 0
        unless (%blank-char-p char)
          do (let ((box (text-index-box layout index)))
               (destructuring-bind (x y width height) box
                 (unless (and (<= 0 x) (<= 0 y) (<= (+ x width) right) (<= (+ y height) bottom))
                   (return (format nil "the box ~S of index ~D is outside ~A by ~A"
                                   box index right bottom)))))))

(defun %check-boxes-inside (measurer string style facts)
  (declare (ignore facts))
  (find-if #'identity (%call-with-wrapped-layouts #'%box-outside measurer string style)))

(defun %check-cluster-atomic (measurer string style facts)
  (destructuring-bind (&optional start end) (getf facts :cluster)
    (when start
      (with-text-layout (layout measurer string style)
        (let ((box (text-index-box layout start)))
          (loop for index from (1- start) to end
                for other = (text-index-box layout index)
                for inside = (< (1- start) index end)
                unless (if inside (equal box other) (not (equal box other)))
                  do (return (format nil "index ~D has the box ~S, the cluster at ~D has ~S"
                                     index other start box))))))))

(defun %check-lisp-indices (measurer string style facts)
  (when (getf facts :single)
    (with-text-layout (layout measurer string style)
      (let ((length (length string)))
        (flet ((x (index) (first (text-index-box layout index))))
          (or (loop for index from 1 to length
                    unless (< (x (1- index)) (x index))
                      do (return (format nil "the box of index ~D does not come after that of ~D"
                                         index (1- index))))
              ;; any error will do: the protocol does not name one
              (handler-case (format nil "index ~D, past the end, has the box ~S" (1+ length)
                                    (text-index-box layout (1+ length)))
                (error () nil))))))))

(defun %check-hit-round-trip (measurer string style facts)
  (declare (ignore facts))
  (when (measurer-supports-p measurer :cluster-boxes)
    (with-text-layout (layout measurer string style)
      (loop for index from 0 below (length string)
            for box = (text-index-box layout index)
            do (destructuring-bind (x y width height) box
                 (when (plusp width)
                   (let ((hit (text-index-at layout (+ x (/ width 2)) (+ y (/ height 2)))))
                     (unless (equal box (text-index-box layout hit))
                       (return (format nil "the centre of index ~D's box hits index ~D"
                                       index hit))))))))))

(defun %check-word-range (measurer string style facts)
  (declare (ignore facts))
  (with-text-layout (layout measurer string style)
    (loop for index from 0 below (length string)
          do (multiple-value-bind (start end) (text-word-range layout index)
               (unless (and (<= 0 start index) (< index end) (<= end (length string)))
                 (return (format nil "the word of index ~D is ~D to ~D of ~D"
                                 index start end (length string))))))))

(defun %check-direction (measurer string style facts)
  (let ((expected (getf facts :direction)))
    (when (and expected (or (eq expected :ltr) (measurer-supports-p measurer :bidi)))
      (with-text-layout (layout measurer string style)
        (let ((direction (nth-value 1 (text-index-box layout 0))))
          (unless (eq expected direction)
            (format nil "index 0 is ~S, not ~S" direction expected)))))))

(defparameter *measurer-properties*
  '((:positive-size nil %check-positive-size)
    (:lines-partition nil %check-lines-partition)
    (:narrower-not-fewer nil %check-narrower-not-fewer)
    (:boxes-inside :cluster-boxes %check-boxes-inside)
    (:cluster-atomic :cluster-boxes %check-cluster-atomic)
    (:lisp-indices :cluster-boxes %check-lisp-indices)
    (:hit-round-trip :hit-testing %check-hit-round-trip)
    (:word-range :word-ranges %check-word-range)
    (:direction :cluster-boxes %check-direction))
  "(property, the capability it needs or NIL, its check).")

(defun run-measurer-conformance (measurer &key (style (make-text-style))
                                            (samples (measurer-conformance-samples)))
  "Check MEASURER on SAMPLES, an alist of name -> string, in STYLE. Only what the measurer
declares is asked (MEASURER-CAPABILITIES). What is known about a text (its emoji cluster, its
direction) is known for MEASURER-CONFORMANCE-SAMPLES only. A text is wrapped at half and at a
quarter of its width, but never narrower than its widest grapheme cluster measured alone: what
a measurer does with less room than one cluster is its own affair. -> the failures, each
(:sample name :property keyword :detail string); NIL means that the measurer conforms."
  ;; :MAX-LINES would leave text out of the lines by design
  (let ((style (apply #'make-text-style :max-lines nil (%complete-text-style style))))
    (loop for (name . string) in samples
          for facts = (cddr (find string *measurer-samples* :key #'second :test #'equal))
          append (loop for (property capability check) in *measurer-properties*
                       for detail = (when (or (null capability)
                                              (measurer-supports-p measurer capability))
                                      (handler-case (funcall check measurer string style facts)
                                        ((or text-measurement-unsupported type-error) (c)
                                          (format nil "signalled ~A" c))))
                       when detail
                         collect (list :sample name :property property :detail detail)))))
