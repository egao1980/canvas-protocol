(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 2 of 8: text measurement.
;;;
;;; A measurer answers what a text will occupy; nothing is drawn to find out.
;;; Every index counts characters of the Lisp string, never UTF-16 code units.

(define-condition text-measurement-unsupported (canvas-error)
  ((capability :initarg :capability :initform nil :reader text-measurement-unsupported-capability
               :documentation "The capability asked for: :CLUSTER-BOXES, :HIT-TESTING, :WORD-RANGES or
:BIDI.")
   (measurer :initarg :measurer :initform nil :reader text-measurement-unsupported-measurer
             :documentation "The measurer that does not have it."))
  (:documentation "A question that the measurer cannot answer (MEASURER-CAPABILITIES).")
  (:report (lambda (c s)
             (format s "~S does not support ~S" (text-measurement-unsupported-measurer c)
                     (text-measurement-unsupported-capability c)))))

;;; The protocol

(defclass text-measurer () ()
  (:documentation "Base class of text measurers. A subclass has a primary method on LAYOUT-TEXT
and declares what else it answers with MEASURER-CAPABILITIES."))

(defgeneric measurer-capabilities (measurer)
  (:documentation "A list of what MEASURER's layouts answer: :CLUSTER-BOXES (TEXT-INDEX-BOX),
:HIT-TESTING (TEXT-INDEX-AT), :WORD-RANGES (TEXT-WORD-RANGE), :BIDI (right-to-left runs).
The default is NIL.")
  (:method ((measurer text-measurer)) '()))

(defun measurer-supports-p (measurer capability)
  "T when MEASURER declares CAPABILITY."
  (and (member capability (measurer-capabilities measurer)) t))

(defclass text-layout ()
  ((measurer :initarg :measurer :reader text-layout-measurer
             :documentation "The measurer that made the layout.")
   (string :initarg :string :reader text-layout-string :documentation "The text.")
   (style :initarg :style :reader text-layout-style :documentation "Its complete text style.")
   (wrap-width :initarg :wrap-width :initform nil :reader text-layout-wrap-width
               :documentation "The width it was wrapped at, or NIL."))
  (:documentation "A measured text, made by LAYOUT-TEXT."))

(defgeneric layout-text (measurer string style width)
  (:documentation "The TEXT-LAYOUT of STRING in STYLE, wrapped at WIDTH, a positive real, or not
wrapped when it is NIL. A measurer has a primary method. Before it runs, the protocol's own
:AROUND method on TEXT-MEASURER checks the arguments (TYPE-ERROR for STRING and WIDTH,
INVALID-DRAW-LIST for STYLE) and fills in a partial STYLE; a measurer adds no :AROUND method,
which would run before those checks.")
  (:method :around ((measurer text-measurer) string style width)
    (check-type string string)
    (check-type width (or null (real (0))))
    (call-next-method measurer string (%complete-text-style style) width)))

(defgeneric text-layout-width (layout)
  (:documentation "The width of LAYOUT's widest line."))

(defgeneric text-layout-height (layout)
  (:documentation "The height of all of LAYOUT's lines."))

(defgeneric text-layout-baseline (layout)
  (:documentation "The first line's baseline, down from the top of LAYOUT."))

(defgeneric text-layout-lines (layout)
  (:documentation "One property list a line, (:start :end :x :y :width :height :baseline). START
and END are string indices: the first line starts at 0, each other one where the line before it
ended, and the last ends at the string's length, unless the style's :MAX-LINES left lines out:
then it ends where the first of those began."))

(defun %unsupported-question (layout capability)
  (error 'text-measurement-unsupported :capability capability
                                       :measurer (text-layout-measurer layout)))

(defgeneric text-index-box (layout index)
  (:documentation "-> (values (x y width height) direction): the box of the cluster that holds
the character at INDEX, and :LTR or :RTL. INDEX may be the text's length: the box of a caret at
the end, of width 0. Any other is an error. Needs the capability :CLUSTER-BOXES.")
  (:method ((layout text-layout) index)
    (declare (ignore index))
    (%unsupported-question layout :cluster-boxes)))

(defgeneric text-index-at (layout x y)
  (:documentation "-> (values index second-half-p): the first index of the cluster at the point,
and true when the point is in the cluster's far half, so that a caret goes after it. A point
outside answers the nearest line and its nearest cluster. Needs the capability :HIT-TESTING.")
  (:method ((layout text-layout) x y)
    (declare (ignore x y))
    (%unsupported-question layout :hit-testing)))

(defgeneric text-word-range (layout index)
  (:documentation "-> (values start end): the word that holds INDEX, start <= INDEX < end. At the
string's length there is no word, and both are the length. The words are those of the whole
string, also of lines that :MAX-LINES left out. Needs the capability :WORD-RANGES.")
  (:method ((layout text-layout) index)
    (declare (ignore index))
    (%unsupported-question layout :word-ranges)))

(defgeneric release-text-layout (layout)
  (:documentation "Free what LAYOUT holds outside Lisp. The default does nothing. -> NIL")
  (:method ((layout text-layout)) nil))

(defmacro with-text-layout ((var measurer string style &optional width) &body body)
  "Run BODY with VAR bound to the layout of STRING, and release the layout on the way out, also
on a non-local exit."
  `(let ((,var (layout-text ,measurer ,string ,style ,width)))
     (unwind-protect (progn ,@body)
       (release-text-layout ,var))))

;;; UTF-16 offsets, for a measurer that sits on a UTF-16 engine

(defun %check-index (index length)
  "INDEX when it is an integer from 0 to LENGTH, else TYPE-ERROR."
  (unless (typep index `(integer 0 ,length))
    (error 'type-error :datum index :expected-type `(integer 0 ,length)))
  index)

(defun %utf-16-units (char)
  (if (> (char-code char) #xFFFF) 2 1))

(defun string-index-utf-16-offset (string index)
  "The number of UTF-16 code units before the character at INDEX of STRING. INDEX runs from 0
to the length; any other is a TYPE-ERROR."
  (check-type string string)
  (%check-index index (length string))
  (loop for i below index sum (%utf-16-units (char string i))))

(defun utf-16-offset-string-index (string offset)
  "The index of STRING's character at the UTF-16 code unit OFFSET. An offset between the two
units of a pair answers that character's index; one out of range is a TYPE-ERROR."
  (check-type string string)
  (%check-index offset (loop for char across string sum (%utf-16-units char)))
  (loop with units = 0
        for index from 0 below (length string)
        do (incf units (%utf-16-units (char string index)))
        when (< offset units) do (return index)
        finally (return (length string))))

;;; The fixed measurer
;;;
;;;   1. The unit is the grapheme cluster, from the stack's Unicode library. Each
;;;      is ADVANCE x size wide, whatever it is.
;;;   2. A cluster that holds a Newline ends its line and has no width.
;;;   3. A word is a run of clusters that are neither U+0020 nor a line end. A
;;;      line holds max(1, floor(width / cluster width)) clusters. A word that
;;;      does not fit on a line that has a cluster moves down; one longer than a
;;;      line is cut between clusters; spaces after a word stay on its line.
;;;   4. A line's width runs to its last word cluster.
;;;   5. Alignment moves a line inside the wrap width, or the widest line. A line
;;;      wider than that starts at 0. :JUSTIFY is :START.
;;;   6. :RTL is refused (:BIDI).

(defclass fixed-measurer (text-measurer)
  ((advance :initarg :advance :reader fixed-measurer-advance
            :documentation "The width of every cluster, a multiple of the size.")
   (line-height :initarg :line-height :reader fixed-measurer-line-height
                :documentation "The height of a line, a multiple of the size.")
   (ascent :initarg :ascent :reader fixed-measurer-ascent
           :documentation "The baseline, down from a line's top, a multiple of the size."))
  (:documentation "A measurer that needs no font: every grapheme cluster has one width. Its
answers are the same on every machine, and exact rationals when the size, the wrap width and
the style's :LINE-HEIGHT are rational; a float among them gives floats (MAKE-FIXED-MEASURER)."))

(defun make-fixed-measurer (&key (advance 1/2) (line-height 3/2) (ascent 1))
  "A FIXED-MEASURER. The three are positive rationals, multiples of the font size; a float is a
TYPE-ERROR."
  (check-type advance (rational (0)))
  (check-type line-height (rational (0)))
  (check-type ascent (rational (0)))
  (make-instance 'fixed-measurer :advance advance :line-height line-height :ascent ascent))

(defmethod measurer-capabilities ((measurer fixed-measurer))
  (list :cluster-boxes :hit-testing :word-ranges))

(defstruct (%cluster (:constructor %make-cluster (start end kind)))
  "A grapheme cluster, string indices START to END; KIND :WORD, :SPACE or :NEWLINE."
  start end kind)

(defstruct (%text-line (:constructor %make-text-line (first last x plist)))
  "The clusters FIRST to LAST, the line's X and its public property list."
  first last x plist)

(defclass fixed-layout (text-layout)
  ((clusters :initarg :clusters :reader %layout-clusters)
   (lines :initarg :lines :reader %layout-lines)
   (unit :initarg :unit :reader %layout-unit)
   (width :initarg :width :reader text-layout-width)
   (line-height :initarg :line-height :reader %layout-line-height))
  (:documentation "A layout of the fixed measurer: everything is computed when it is made."))

(defun %text-clusters (string)
  (let ((clusters '()))
    (flet ((kind (start end)
             (cond ((find #\Newline string :start start :end end) :newline)
                   ((and (= 1 (- end start)) (char= #\Space (char string start))) :space)
                   (t :word))))
      (stack-unicode:map-breaks (lambda (start end)
                                  (push (%make-cluster start end (kind start end)) clusters))
                                string :kind :grapheme))
    (coerce (nreverse clusters) 'simple-vector)))

(defun %break-lines (clusters capacity)
  "-> ((first . last) ...), the cluster ranges of the lines; CAPACITY clusters fit on one, or
any number when it is NIL."
  (let ((lines '()) (first 0) (i 0) (count (length clusters)))
    (flet ((end-line () (push (cons first i) lines) (setf first i))
           (used () (- i first)))
      (loop while (< i count)
            do (ecase (%cluster-kind (svref clusters i))
                 (:newline (incf i) (end-line))
                 (:space (incf i))
                 (:word
                  (let ((end (or (position :word clusters :start i :key #'%cluster-kind
                                                          :test-not #'eq)
                                 count)))
                    (when (and capacity (plusp (used)) (> (+ (used) (- end i)) capacity))
                      (end-line))
                    (loop while (< i end)
                          do (when (and capacity (= (used) capacity)) (end-line))
                             (incf i))))))
      (end-line))
    (nreverse lines)))

(defun %line-offset (align frame width)
  "Where a line of WIDTH starts inside FRAME."
  (let ((room (max 0 (- frame width))))
    (ecase align
      ((:start :left :justify) 0)
      (:center (/ room 2))
      ((:end :right) room))))

(defmethod layout-text ((measurer fixed-measurer) string style width)
  (destructuring-bind (&key size align direction max-lines line-height &allow-other-keys) style
    (when (eq direction :rtl)
      (error 'text-measurement-unsupported :capability :bidi :measurer measurer))
    (let* ((unit (* size (fixed-measurer-advance measurer)))
           (height (* size (or line-height (fixed-measurer-line-height measurer))))
           (ascent (* size (fixed-measurer-ascent measurer)))
           (clusters (%text-clusters string))
           (ranges (%break-lines clusters (and width (max 1 (floor width unit)))))
           (ranges (subseq ranges 0 (min (length ranges) (or max-lines (length ranges)))))
           (widths (loop for (first . last) in ranges
                         for word = (position :word clusters :start first :end last
                                                             :from-end t :key #'%cluster-kind)
                         collect (if word (* unit (- (1+ word) first)) 0)))
           (widest (reduce #'max widths)))
      (flet ((boundary (cluster)
               (if (< cluster (length clusters))
                   (%cluster-start (svref clusters cluster))
                   (length string))))
        (make-instance
         'fixed-layout
         :measurer measurer :string string :style style :wrap-width width
         :clusters clusters :unit unit :width widest :line-height height
         :lines (loop for (first . last) in ranges
                      for line-width in widths
                      for y = 0 then (+ y height)
                      for x = (%line-offset align (or width widest) line-width)
                      collect (%make-text-line
                               first last x
                               (list :start (boundary first) :end (boundary last) :x x :y y
                                     :width line-width :height height
                                     :baseline (+ y ascent)))))))))

(defmethod text-layout-height ((layout fixed-layout))
  (* (length (%layout-lines layout)) (%layout-line-height layout)))

(defmethod text-layout-baseline ((layout fixed-layout))
  (getf (%text-line-plist (first (%layout-lines layout))) :baseline))

(defmethod text-layout-lines ((layout fixed-layout))
  (loop for line in (%layout-lines layout) collect (copy-list (%text-line-plist line))))

(defun %visible-count (layout line)
  "The number of clusters on LINE that a caret passes: all but the newline that ends it."
  (let ((first (%text-line-first line)) (last (%text-line-last line)))
    (if (and (< first last)
             (eq :newline (%cluster-kind (svref (%layout-clusters layout) (1- last)))))
        (- last first 1)
        (- last first))))

(defun %cluster-at (layout index)
  "The number of the cluster that holds the character at INDEX, or NIL at the end."
  (position-if (lambda (cluster) (< index (%cluster-end cluster))) (%layout-clusters layout)))

(defmethod text-index-box ((layout fixed-layout) index)
  (%check-index index (length (text-layout-string layout)))
  (let* ((lines (%layout-lines layout))
         (cluster (%cluster-at layout index))
         (line (and cluster
                    (find-if (lambda (line) (< cluster (%text-line-last line))) lines)))
         (unit (%layout-unit layout)))
    (flet ((box (line column width)
             (values (list (+ (%text-line-x line) (* column unit))
                           (getf (%text-line-plist line) :y)
                           width (%layout-line-height layout))
                     :ltr)))
      (if line
          (box line (- cluster (%text-line-first line))
               (if (eq :newline (%cluster-kind (svref (%layout-clusters layout) cluster))) 0 unit))
          ;; the end of the text, or a character that :MAX-LINES cut off
          (let ((last (first (last lines))))
            (box last (%visible-count layout last) 0))))))

(defmethod text-index-at ((layout fixed-layout) x y)
  (check-type x real)
  (check-type y real)
  (let* ((lines (%layout-lines layout))
         (row (floor y (%layout-line-height layout)))
         (line (nth (max 0 (min row (1- (length lines)))) lines))
         (count (%visible-count layout line)))
    (multiple-value-bind (column rest) (floor (- x (%text-line-x line)) (%layout-unit layout))
      (flet ((index (column)
               (%cluster-start (svref (%layout-clusters layout)
                                      (+ (%text-line-first line) column)))))
        (cond ((zerop count) (values (getf (%text-line-plist line) :start) nil))
              ((minusp column) (values (index 0) nil))
              ((>= column count) (values (index (1- count)) t))
              (t (values (index column) (>= (* 2 rest) (%layout-unit layout)))))))))

(defmethod text-word-range ((layout fixed-layout) index)
  (%check-index index (length (text-layout-string layout)))
  (let* ((clusters (%layout-clusters layout))
         (cluster (%cluster-at layout index)))
    (if (null cluster)
        (values index index)
        (let* ((kind (%cluster-kind (svref clusters cluster)))
               (single (eq kind :newline))
               (before (if single
                           (1- cluster)
                           (position kind clusters :end cluster :from-end t :key #'%cluster-kind
                                                   :test-not #'eq)))
               (after (if single
                          (1+ cluster)
                          (position kind clusters :start cluster :key #'%cluster-kind
                                                  :test-not #'eq))))
          (values (%cluster-start (svref clusters (if before (1+ before) 0)))
                  (%cluster-end (svref clusters (1- (or after (length clusters))))))))))
