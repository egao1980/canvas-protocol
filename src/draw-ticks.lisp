(in-package #:canvas-protocol)

;;; Draw lists (0.12.0, canvas-protocol#40), 7 of 8: ticks and their labels,
;;; moved here from canvas-backend-svg 0.2.0 with the same answers.
;;;
;;; Everything is exact. A float is first made the shortest decimal that reads
;;; back as it (%RAT), so every implementation gives the same ticks and labels,
;;; and no label depends on a printer variable or on the float printer.
;;; The "exponent" of x > 0 is the integer e with 10^e <= x < 10^(e+1).
;;; Rounding is half away from zero; a result of zero has no sign.

;;; Numbers

(defun %exponent (x)
  "X a positive rational -> the integer e with 10^e <= X < 10^(e+1)."
  (let ((e 0))
    (loop while (>= x 10) do (setf x (/ x 10)) (incf e))
    (loop while (< x 1) do (setf x (* x 10)) (decf e))
    e))

(defun %shortest-decimal (x)
  "The shortest decimal (as a rational) that lies strictly inside the rounding
interval of the finite, non-zero float X -- so it reads back as X on any
implementation. Computed from INTEGER-DECODE-FLOAT with integer arithmetic
only (Steele-White / dragon4 idea), so it does not depend on the
implementation's RATIONALIZE or float printer."
  (multiple-value-bind (m e sign) (integer-decode-float x)
    ;; Normalise: implementations decode subnormals differently (SBCL keeps
    ;; the short mantissa, ECL shifts it to full length), so derive the ulp
    ;; from the value and the format's limits rather than from E alone.
    (let* ((v (* m (expt 2 e)))
           (double (typep x 'double-float))
           (tiny (rational (if double least-positive-double-float
                               least-positive-single-float)))
           (least-normal (rational (if double least-positive-normalized-double-float
                                       least-positive-normalized-single-float)))
           (ulp (max tiny (expt 2 (+ e (integer-length m) (- (float-digits x))))))
           (half-up (/ ulp 2))
           ;; Above the least normal, a power of two has half the gap below.
           (half-down (if (and (> v least-normal) (= m (expt 2 (1- (integer-length m)))))
                          (/ ulp 4)
                          half-up))
           (lo (- v half-down))
           (hi (+ v half-up))
           (k (%exponent v)))
      (flet ((inside (r) (and (< lo r) (< r hi))))
        (loop for digits from 1
              for scale = (expt 10 (- digits 1 k))
              for near = (/ (floor (+ (* v scale) 1/2)) scale)
              for other = (if (< near v)
                              (/ (ceiling (* v scale)) scale)
                              (/ (floor (* v scale)) scale))
              do (cond ((inside near) (return (* sign near)))
                       ((inside other) (return (* sign other)))))))))

(defun %rat (x)
  "Exact value of the real X. A float becomes the shortest decimal that reads
back as it (0.1d0 -> 1/10, 0.002d0 -> 1/500), identical on every
implementation (RATIONALIZE is not: ECL returns the binary value). A float of
magnitude 2^53 or more is integral, and RATIONAL gives its exact value there
(1d20 -> 10^20)."
  (cond ((not (floatp x)) x)
        ((zerop x) 0)
        ((>= (abs x) (expt 2 53)) (rational x))
        (t (%shortest-decimal x))))

(defun %power-of-ten (r)
  "K when the rational R is exactly 10^K, else NIL."
  (and (rationalp r) (plusp r)
       (let ((k (%exponent r)))
         (and (= r (expt 10 k)) k))))

(defun %fixed (r decimals keep-zeros)
  "The rational R as a fixed decimal with DECIMALS digits, rounded half away
from zero. Without KEEP-ZEROS, trailing zeros and a trailing \".\" go. Never
\"-0\"."
  (let* ((scale (expt 10 decimals))
         (n (floor (+ (* (abs r) scale) 1/2)))
         (negative (and (minusp r) (plusp n))))
    (multiple-value-bind (int frac) (floor n scale)
      (let ((digits (if (zerop decimals) "" (format nil "~V,'0D" decimals frac))))
        (unless keep-zeros
          (setf digits (string-right-trim "0" digits)))
        (concatenate 'string
                     (if negative "-" "")
                     (format nil "~D" int)
                     (if (plusp (length digits)) "." "")
                     digits)))))

(defun format-number (value)
  "VALUE, a real, as a decimal: an integer as it is, anything else rounded to 6 decimals with
no trailing zeros. 3 -> \"3\", 1.5d0 -> \"1.5\", 2/3 -> \"0.666667\", -1d-7 -> \"0\"."
  (check-type value real)
  (let ((r (%rat value)))
    (if (integerp r)
        (format nil "~D" r)
        (%fixed r 6 nil))))

(defun format-tick (value step)
  "The label of the tick VALUE on a linear axis whose ticks are STEP apart (NICE-TICKS). With e
the exponent of STEP: from -4 to 5 a decimal with exactly max(0, -e) digits, (1 1/2) -> \"1.0\";
else scientific, (1d12 2d11) -> \"1e12\", (15/10^9 5/10^9) -> \"1.5e-8\"."
  (check-type value real)
  (check-type step (real (0)))
  (let ((v (%rat value))
        (e (%exponent (%rat step))))
    (cond ((<= -4 e 5) (%fixed v (max 0 (- e)) t))
          ((zerop v) "0")
          (t (let ((k (%exponent (abs v))))
               (concatenate 'string
                            (%fixed (/ v (expt 10 k)) (max 0 (- k e)) nil)
                            "e" (format nil "~D" k)))))))

(defun format-log-tick (value)
  "The label of the tick VALUE, a positive real, on a log axis. A power of ten from 10^-4 to
10^6 is a decimal, \"0.01\" or \"1000\"; any other is \"1e7\"; the rest as FORMAT-NUMBER."
  (check-type value (real (0)))
  (let* ((r (%rat value))
         (k (%power-of-ten r)))
    (cond ((null k) (format-number r))
          ((<= 0 k 6) (format nil "~D" r))
          ((<= -4 k -1) (%fixed r (- k) t))
          (t (format nil "1e~D" k)))))

;;; Calendar, UTC, through datetime-protocol

(defconstant +rd-1900-01-01+ 693596
  "Rata Die of 1900-01-01, the epoch of CL universal time.")

(defun %ut-date (ut)
  "The datetime-protocol DATE of the universal time UT (UTC)."
  (stack-datetime:date-from-rd (+ +rd-1900-01-01+ (floor ut 86400))))

(defun %ut-fields (ut)
  "UT -> year month day hour minute second, UTC."
  (let ((date (%ut-date ut)))
    (multiple-value-bind (h rest) (floor (mod ut 86400) 3600)
      (multiple-value-bind (mi s) (floor rest 60)
        (values (stack-datetime:date-year date) (stack-datetime:date-month date)
                (stack-datetime:date-day date) h mi s)))))

(defun %date-ut (year month &optional (day 1))
  "Universal time of 00:00 UTC on YEAR-MONTH-DAY."
  (* 86400 (- (stack-datetime:date-rd (stack-datetime:make-date year month day))
              +rd-1900-01-01+)))

(defun %ymd (year month day)
  (format nil "~4,'0D-~2,'0D-~2,'0D" year month day))

(defun format-time-tick (universal-time unit)
  "The label, UTC, of a tick of TIME-TICKS. UNIT :YEAR \"YYYY\", :MONTH \"YYYY-MM\", :WEEK and :DAY
\"YYYY-MM-DD\", :HOUR and :MINUTE \"HH:MM\", :SECOND \"HH:MM:SS\"; the last three give the date at
midnight."
  (check-type universal-time (integer 0))
  (check-type unit (member :second :minute :hour :day :week :month :year))
  (multiple-value-bind (y mo d h mi s) (%ut-fields universal-time)
    (let ((midnight (zerop (mod universal-time 86400))))
      (ecase unit
        (:year (format nil "~4,'0D" y))
        (:month (format nil "~4,'0D-~2,'0D" y mo))
        ((:day :week) (%ymd y mo d))
        ((:hour :minute)
         (if midnight (%ymd y mo d) (format nil "~2,'0D:~2,'0D" h mi)))
        (:second
         (if midnight (%ymd y mo d) (format nil "~2,'0D:~2,'0D:~2,'0D" h mi s)))))))

(defun format-time (universal-time)
  "UNIVERSAL-TIME as \"YYYY-MM-DD HH:MM:SS\", UTC."
  (check-type universal-time (integer 0))
  (multiple-value-bind (y mo d h mi s) (%ut-fields universal-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" y mo d h mi s)))

;;; Linear ticks: Heckbert's loose labelling (Graphics Gems, 1990)

(defun %range (lo hi default-lo default-hi)
  "LO / HI with NIL handling (both NIL -> the defaults, one NIL -> the other)
and swapped into ascending order."
  (let ((l (or lo hi default-lo))
        (h (or hi lo default-hi)))
    (if (> l h) (values h l) (values l h))))

(defun %widen-d (v)
  "NICE-TICKS' widening distance for the single value V."
  (if (zerop v) 1 (/ (abs v) 10)))

(defparameter +nice-round+ '((3/2 . 1) (3 . 2) (7 . 5))
  "NICENUM with rounding: the first row whose bound F is below gives NF.")

(defparameter +nice-ceiling+ '((1 . 1) (2 . 2) (5 . 5))
  "NICENUM as a ceiling: the first row whose bound F is at or below gives NF.")

(defun %nicenum (x roundp)
  (let* ((e (%exponent x))
         (p (expt 10 e))
         (f (/ x p))
         (row (if roundp
                  (find-if (lambda (b) (< f (car b))) +nice-round+)
                  (find-if (lambda (b) (<= f (car b))) +nice-ceiling+))))
    (* (if row (cdr row) 10) p)))

(defun nice-ticks (lo hi &key (count 5))
  "-> (values ticks nice-lo nice-hi step): about COUNT round values, exact rationals, that
cover LO to HI, their first and last, and the distance between two (1, 2 or 5 times a power of
ten). LO and HI are reals in either order; with one NIL it is the other, with both 0 and 1.
Equal ones are widened by a tenth."
  (check-type lo (or null real))
  (check-type hi (or null real))
  (check-type count (integer 2))
  (multiple-value-bind (lo hi) (%range (and lo (%rat lo)) (and hi (%rat hi)) 0 1)
    (when (= lo hi)
      (let ((d (%widen-d lo)))
        (setf lo (- lo d) hi (+ hi d))))
    (let* ((step (%nicenum (/ (%nicenum (- hi lo) nil) (1- count)) t))
           (nice-lo (* (floor lo step) step))
           (nice-hi (* (ceiling hi step) step)))
      (values (loop for v = nice-lo then (+ v step)
                    while (<= v nice-hi) collect v)
              nice-lo nice-hi step))))

;;; Log ticks

(defun log-ticks (lo hi)
  "-> (values ticks nice-lo nice-hi): every power of ten from the greatest not above LO to the
least not below HI, at least two. LO and HI are positive reals; with one NIL it is the other,
with both 1 and 10."
  (check-type lo (or null (real (0))))
  (check-type hi (or null (real (0))))
  (multiple-value-bind (lo hi) (%range (and lo (%rat lo)) (and hi (%rat hi)) 1 10)
    (let* ((nice-lo (expt 10 (%exponent lo)))
           (nice-hi (let ((p (expt 10 (%exponent hi))))
                      (if (= p hi) p (* p 10)))))
      (when (= nice-lo nice-hi)
        (setf nice-hi (* nice-lo 10)))
      (values (loop for v = nice-lo then (* v 10)
                    while (<= v nice-hi) collect v)
              nice-lo nice-hi))))

;;; Time ticks

(defparameter +time-candidates+
  '((:second 1 1) (:second 2 2) (:second 5 5) (:second 10 10) (:second 15 15)
    (:second 30 30)
    (:minute 1 60) (:minute 2 120) (:minute 5 300) (:minute 10 600)
    (:minute 15 900) (:minute 30 1800)
    (:hour 1 3600) (:hour 3 10800) (:hour 6 21600) (:hour 12 43200)
    (:day 1 86400) (:day 2 172800)
    (:week 1 604800)
    (:month 1 2629746) (:month 3 7889238) (:month 6 15778476))
  "(unit step approximate-seconds), tried in order; the first whose tick count
fits wins.")

(defun %year-steps (span)
  "1 2 5 10 20 50 ... up to the first step >= SPAN (so the last one always fits)."
  (loop for k from 0
        nconc (loop for m in '(1 2 5) collect (* m (expt 10 k))) into steps
        until (>= (* 5 (expt 10 k)) (max 1 span))
        finally (return steps)))

(defun %ut-year (ut) (stack-datetime:date-year (%ut-date ut)))

(defun %ut-month-index (ut)
  (let ((date (%ut-date ut)))
    (+ (* 12 (stack-datetime:date-year date)) (stack-datetime:date-month date) -1)))

(defun %month-index-ut (i)
  (multiple-value-bind (year m0) (floor i 12)
    (%date-ut year (1+ m0))))

(defun %year-ut (year) (%date-ut year 1))

(defun %month-start-p (ut)
  (= ut (%month-index-ut (%ut-month-index ut))))

(defun %year-start-p (ut)
  (= ut (%year-ut (%ut-year ut))))

(defun %calendar-ticks (lo hi n ut->index index->ut start-p)
  "Boundaries every N indices (months or years) from the greatest <= LO to the
least >= HI."
  (let* ((i0 (* n (floor (funcall ut->index lo) n)))
         (j (if (funcall start-p hi)
                (funcall ut->index hi)
                (1+ (funcall ut->index hi))))
         (i1 (* n (ceiling j n)))
         (ticks (loop for i from i0 to i1 by n collect (funcall index->ut i))))
    (values ticks (first ticks) (car (last ticks)))))

(defun time-ticks (lo hi &key (count 5))
  "-> (values ticks nice-lo nice-hi unit step): UTC calendar boundaries that cover LO to HI,
universal times, every STEP UNITs (:SECOND :MINUTE :HOUR :DAY :WEEK :MONTH :YEAR; weeks start
on Monday), in the finest unit that needs no more than about COUNT of them. With one bound NIL
it is the other, with both 0 and 86400; equal ones are widened by a day."
  (check-type lo (or null (integer 0)))
  (check-type hi (or null (integer 0)))
  (check-type count (integer 2))
  (multiple-value-bind (lo hi) (%range lo hi 0 86400)
    (when (= lo hi)
      (setf hi (+ lo 86400)))
    (let* ((span (- hi lo))
           (row (find-if (lambda (r) (<= (/ span (third r)) count)) +time-candidates+)))
      (cond
        ((null row)
         (let* ((y0 (%ut-year lo))
                (y1 (if (%year-start-p hi) (%ut-year hi) (1+ (%ut-year hi))))
                (n (find-if (lambda (n) (<= (/ (- y1 y0) n) count))
                            (%year-steps (- y1 y0)))))
           (multiple-value-bind (ticks nice-lo nice-hi)
               (%calendar-ticks lo hi n #'%ut-year #'%year-ut #'%year-start-p)
             (values ticks nice-lo nice-hi :year n))))
        ((eq (first row) :month)
         (let ((n (second row)))
           (multiple-value-bind (ticks nice-lo nice-hi)
               (%calendar-ticks lo hi n #'%ut-month-index #'%month-index-ut #'%month-start-p)
             (values ticks nice-lo nice-hi :month n))))
        (t
         (destructuring-bind (unit step seconds) row
           (let ((nice-lo (* seconds (floor lo seconds)))
                 (nice-hi (* seconds (ceiling hi seconds))))
             (values (loop for v from nice-lo to nice-hi by seconds collect v)
                     nice-lo nice-hi unit step))))))))

;;; The domain of an axis

(defun %axis-domain (scale values amin amax &key exact)
  "-> (values d0 d1 ticks labeller) of an axis with SCALE that shows VALUES; AMIN and AMAX are
its own bounds or NIL. A bound replaces the least or greatest value; when only one is given and
it lies on or beyond the data, the other side is widened from it. The domain is the ticks' own
range but for a given bound. EXACT, a histogram's x axis: linear, and not widened to round
values."
  (let* ((vals (mapcar #'%rat values))
         (amin (and amin (%rat amin)))
         (amax (and amax (%rat amax)))
         (lo (or amin (and vals (reduce #'min vals))))
         (hi (or amax (and vals (reduce #'max vals)))))
    ;; Exactly one bound, on or beyond the data: widen the free side from it.
    (when (and (if amin (not amax) amax)
               (or (null lo) (null hi) (>= lo hi)))
      (let ((b (or amin amax))
            (up (and amin t)))
        (ecase (if exact :linear scale)
          (:linear (if up (setf hi (+ b (%widen-d b))) (setf lo (- b (%widen-d b)))))
          (:log (if up (setf hi (* b 10)) (setf lo (/ b 10))))
          (:time (if up (setf hi (+ b 86400)) (setf lo (max 0 (- b 86400))))))))
    (if exact
        (let ((lo (or lo 0))
              (hi (or hi 1)))
          (when (= lo hi)
            (setf lo (- lo 1/2) hi (+ hi 1/2)))
          (multiple-value-bind (ticks nice-lo nice-hi step) (nice-ticks lo hi)
            (declare (ignore nice-lo nice-hi))
            (values lo hi ticks (lambda (v) (format-tick v step)))))
        (ecase scale
          (:linear
           (multiple-value-bind (ticks nice-lo nice-hi step) (nice-ticks lo hi)
             (values (or amin nice-lo) (or amax nice-hi) ticks
                     (lambda (v) (format-tick v step)))))
          (:log
           (multiple-value-bind (ticks nice-lo nice-hi) (log-ticks lo hi)
             (values (or amin nice-lo) (or amax nice-hi) ticks #'format-log-tick)))
          (:time
           (multiple-value-bind (ticks nice-lo nice-hi unit)
               (time-ticks (and lo (max 0 (floor lo))) (and hi (max 0 (ceiling hi))))
             (values (or amin nice-lo) (or amax nice-hi) ticks
                     (lambda (v) (format-time-tick v unit)))))))))
