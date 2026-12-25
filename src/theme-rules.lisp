(in-package #:canvas-protocol)

;;; The theme as data (0.11.0, canvas-protocol#49), 2 of 6: which token applies.
;;;
;;; The decision is a logic-protocol (Datalog) program, one per theme.
;;;
;;; Base relations, from the theme:
;;;   (:style component variant state property token)
;;;   (:state-rank state n)       n from 0, the place in THEME-STATES
;;;   (:masks masker masked)
;;;   (:active :normal)
;;; Assumed by a query (THEME-STYLE-ASSUMPTIONS):
;;;   (:component component variant), (:active state) ...
;;; Derived, for callers:
;;;   (:live state)               active and not masked by an active state
;;;   (:applies component property token)
;;; The other derived relations are steps between them.
;;;
;;; MAKE-THEME refuses two facts of one (component variant state property), and
;;; states have distinct ranks, so :APPLIES gives at most one token per property.

(defparameter *theme-style-rules*
  '((rule (:masked ?s) :- (:masks ?m ?s) (:active ?m))
    (rule (:live ?s) :- (:active ?s) (not (:masked ?s)))
    ;; candidates: the variant asked for and the base, kept apart
    (rule (:variant-says ?c ?p ?n ?t) :-
     (:component ?c ?v) (/= ?v :base) (:style ?c ?v ?s ?p ?t) (:live ?s) (:state-rank ?s ?n))
    (rule (:base-says ?c ?p ?n ?t) :-
     (:component ?c ?v) (:style ?c :base ?s ?p ?t) (:live ?s) (:state-rank ?s ?n))
    (rule (:variant-has ?c ?p) :- (:variant-says ?c ?p ?n ?t))
    ;; among one variant's candidates the latest state wins
    (rule (:variant-outranked ?c ?p ?n) :-
     (:variant-says ?c ?p ?n ?t) (:variant-says ?c ?p ?m ?u) (< ?n ?m))
    (rule (:base-outranked ?c ?p ?n) :-
     (:base-says ?c ?p ?n ?t) (:base-says ?c ?p ?m ?u) (< ?n ?m))
    ;; the asked variant beats the base, whatever the states
    (rule (:applies ?c ?p ?t) :-
     (:variant-says ?c ?p ?n ?t) (not (:variant-outranked ?c ?p ?n)))
    (rule (:applies ?c ?p ?t) :-
     (:base-says ?c ?p ?n ?t) (not (:base-outranked ?c ?p ?n)) (not (:variant-has ?c ?p))))
  "The rules of every theme's style program.")

(defun %make-style-program (states masks styles)
  ;; The backend is named, so a caller's *LOGIC-BACKEND* cannot change a theme.
  (logic-protocol:make-program
   :backend (logic-backend-datalog:make-datalog-backend)
   :rules *theme-style-rules*
   :facts (append '((:active :normal))
                  (loop for state in states
                        for rank from 0
                        collect (list :state-rank state rank))
                  (loop for mask in masks collect (cons :masks mask))
                  (loop for fact in styles collect (cons :style fact)))))
