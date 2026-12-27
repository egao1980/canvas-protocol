(in-package #:canvas-protocol)

;;; The token rules of canvas.css, from the theme (theme-protocol).
;;;
;;; assets/canvas.css carries (THEME-TOKEN-CSS) of the default theme between its
;;; header comment and the hand-written rules. After a change to the default
;;; theme, put the new text there and update assets/SHA256SUMS.

(defun %token-properties (theme names scheme)
  (loop for name in names
        collect (cons (string-downcase name) (theme-css-value theme name :scheme scheme))))

(defun theme-token-stylesheet (&optional (theme *default-theme*))
  "A css-protocol stylesheet that declares THEME's tokens as custom properties of :root:
every light value in order, and under prefers-color-scheme: dark the values that differ."
  (let ((names (mapcar #'theme-token-name (theme-tokens theme))))
    (stack-css:css-theme-stylesheet
     (stack-css:make-css-theme
      :light (%token-properties theme names :light)
      :dark (%token-properties theme
                               (remove-if (lambda (name)
                                            (string= (theme-css-value theme name)
                                                     (theme-css-value theme name :scheme :dark)))
                                          names)
                               :dark)))))

(defun theme-token-css (&optional (theme *default-theme*))
  "THEME-TOKEN-STYLESHEET as text, one minified rule per line, ending in a newline."
  (with-output-to-string (out)
    (dolist (node (stack-css:stylesheet-rules (theme-token-stylesheet theme)))
      (stack-css:write-stylesheet node :stream out :pretty nil)
      (terpri out))))

(defparameter *sheet-token-octets*
  (stack-encoding:encode-to-octets (theme-token-css *default-theme*) :encoding :utf-8)
  "The token rules that assets/canvas.css carries, fixed when this file is loaded.")

(defun %build-theme-sheet (theme sheet)
  "SHEET, the octets of canvas.css, with its token rules replaced by THEME's."
  (let ((start (search *sheet-token-octets* sheet)))
    (unless start
      (error 'canvas-theme-error
             :message "assets/canvas.css does not carry (theme-token-css) of the default theme"))
    (concatenate '(simple-array (unsigned-byte 8) (*))
                 (subseq sheet 0 start)
                 (stack-encoding:encode-to-octets (theme-token-css theme) :encoding :utf-8)
                 (subseq sheet (+ start (length *sheet-token-octets*))))))

(defun %kept-theme-sheet (theme)
  "THEME's sheet as (canvas.css octets sha256), built on the first call and again when
canvas.css was read again. Two threads may both build it, to the same end."
  (let ((sheet (%stored-octets "canvas.css"))
        (kept (theme-annotation theme '%kept-theme-sheet)))
    (if (and kept (eq sheet (first kept)))
        kept
        (let ((octets (%build-theme-sheet theme sheet)))
          (setf (theme-annotation theme '%kept-theme-sheet)
                (list sheet octets (%octets-sha256 octets)))))))

(defmethod theme-stylesheet ((theme theme))
  "The octets of canvas.css with its token rules replaced by THEME's. The theme keeps them:
do not modify the vector."
  (second (%kept-theme-sheet theme)))

(defmethod %theme-stylesheet-sha256 ((theme theme))
  (let ((kept (%kept-theme-sheet theme)))
    ;; a subclass may have a sheet of its own
    (if (eq (second kept) (theme-stylesheet theme)) (third kept) (call-next-method))))
