(in-package #:canvas-protocol/tests)

;;; 0.15.0: vectors/key-chords.json through the Lisp functions and canvas-keys.js (#46), the
;;; Mod modifier (#44) and key sequences (#43).

(defun vector-rows (list)
  "The rows of LIST in the vectors file. A row is a function: field name -> value, null as NIL."
  (let ((data (stack-json:decode
               (uiop:read-file-string (key-chord-vectors-pathname) :external-format :utf-8))))
    (loop for row across (gethash list data)
          collect (let ((row row))
                    (lambda (field)
                      (let ((value (gethash field row)))
                        (cond ((eq value :null) nil)
                              ((stringp value) value)
                              ((vectorp value) (coerce value 'list))
                              (t value))))))))

(deftest chord-vectors
  (dolist (row (vector-rows "chords"))
    (let ((input (funcall row "input"))
          (chord (funcall row "chord")))
      (ok (equal chord (key-chord-p input)) (format nil "~S -> ~S" input chord)))))

(deftest resolve-vectors
  (dolist (row (vector-rows "resolve"))
    (let ((chord (funcall row "chord")))
      (ok (equal chord (key-chord chord)) "canonical")
      (ok (equal (funcall row "apple") (resolve-key-chord chord :apple)) chord)
      (ok (equal (funcall row "other") (resolve-key-chord chord :other)) chord))))

(deftest sequence-vectors
  (dolist (row (vector-rows "sequences"))
    (let ((input (funcall row "input"))
          (sequence (funcall row "sequence")))
      (ok (equal sequence (key-sequence-p input)) (format nil "~S -> ~S" input sequence)))))

(deftest event-vectors
  (dolist (row (vector-rows "events"))
    (let ((key (funcall row "key"))
          (chord (funcall row "chord")))
      (ok (equal chord (key-event-chord key :ctrl (funcall row "ctrlKey") :alt (funcall row "altKey")
                                            :shift (funcall row "shiftKey") :meta (funcall row "metaKey")
                                            :composing (funcall row "isComposing")))
          (format nil "~S -> ~S" key chord)))))

(deftest vectors-through-the-keys-script
  ;; the same rows through canvas-keys.js on a stub page
  (handler-case (stack-process:run '("node" "--version"))
    (error () (skip "no Node.js here"))
    (:no-error (&rest values)
      (declare (ignore values))
      (multiple-value-bind (code output)
          (stack-process:run '("node" "tests/keys-script.mjs")
                             :directory (asdf:system-source-directory "canvas-protocol"))
        (ok (eql 0 code) (map 'string #'code-char output))))))

(deftest mod-in-keys
  (ok (equal "Mod+s Ctrl+z" (getf (hx-get "/a" :keys '("mod+S" "ctrl+z")) :data-canvas-keys))
      "the view resolves Mod")
  (ok (signals (resolve-key-chord "Mod+s" :macos) 'canvas-error))
  (ok (signals (resolve-key-chord "Mod" :apple) 'canvas-error)))

(deftest key-sequences
  (ok (equal '("Ctrl+k" "Mod+s") (key-sequence '("ctrl+K" "mod+s"))) "a list of chords")
  (ok (equal "Ctrl+k Mod+s" (key-sequence-string '("ctrl+K" "mod+s"))))
  (ok (equal "Ctrl+k Ctrl+s" (key-sequence-string "ctrl+K ctrl+S")))
  (dolist (bad (list nil '() 'g 42 '("g" 1) '("g g") '("g" . "g") '("") "" "g  g"))
    (ok (signals (key-sequence bad) 'canvas-error) (format nil "~S" bad))
    (ok (null (key-sequence-p bad))))
  (ok (signals (hx-get "/a" :keys "g g") 'canvas-error) ":keys are alternatives, never a sequence"))
