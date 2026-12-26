(in-package #:canvas-protocol/tests)

;;; 0.17.0 (#71): the password field, (text-input name :secret t). No output has
;;; the value, whichever way the component is drawn. Expected HTML is written
;;; with single quotes (HTML= in vocabulary-test.lisp).

(deftest-parametrize secret-input-html
    ((expected component)
     ("<label><input type='password' name='p' autocomplete='current-password'></label>"
      (text-input "p" :secret t))
     ("<label>Password<input id='i' type='password' name='p' placeholder='p' autocomplete='current-password' required='' lang='en'></label>"
      (text-input "p" :label "Password" :value "hunter2" :placeholder "p" :required t :id "i"
                      :secret t :attrs '(:lang "en")))
     ("<label><input type='password' name='p' autocomplete='current-password'></label>"
      (text-input "p" :secret t :autocomplete :current-password))
     ("<label><input type='password' name='p' autocomplete='new-password'></label>"
      (text-input "p" :secret t :autocomplete :new-password))
     ("<label><input type='password' name='p' autocomplete='one-time-code'></label>"
      (text-input "p" :secret t :autocomplete :one-time-code))
     ("<label><input type='text' name='p' value='x'></label>"
      (text-input "p" :value "x" :secret nil)))
  (html= expected component))

(defun sign-in (&key password error)
  "A form drawn with what the visitor sent."
  (form (list (text-input "user" :value "ada")
              (text-input "password" :label "Password" :value password :error error :secret t)
              (submit-button "Sign in"))
        :link (canvas-link 'save) :id "sign-in"))

(deftest no-output-has-the-secret
  (let ((outputs '()))
    (flet ((note (what text)
             (push what outputs)
             (ok (search "type=\"password\"" text) (format nil "~A: the field is there" what))
             (ok (not (search "hunter2" text)) (format nil "~A: its value is not" what))))
      (with-fake ()
        (note "fragment" (to-html (sign-in :password "hunter2")))
        (note "page" (to-html (page (sign-in :password "hunter2"))))
        (note "event" (stack-sse:encode-sse-event
                       (fragment-event "form" (sign-in :password "hunter2"))))
        (note "error" (to-html (sign-in :password "hunter2"
                                        :error (field-error "password" "Wrong password"
                                                            :value "hunter2"))))
        (multiple-value-bind (plist errors)
            (coerce-form '(:password "hunter2") '((:password :integer)))
          (declare (ignore plist))
          (note "coercion error"
                (to-html (sign-in :password "hunter2"
                                  :error (find-field-error errors "password")))))
        ;; a subclass made as ui-protocol makes its nodes
        (note "make-instance" (to-html (make-instance 'text-input :name "password" :secret t
                                                                  :value "hunter2"))))
      (note "frozen" (freeze #'sign-in :args '(:password "hunter2"))))
    (ok (= 7 (length outputs)))))

(deftest a-secret-input-does-not-keep-the-value
  (let ((c (text-input "p" :value "hunter2" :secret t)))
    (ok (input-secret-p c))
    (ok (null (input-value c)))
    (ok (eq :current-password (input-autocomplete c))))
  (let ((c (text-input "p" :value "x")))
    (ok (not (input-secret-p c)))
    (ok (null (input-autocomplete c)))))

(defun refusal (function)
  "The report of the CANVAS-ERROR FUNCTION signals, or NIL."
  (handler-case (progn (funcall function) nil)
    (canvas-error (c) (princ-to-string c))))

(deftest-parametrize refused-secrets
    ((names thunk)
     ;; NAMES: what the report has to name
     ('("text-input" ":secret") (lambda () (textarea "t" :value "hunter2" :secret t)))
     ('(":autocomplete" ":new-password") (lambda () (text-input "p" :secret t :autocomplete :off)))
     ('(":autocomplete" ":secret") (lambda () (text-input "p" :autocomplete :new-password)))
     ('(":value") (lambda () (text-input "p" :secret t :attrs '(:value "hunter2"))))
     ('(":value") (lambda () (text-input "p" :secret t :attrs '(:value ("hunter2")))))
     ('(":autocomplete") (lambda () (text-input "p" :secret t :attrs '(:autocomplete "off")))))
  (let ((report (refusal thunk)))
    (ok report "refused")
    (dolist (name names) (ok (search name (string-downcase report)) name))
    (ok (not (search "hunter2" report)) "the report does not tell the value")))

(deftest a-type-in-attrs-is-refused
  ;; it would be written twice, and a browser keeps the first
  (let ((report (refusal (lambda () (text-input "p" :attrs '(:type "password"))))))
    (ok report)
    (ok (search ":secret t" report) "the report names the option"))
  (dolist (thunk (list (lambda () (text-input "p" :attrs '(:lang "en" :type "email")))
                       (lambda () (text-input "p" :secret t :attrs '(:type "text")))
                       (lambda () (number-input "p" :attrs '(:type "text")))
                       (lambda () (date-input "p" :attrs '(:type "text")))
                       (lambda () (checkbox "p" :attrs '(:type "text")))
                       (lambda () (switch "p" :attrs '(:type "text")))
                       (lambda () (slider "p" :attrs '(:type "text")))
                       (lambda () (combobox "p" '("a") :attrs '(:type "text")))
                       (lambda () (file-input "p" :attrs '(:type "text")))
                       (lambda () (submit-button "Go" :attrs '(:type "button")))))
    (ok (search ":type" (or (refusal thunk) ""))))
  (ok (null (refusal (lambda () (text-input "p" :attrs '(:type nil))))) "NIL writes nothing"))
