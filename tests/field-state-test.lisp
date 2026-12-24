(in-package #:canvas-protocol/tests)

;;; 0.9.0 (UN, cl-stack#1130): the new inputs and the field states of O7.
;;; Attribute order of a control: id, type, name, value, <kind>, required,
;;; <read-only>, aria-invalid, aria-describedby, then :attrs. Expected HTML is
;;; written with single quotes (DQ, HTML= in vocabulary-test.lisp).

(defun age-error ()
  "The coercion error of the field \"age\": text \"age must be an integer\"."
  (coercion-error "abc" :integer :field "age"))

;;; Every plain 0.8.1 call renders byte for byte what 0.8.1 rendered. The
;;; strings are the output of the 0.8.1 code (tag 0.8.1, 2026-12-24).

(deftest-parametrize old-inputs-unchanged
    ((expected component)
     ("<label><input type='text' name='q'></label>" (text-input "q"))
     ("<label>Query<input id='i' type='text' name='q' value='a&lt;b' placeholder='p' required='' lang='en'></label>"
      (text-input "q" :label "Query" :value "a<b" :placeholder "p" :required t :id "i"
                      :attrs '(:lang "en")))
     ("<label>Age<input type='text' name='age' value='abc' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (text-input "age" :label "Age" :value "abc" :error (age-error)))
     ("<label><input type='number' name='n'></label>" (number-input "n"))
     ("<label>N<input type='number' name='n' value='3' min='0' max='10' step='1' required=''></label>"
      (number-input "n" :label "N" :value 3 :min 0 :max 10 :step 1 :required t))
     ("<label><input type='number' name='n' value='0.5' min='0.25' max='1.5'></label>"
      (number-input "n" :value 0.5 :min 1/4 :max 1.5d0))
     ("<label><input id='n1' type='number' name='n' value='3' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (number-input "n" :value 3 :error (age-error) :id "n1"))
     ("<label>When<input type='date' name='d' value='2026-11-22'></label>"
      (date-input "d" :label "When" :value '(2026 11 22)))
     ("<label><input type='date' name='d' value='2026-01-05' min='2026-01-01' max='2026-12-31' required=''></label>"
      (date-input "d" :value "2026-01-05" :min "2026-01-01" :max '(2026 12 31) :required t))
     ("<label><input type='date' name='d' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (date-input "d" :error (age-error)))
     ("<label><input type='checkbox' name='agree' value='on'></label>" (checkbox "agree"))
     ("<label><input type='checkbox' name='agree' value='on' checked=''>I agree</label>"
      (checkbox "agree" :label "I agree" :checked t))
     ("<label><input id='cb' type='checkbox' name='agree' value='yes' aria-invalid='true' aria-describedby='age-error' lang='en'>I agree<small id='age-error' role='alert'>age must be an integer</small></label>"
      (checkbox "agree" :label "I agree" :value "yes" :error (age-error) :id "cb"
                        :attrs '(:lang "en")))
     ("<label><select name='c'><option value='r'>r</option><option value='g'>Green</option></select></label>"
      (select-input "c" '("r" ("g" . "Green"))))
     ("<label>Colour<select name='c' required=''><option value='r'>r</option><option value='g' selected=''>Green</option></select></label>"
      (select-input "c" '("r" ("g" . "Green")) :label "Colour" :value "g" :required t))
     ("<label><select id='s' name='c' aria-invalid='true' aria-describedby='age-error'><option value='r'>r</option></select><small id='age-error' role='alert'>age must be an integer</small></label>"
      (select-input "c" '("r") :error (age-error) :id "s"))
     ("<label><textarea name='t'></textarea></label>" (textarea "t"))
     ("<label>Text<textarea name='t' rows='3' placeholder='p' required=''>&lt;/textarea&gt;</textarea></label>"
      (textarea "t" :label "Text" :value "</textarea>" :rows 3 :placeholder "p" :required t))
     ("<label><textarea name='t' aria-invalid='true' aria-describedby='age-error'>x</textarea><small id='age-error' role='alert'>age must be an integer</small></label>"
      (textarea "t" :value "x" :error (age-error)))
     ("<label><input type='file' name='f'></label>" (file-input "f"))
     ("<label>File<input type='file' name='f' accept='.svg,image/*' multiple='' required=''></label>"
      (file-input "f" :label "File" :accept ".svg, image/*" :multiple t :required t))
     ("<label><input type='file' name='f' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (file-input "f" :error (age-error)))
     ("<button type='submit' name='do' value='save'>Save</button>"
      (submit-button "Save" :name "do" :value "save"))
     ("<form id='f' hx-post='/t/CANVAS-PROTOCOL/TESTS::SAVE' hx-target='#f' hx-swap='outerHTML'><label><input type='text' name='q'></label><label><input type='checkbox' name='agree' value='on' checked=''></label><button type='submit'>Go</button></form>"
      (form (list (text-input "q") (checkbox "agree" :checked t) (submit-button "Go"))
            :link (canvas-link 'save) :id "f")))
  (html= expected component))

(deftest-parametrize nil-field-states-change-nothing
    ((expected component)
     ("<label><input type='text' name='q'></label>" (text-input "q" :read-only nil :description nil))
     ("<label><input type='number' name='n'></label>"
      (number-input "n" :read-only nil :description nil))
     ("<label><input type='date' name='d'></label>" (date-input "d" :read-only nil :description nil))
     ("<label><input type='checkbox' name='agree' value='on'></label>"
      (checkbox "agree" :read-only nil :description nil :checked nil))
     ("<label><select name='c'><option value='r'>r</option></select></label>"
      (select-input "c" '("r") :read-only nil :description nil))
     ("<label><textarea name='t'></textarea></label>" (textarea "t" :read-only nil :description nil))
     ("<label><input type='file' name='f'></label>" (file-input "f" :description nil)))
  (html= expected component))

;;; The new inputs

(deftest-parametrize slider-html
    ((expected component)
     ("<label><input type='range' name='vol'></label>" (slider "vol"))
     ("<label>Volume<input id='v' type='range' name='vol' value='5' min='0' max='10' step='1' required='' lang='en'></label>"
      (slider "vol" :label "Volume" :value 5 :min 0 :max 10 :step 1 :required t :id "v"
                    :attrs '(:lang "en")))
     ;; numbers as NUMBER-INPUT prints them; MIN equal to MAX is allowed
     ("<label><input type='range' name='vol' value='0.5' min='0' max='1' step='0.25'></label>"
      (slider "vol" :value 0.5 :min 0 :max 1 :step 1/4))
     ("<label><input type='range' name='vol' min='5' max='5'></label>" (slider "vol" :min 5 :max 5))
     ("<label>Age<input type='range' name='age' value='3' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (slider "age" :label "Age" :value 3 :error (age-error))))
  (html= expected component))

(deftest-parametrize switch-html
    ((expected component)
     ;; input first, then the label text, as CHECKBOX; role follows type
     ("<label><input type='checkbox' role='switch' name='dark' value='on'></label>" (switch "dark"))
     ("<label><input type='checkbox' role='switch' name='dark' value='on' checked=''>Dark mode</label>"
      (switch "dark" :label "Dark mode" :checked t))
     ("<label><input id='sw' type='checkbox' role='switch' name='dark' value='yes' lang='en'>Dark</label>"
      (switch "dark" :label "Dark" :value "yes" :id "sw" :attrs '(:lang "en")))
     ("<label><input type='checkbox' role='switch' name='age' value='on' checked='' aria-invalid='true' aria-describedby='age-error'>Age<small id='age-error' role='alert'>age must be an integer</small></label>"
      (switch "age" :label "Age" :checked t :error (age-error))))
  (html= expected component))

(deftest-parametrize radio-group-html
    ((expected component)
     ("<fieldset><label><input type='radio' name='size' value='s'>s</label><label><input type='radio' name='size' value='m'>m</label></fieldset>"
      (radio-group "size" '("s" "m")))
     ;; OPTIONS as SELECT-INPUT's; VALUE checks its option; REQUIRED on every radio
     ("<fieldset id='rg' lang='en'><legend>Size</legend><label><input type='radio' name='size' value='s' required=''>Small</label><label><input type='radio' name='size' value='m' checked='' required=''>Medium</label></fieldset>"
      (radio-group "size" '(("s" . "Small") ("m" . "Medium")) :legend "Size" :value "m"
                          :required t :id "rg" :attrs '(:lang "en")))
     ;; a label may be anything RENDER accepts; text is escaped
     ("<fieldset><label><input type='radio' name='size' value='s'><b>S</b></label><label><input type='radio' name='size' value='m'>M &amp; up</label></fieldset>"
      (radio-group "size" (list (cons "s" (el :b nil "S")) (cons "m" "M & up"))))
     ;; a VALUE that is no option checks nothing
     ("<fieldset><label><input type='radio' name='size' value='s'>s</label></fieldset>"
      (radio-group "size" '("s") :value "xl"))
     ;; canvas-protocol#19: the error marks every radio and its fragment follows the options
     ("<fieldset><legend>Age</legend><label><input type='radio' name='age' value='1' aria-invalid='true' aria-describedby='age-error'>1</label><label><input type='radio' name='age' value='2' aria-invalid='true' aria-describedby='age-error'>2</label><small id='age-error' role='alert'>age must be an integer</small></fieldset>"
      (radio-group "age" '("1" "2") :legend "Age" :error (age-error))))
  (html= expected component))

(deftest-parametrize listbox-html
    ((expected component)
     ("<label><select name='c' size='5'><option value='r'>r</option><option value='g'>Green</option></select></label>"
      (listbox "c" '("r" ("g" . "Green"))))
     ("<label>Colour<select id='lb' name='c' size='3' required='' lang='en'><option value='r'>r</option><option value='g' selected=''>Green</option></select></label>"
      (listbox "c" '("r" ("g" . "Green")) :label "Colour" :value "g" :size 3 :required t
                   :id "lb" :attrs '(:lang "en")))
     ;; MULTIPLE: VALUE a list of strings, every member selected
     ("<label><select name='c' size='5' multiple=''><option value='r' selected=''>r</option><option value='g'>g</option><option value='b' selected=''>b</option></select></label>"
      (listbox "c" '("r" "g" "b") :multiple t :value '("r" "b")))
     ("<label><select name='c' size='5' multiple=''><option value='r'>r</option></select></label>"
      (listbox "c" '("r") :multiple t))
     ("<label><select name='age' size='2' aria-invalid='true' aria-describedby='age-error'><option value='1'>1</option></select><small id='age-error' role='alert'>age must be an integer</small></label>"
      (listbox "age" '("1") :size 2 :error (age-error))))
  (html= expected component))

(deftest-parametrize listbox-multiple-takes-one-string
    ((expected component)
     ;; with MULTIPLE a single string VALUE is a selection of one
     ("<label><select name='c' size='5' multiple=''><option value='r'>r</option><option value='g' selected=''>g</option></select></label>"
      (listbox "c" '("r" "g") :multiple t :value "g"))
     ("<label><select name='c' size='5' multiple=''><option value='r'>r</option><option value='g' selected=''>g</option></select></label>"
      (listbox "c" '("r" "g") :multiple t :value '("g")))
     ;; a value that is no option selects nothing
     ("<label><select name='c' size='5' multiple=''><option value='r'>r</option></select></label>"
      (listbox "c" '("r") :multiple t :value "x")))
  (html= expected component))

(deftest-parametrize combobox-html
    ((expected component)
     ;; the datalist id is <name>-options; the datalist follows the input inside the label
     ("<label><input type='text' name='city' list='city-options'><datalist id='city-options'><option value='Oslo'>Oslo</option><option value='ber'>Bergen</option></datalist></label>"
      (combobox "city" '("Oslo" ("ber" . "Bergen"))))
     ("<label>City<input id='cb' type='text' name='city' list='city-options' value='Os&lt;lo' placeholder='Pick' required='' lang='en'><datalist id='city-options'><option value='Oslo'>Oslo</option></datalist></label>"
      (combobox "city" '("Oslo") :label "City" :value "Os<lo" :placeholder "Pick" :required t
                       :id "cb" :attrs '(:lang "en")))
     ("<label><input type='text' name='city' list='city-options'><datalist id='city-options'></datalist></label>"
      (combobox "city" nil))
     ("<label><input type='text' name='age' list='age-options' value='x' aria-invalid='true' aria-describedby='age-error'><datalist id='age-options'><option value='1'>1</option></datalist><small id='age-error' role='alert'>age must be an integer</small></label>"
      (combobox "age" '("1") :value "x" :error (age-error))))
  (html= expected component))

(deftest-parametrize new-input-checks
    ((what thunk)
     ("slider min above max" (lambda () (slider "v" :min 10 :max 0)))
     ("slider step 0" (lambda () (slider "v" :step 0)))
     ("slider step negative" (lambda () (slider "v" :step -1)))
     ("slider name" (lambda () (slider "a b")))
     ("slider error not a condition" (lambda () (slider "v" :error "bad")))
     ("switch name" (lambda () (switch "a b")))
     ("switch error not a condition" (lambda () (switch "dark" :error "bad")))
     ("radio-group name" (lambda () (radio-group "a b" '("s"))))
     ("radio-group option not a string or cons" (lambda () (radio-group "size" '(42))))
     ("radio-group options not a list" (lambda () (radio-group "size" "sm")))
     ("listbox list value without multiple" (lambda () (listbox "c" '("r" "g") :value '("r"))))
     ("listbox size 0" (lambda () (listbox "c" '("r") :size 0)))
     ("listbox size 1.5" (lambda () (listbox "c" '("r") :size 1.5)))
     ("listbox size a string" (lambda () (listbox "c" '("r") :size "5")))
     ("listbox size NIL" (lambda () (listbox "c" '("r") :size nil)))
     ("listbox option not a string or cons" (lambda () (listbox "c" '(42))))
     ("listbox name" (lambda () (listbox "a b" '("r"))))
     ("combobox option not a string or cons" (lambda () (combobox "city" '(42))))
     ("combobox name" (lambda () (combobox "a b" '("Oslo")))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

(deftest new-inputs-are-their-own-classes
  (dolist (c (list (slider "v") (switch "dark") (radio-group "size" '("s")) (listbox "c" '("r"))
                   (combobox "city" '("Oslo"))))
    (ok (typep c 'input-component) (format nil "~A" (type-of c))))
  ;; a method on the older class never sees the new one
  (ok (not (typep (switch "dark") 'checkbox)))
  (ok (not (typep (listbox "c" '("r")) 'select-input)))
  (ok (not (typep (combobox "city" '("Oslo")) 'text-input)))
  (ok (not (typep (slider "v") 'number-input))))

(deftest new-input-readers
  (let ((s (slider "vol" :label "Volume" :value 5 :min 0 :max 10 :step 1 :required t)))
    (ok (equal "vol" (input-name s)))
    (ok (equal "Volume" (input-label s)))
    (ok (eql 5 (input-value s)))
    (ok (eql 0 (input-min s)))
    (ok (eql 10 (input-max s)))
    (ok (eql 1 (input-step s)))
    (ok (input-required-p s)))
  (let ((s (switch "dark" :checked t)))
    (ok (input-checked-p s))
    (ok (equal "on" (input-value s))))
  (let* ((options '(("s" . "Small") ("m" . "Medium")))
         (r (radio-group "size" options :legend "Size" :value "m")))
    (ok (eq options (input-options r)))
    (ok (equal "Size" (radio-group-legend r)))
    (ok (equal "m" (input-value r))))
  (let* ((options '("r" "g"))
         (l (listbox "c" options :multiple t :value '("r") :size 3)))
    (ok (eq options (input-options l)))
    (ok (input-multiple-p l))
    (ok (eql 3 (input-size l)))
    (ok (equal '("r") (input-value l))))
  (ok (eql 5 (input-size (listbox "c" '("r")))))
  (let* ((options '("Oslo"))
         (c (combobox "city" options :placeholder "Pick")))
    (ok (eq options (input-options c)))
    (ok (equal "Pick" (input-placeholder c))))
  ;; O7 readers, on old and new inputs
  (ok (input-read-only-p (text-input "q" :read-only t)))
  (ok (not (input-read-only-p (text-input "q"))))
  (ok (equal "Free text" (input-description (text-input "q" :description "Free text"))))
  (ok (null (input-description (text-input "q"))))
  (ok (input-read-only-p (slider "v" :read-only t)))
  (ok (equal "Loudness" (input-description (slider "v" :description "Loudness")))))

;;; O7: :read-only. readonly="" where HTML has it (text, number, date,
;;; textarea, combobox); aria-readonly="true" on the others. It sits after
;;; required and before aria-invalid.

(deftest-parametrize read-only-html
    ((expected component)
     ("<label><input type='text' name='q' readonly=''></label>" (text-input "q" :read-only t))
     ("<label>Query<input id='i' type='text' name='q' value='v' placeholder='p' required='' readonly='' lang='en'></label>"
      (text-input "q" :label "Query" :value "v" :placeholder "p" :required t :read-only t
                      :id "i" :attrs '(:lang "en")))
     ("<label><input type='number' name='n' value='3' min='0' max='10' step='1' required='' readonly=''></label>"
      (number-input "n" :value 3 :min 0 :max 10 :step 1 :required t :read-only t))
     ("<label><input type='date' name='d' value='2026-11-22' readonly=''></label>"
      (date-input "d" :value '(2026 11 22) :read-only t))
     ("<label><textarea name='t' rows='3' placeholder='p' required='' readonly=''>x</textarea></label>"
      (textarea "t" :value "x" :rows 3 :placeholder "p" :required t :read-only t))
     ("<label><input type='text' name='city' list='city-options' value='Oslo' readonly=''><datalist id='city-options'><option value='Oslo'>Oslo</option></datalist></label>"
      (combobox "city" '("Oslo") :value "Oslo" :read-only t))
     ;; HTML has no read-only checkbox, select, range or radio
     ("<label><input type='checkbox' name='agree' value='on' checked='' aria-readonly='true'>I agree</label>"
      (checkbox "agree" :label "I agree" :checked t :read-only t))
     ("<label><select name='c' required='' aria-readonly='true'><option value='r'>r</option></select></label>"
      (select-input "c" '("r") :required t :read-only t))
     ("<label><input type='range' name='vol' value='5' aria-readonly='true'></label>"
      (slider "vol" :value 5 :read-only t))
     ("<label><input type='checkbox' role='switch' name='dark' value='on' aria-readonly='true'>Dark</label>"
      (switch "dark" :label "Dark" :read-only t))
     ("<fieldset><label><input type='radio' name='size' value='s' aria-readonly='true'>s</label><label><input type='radio' name='size' value='m' checked='' aria-readonly='true'>m</label></fieldset>"
      (radio-group "size" '("s" "m") :value "m" :read-only t))
     ("<label><select name='c' size='5' aria-readonly='true'><option value='r'>r</option></select></label>"
      (listbox "c" '("r") :read-only t))
     ;; before aria-invalid
     ("<label><input type='text' name='age' value='abc' readonly='' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (text-input "age" :value "abc" :read-only t :error (age-error)))
     ("<label><input type='checkbox' name='age' value='on' aria-readonly='true' aria-invalid='true' aria-describedby='age-error'><small id='age-error' role='alert'>age must be an integer</small></label>"
      (checkbox "age" :read-only t :error (age-error))))
  (html= expected component))

;;; O7: :description. <small id="<name>-description">text</small> after the
;;; control and the label text, before an error fragment; the control gets
;;; aria-describedby="<name>-description", with an error
;;; "<name>-description <field>-error".

(deftest-parametrize description-html
    ((expected component)
     ("<label>Query<input type='text' name='q' aria-describedby='q-description'><small id='q-description'>Free &amp; easy</small></label>"
      (text-input "q" :label "Query" :description "Free & easy"))
     ("<label><input type='number' name='n' value='3' aria-describedby='n-description'><small id='n-description'>A count</small></label>"
      (number-input "n" :value 3 :description "A count"))
     ("<label><input type='date' name='d' aria-describedby='d-description'><small id='d-description'>A day</small></label>"
      (date-input "d" :description "A day"))
     ;; checkbox: input, label text, description
     ("<label><input type='checkbox' name='agree' value='on' aria-describedby='agree-description'>I agree<small id='agree-description'>Needed to go on</small></label>"
      (checkbox "agree" :label "I agree" :description "Needed to go on"))
     ("<label>Colour<select name='c' aria-describedby='c-description'><option value='r'>r</option></select><small id='c-description'>Pick one</small></label>"
      (select-input "c" '("r") :label "Colour" :description "Pick one"))
     ("<label><textarea name='t' aria-describedby='t-description'>x</textarea><small id='t-description'>Notes</small></label>"
      (textarea "t" :value "x" :description "Notes"))
     ("<label><input type='file' name='f' accept='.svg' aria-describedby='f-description'><small id='f-description'>SVG only</small></label>"
      (file-input "f" :accept ".svg" :description "SVG only"))
     ("<label><input type='range' name='vol' aria-describedby='vol-description'><small id='vol-description'>Loudness</small></label>"
      (slider "vol" :description "Loudness"))
     ("<label><input type='checkbox' role='switch' name='dark' value='on' aria-describedby='dark-description'>Dark<small id='dark-description'>Easier at night</small></label>"
      (switch "dark" :label "Dark" :description "Easier at night"))
     ;; radio-group: every radio is described; the description follows the options
     ("<fieldset><legend>Size</legend><label><input type='radio' name='size' value='s' aria-describedby='size-description'>s</label><label><input type='radio' name='size' value='m' aria-describedby='size-description'>m</label><small id='size-description'>Shirt size</small></fieldset>"
      (radio-group "size" '("s" "m") :legend "Size" :description "Shirt size"))
     ("<label><select name='c' size='5' aria-describedby='c-description'><option value='r'>r</option></select><small id='c-description'>Pick one</small></label>"
      (listbox "c" '("r") :description "Pick one"))
     ;; combobox: input, datalist, description
     ("<label><input type='text' name='city' list='city-options' aria-describedby='city-description'><datalist id='city-options'><option value='Oslo'>Oslo</option></datalist><small id='city-description'>Type to search</small></label>"
      (combobox "city" '("Oslo") :description "Type to search"))
     ;; with an error: description first, in aria-describedby and in the label
     ("<label>Age<input type='text' name='age' value='abc' aria-invalid='true' aria-describedby='age-description age-error'><small id='age-description'>In years</small><small id='age-error' role='alert'>age must be an integer</small></label>"
      (text-input "age" :label "Age" :value "abc" :description "In years" :error (age-error)))
     ;; the description id is the input's name, the error id the error's field (as in 0.8.1)
     ("<label><input type='number' name='n' aria-invalid='true' aria-describedby='n-description age-error'><small id='n-description'>A count</small><small id='age-error' role='alert'>age must be an integer</small></label>"
      (number-input "n" :description "A count" :error (age-error)))
     ("<fieldset><label><input type='radio' name='age' value='1' aria-invalid='true' aria-describedby='age-description age-error'>1</label><small id='age-description'>In years</small><small id='age-error' role='alert'>age must be an integer</small></fieldset>"
      (radio-group "age" '("1") :description "In years" :error (age-error)))
     ;; everything at once: required, read-only, aria-invalid, aria-describedby, :attrs
     ("<label>Age<input id='a' type='text' name='age' value='abc' required='' readonly='' aria-invalid='true' aria-describedby='age-description age-error' lang='en'><small id='age-description'>In years</small><small id='age-error' role='alert'>age must be an integer</small></label>"
      (text-input "age" :label "Age" :value "abc" :required t :read-only t
                        :description "In years" :error (age-error) :id "a" :attrs '(:lang "en")))
     ("<label><select id='s' name='age' required='' aria-readonly='true' aria-invalid='true' aria-describedby='age-description age-error' lang='en'><option value='1'>1</option></select><small id='age-description'>In years</small><small id='age-error' role='alert'>age must be an integer</small></label>"
      (select-input "age" '("1") :required t :read-only t :description "In years"
                          :error (age-error) :id "s" :attrs '(:lang "en"))))
  (html= expected component))

(deftest-parametrize description-checks
    ((what thunk)
     ("text-input description a number" (lambda () (text-input "q" :description 42)))
     ("checkbox description a symbol" (lambda () (checkbox "agree" :description :help)))
     ("select-input description a list" (lambda () (select-input "c" '("r") :description '("x"))))
     ("slider description a number" (lambda () (slider "v" :description 42)))
     ("radio-group description a number" (lambda () (radio-group "size" '("s") :description 42))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

;;; canvas-protocol#16: a field error with the application's own message

(deftest field-error-is-a-coercion-error
  (let* ((message "You must be 18 or older")
         (e (field-error "age" message :value "12")))
    (ok (typep e 'canvas-coercion-error) "returned, not signalled")
    (ok (equal "age" (coercion-error-field e)))
    (ok (equal "12" (coercion-error-value e)))
    (ok (eq :application (coercion-error-expected e)))
    (ok (equal message (coercion-error-detail e)))
    (ok (equal message (coercion-error-text e)) "the message alone, no field prefix")
    (ok (equal message (princ-to-string e)) "the report is the text, as for every coercion error"))
  (ok (null (coercion-error-value (field-error "age" "Too young")))))

(deftest field-error-renders-as-any-coercion-error
  (let* ((e (field-error "age" "Too <young>"))
         (fragment (dq "<small id='age-error' role='alert'>Too &lt;young&gt;</small>")))
    (ok (string= fragment (html (error-fragment e))))
    (ok (string= fragment (html e)) "render of the condition")
    (ok (string= (s+ (dq "<label>Age<input type='text' name='age' value='12' aria-invalid='true' aria-describedby='age-error'>")
                     fragment "</label>")
                 (html (text-input "age" :label "Age" :value "12" :error e))))
    (ok (string= (s+ (dq "<label><input type='checkbox' name='age' value='on' aria-invalid='true' aria-describedby='age-error'>")
                     fragment "</label>")
                 (html (checkbox "age" :error e))))
    (ok (string= (s+ (dq "<fieldset><label><input type='radio' name='age' value='1' aria-invalid='true' aria-describedby='age-error'>1</label>")
                     fragment "</fieldset>")
                 (html (radio-group "age" '("1") :error e))))))

(deftest field-error-is-found-by-field
  (let ((age (field-error "age" "Too young"))
        (name (field-error "name" "Taken")))
    (ok (eq age (find-field-error (list name age) "age")))
    (ok (eq name (find-field-error (list name age) "name")))
    (ok (null (find-field-error (list name age) "email")))
    ;; next to the errors COERCE-FORM collects
    (multiple-value-bind (plist errors) (coerce-form '(:n "x") '((:n :integer)))
      (declare (ignore plist))
      (let ((all (append errors (list age))))
        (ok (eq age (find-field-error all "age")))
        (ok (eq :integer (coercion-error-expected (find-field-error all "n"))))))))

;;; The mixed checkbox

(deftest-parametrize checkbox-checked-states
    ((expected component)
     ;; :mixed: aria-checked="mixed" where checked would be, and no checked attribute
     ("<label><input type='checkbox' name='all' value='on' aria-checked='mixed'>All</label>"
      (checkbox "all" :label "All" :checked :mixed))
     ("<label><input id='c' type='checkbox' name='all' value='on' aria-checked='mixed' aria-readonly='true' lang='en'></label>"
      (checkbox "all" :checked :mixed :read-only t :id "c" :attrs '(:lang "en")))
     ;; any other true value is checked, as before
     ("<label><input type='checkbox' name='all' value='on' checked=''></label>"
      (checkbox "all" :checked t))
     ("<label><input type='checkbox' name='all' value='on' checked=''></label>"
      (checkbox "all" :checked :yes))
     ("<label><input type='checkbox' name='all' value='on' checked=''></label>"
      (checkbox "all" :checked 1))
     ("<label><input type='checkbox' name='all' value='on'></label>" (checkbox "all" :checked nil)))
  (html= expected component))

(deftest mixed-checkbox-reader
  (ok (eq :mixed (input-checked-p (checkbox "all" :checked :mixed)))))
