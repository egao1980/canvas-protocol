(in-package #:canvas-protocol)

;;; Inputs and forms. NAME matches [A-Za-z0-9_.-]+ (else CANVAS-ERROR).
;;; Every input is wrapped in <label> (label text first, input after;
;;; checkbox: input first, then the text). Input attribute order:
;;; type name value <kind-specific> required aria-invalid aria-describedby
;;; (with the 0.9.0 field states: see below).
;;;
;;; text-input   <label>L<input type="text" name="N" [value] [placeholder] [required=""]></label>
;;; number-input <input type="number" name [value] [min] [max] [step] [required]>
;;; date-input   <input type="date" name [value] [min] [max] [required]>; a value
;;;              (y m d) list prints YYYY-MM-DD; a string passes as is
;;; checkbox     <label><input type="checkbox" name value="VALUE" [checked=""]>L</label>; value default "on"
;;; select-input <label>L<select name="N" [required]><option value="v" [selected=""]>label</option>...</select></label>;
;;;              OPTIONS strings or (value . label)
;;; textarea     <label>L<textarea name="N" [rows] [placeholder] [required]>value</textarea></label>
;;; submit-button <button type="submit" [name] [value]>label</button>
;;; form         <form [id] hx-post="URL" [hx-target] [hx-swap]>children</form>;
;;;              with ID and no TARGET: hx-target="#ID" hx-swap="outerHTML";
;;;              explicit TARGET / SWAP win; no ID and no TARGET: hx-post only.
;;;              LINK resolving to NIL: no hx attributes.
;;; ERROR (a CANVAS-COERCION-ERROR) on an input: aria-invalid="true"
;;; aria-describedby="<field>-error" on the control and ERROR-FRAGMENT as the
;;; label's last child. ERROR-FRAGMENT:
;;;   <small id="<field>-error" role="alert">COERCION-ERROR-TEXT</small>
;;;
;;; COERCE-PARAM value type &key field default required min max choices
;;; - VALUE a string or NIL. NIL or "" (after trimming spaces/tabs) is missing:
;;;   REQUIRED -> error :required, else DEFAULT.
;;; - :string the string (untrimmed); :integer [+-]?[0-9]+ (trimmed);
;;;   :float [+-]?(digits[.digits*]|.digits)([eE][+-]?digits)? -> DOUBLE-FLOAT;
;;;   :boolean on/true/1/yes -> T, off/false/0/no -> NIL (case-insensitive);
;;;   :date YYYY-MM-DD, a real Gregorian date -> (y m d);
;;;   :choice member of CHOICES (strings or (value . label); compared with
;;;   STRING=) -> the value string; detail = the list of values.
;;;   TEST (0.15.0, #17), for example #'STRING-EQUAL: with no STRING= member,
;;;   the first choice for which (TEST value choice) holds, as it is listed.
;;;   MIN / MAX (numbers) check :integer and :float results -> :min / :max.
;;;   Never the Lisp reader. Unknown TYPE -> CANVAS-ERROR (not a coercion error).
;;; - Failure: CANVAS-COERCION-ERROR (field value expected detail) signalled
;;;   with ERROR inside restarts USE-VALUE (v) -> v and USE-DEFAULT () -> DEFAULT.
;;; COERCE-FORM params specs -> (values plist errors). SPECS: (key type . keys)
;;; where keys are COERCE-PARAM's (:field defaults to the lowercased key name).
;;; The plist holds every spec key in spec order; each coercion error is
;;; collected (in spec order) and USE-DEFAULT taken. FIND-FIELD-ERROR errors
;;; field -> the error for FIELD or NIL.
;;;
;;; ---- 0.2.0 (HX2): file uploads ----
;;;
;;; file-input   <label>L<input type="file" name="N" [accept="A"] [multiple=""]
;;;              [required=""] [aria-invalid aria-describedby]></label>
;;;   (file-input name &key label accept multiple required description error id
;;;   attrs).
;;;   No value (browsers never let a page preset a file). ACCEPT: NIL, a
;;;   string (split at "," into entries) or a list of strings (one entry
;;;   each); every entry is trimmed of spaces and must be
;;;     an extension  "." [A-Za-z0-9] [A-Za-z0-9._+-]*        (".svg", ".tar.gz")
;;;     a media type  TYPE "/" SUBTYPE, TYPE a token, SUBTYPE a token or "*"
;;;                   ("image/svg+xml", "image/*"); token = [A-Za-z0-9]
;;;                   followed by [A-Za-z0-9!#$&^_.+-]*; no parameters
;;;   else CANVAS-ERROR at construction (as is an empty list of entries).
;;;   The attribute is the trimmed entries joined with "," in the given order,
;;;   case kept. MULTIPLE: a generalized boolean.
;;;
;;; form: when the rendered children hold an <input> whose type attribute is
;;;   "file" (any case) at any depth -- a FILE-INPUT or a raw node -- the form
;;;   element gets enctype="multipart/form-data" after its hx attributes and
;;;   before the caller's attrs (also when the link resolves to NIL). htmx
;;;   2.0.11 sends a form with that enctype as multipart FormData (its
;;;   usesFormData test), so no hx-encoding attribute is needed. Forms without
;;;   a file input are unchanged.
;;;
;;; UPLOADED-FILE (a struct, read-only slots):
;;;   FILENAME    the client's file name reduced to its last path segment (the
;;;               text after the last "/" or "\"), control characters removed;
;;;               NIL when that leaves nothing. Never used as a path here.
;;;               mime-protocol >= 0.3.1 gives a browser's name as it was
;;;               sent: raw UTF-8, backslashes kept, %22 %0D %0A as " CR LF
;;;               (mime-protocol#14).
;;;   MEDIA-TYPE  lowercase "type/subtype" without parameters
;;;               (STACK-MIME:MEDIA-TYPE-ESSENTIALS of the part's Content-Type),
;;;               "application/octet-stream" when the part has none.
;;;   SIZE        octets, a non-negative integer.
;;;   OCTETS      the content as a (simple-array (unsigned-byte 8) (*)), or NIL
;;;               when PATH holds it.
;;;   PATH        a pathname of a server-spooled copy, or NIL. canvas-protocol
;;;               never writes files; a codec that spools large parts sets it.
;;;
;;; COERCE-PARAM value :file &key field default required max-size accept multiple
;;; (MIN MAX CHOICES are ignored for :file; MAX-SIZE ACCEPT MULTIPLE are ignored
;;; for the other types.)
;;; - VALUE items: NIL; a string; a STACK-MIME:MIME-ENTITY (a multipart part,
;;;   as mime-protocol's PARSE-MIME returns it); an UPLOADED-FILE. Any other
;;;   object -> CANVAS-ERROR (a server bug, not user input).
;;; - Missing: NIL, "", or a part whose disposition filename is "" (what a
;;;   browser sends for a file input left empty). Missing -> REQUIRED: error
;;;   :required, else DEFAULT.
;;; - A non-empty string, or a part without a filename parameter (a plain text
;;;   field) -> error :file. So does a list when MULTIPLE is NIL.
;;; - A part with a filename -> a fresh UPLOADED-FILE: FILENAME from
;;;   STACK-MIME:DISPOSITION-FILENAME as above, MEDIA-TYPE, OCTETS = the part's
;;;   decoded content (STACK-MIME:MIME-CONTENT; NIL -> empty), SIZE its length,
;;;   PATH NIL. An UPLOADED-FILE is taken as it is (the same object).
;;; - Then, in this order: MAX-SIZE (NIL or a non-negative integer, else
;;;   CANVAS-ERROR) -> SIZE above it signals CANVAS-UPLOAD-TOO-LARGE
;;;   (expected :max-size, detail MAX-SIZE, size SIZE); ACCEPT (the FILE-INPUT
;;;   entry rules; invalid -> CANVAS-ERROR before VALUE is looked at) -> no
;;;   entry matches: error :accept, detail the entry strings. An entry ".ext"
;;;   matches a FILENAME ending in it (case-insensitive; a NIL filename matches
;;;   no extension); "type/*" matches a MEDIA-TYPE of that type; "type/sub"
;;;   matches it exactly (case-insensitive).
;;; - MULTIPLE NIL -> the UPLOADED-FILE. MULTIPLE true -> VALUE is one item or
;;;   a list of items; missing items are dropped; none left is missing (as
;;;   above); otherwise a list of UPLOADED-FILEs in the given order, each
;;;   checked in turn; the first failure is signalled with :value that item.
;;; - Errors are CANVAS-COERCION-ERRORs signalled with ERROR inside the
;;;   restarts USE-VALUE (v) -> v and USE-DEFAULT () -> DEFAULT, for the whole
;;;   field, exactly like the other types; FIELD names the field in the text
;;;   ("photo must be at most 1048576 bytes"). COERCE-FORM and ERROR-FRAGMENT
;;;   work unchanged, so an upload error renders next to its FILE-INPUT.
;;; The request body limit stays the server's (rpc-backend-htmx's
;;; :max-body-bytes, 413); MAX-SIZE is the per-field limit on top of it.

;;; ---- 0.9.0 (cl-stack#1130): new inputs and field states ----
;;;
;;; slider       <label>L<input type="range" name [value] [min] [max] [step]></label>;
;;;              MIN MAX STEP NIL or numbers, MIN not above MAX, STEP positive
;;; switch       <label><input type="checkbox" role="switch" name value="VALUE"
;;;              [checked=""]>L</label>; value default "on". Not a CHECKBOX
;;; radio-group  <fieldset [id]>[<legend>LEGEND</legend>]<label><input type="radio"
;;;              name="N" value="V" [checked=""]>LABEL</label>...</fieldset> (#19);
;;;              ATTRS go on the <fieldset>, the field states on every radio, the
;;;              description and the error fragment after the options
;;; listbox      <label>L<select name="N" size="S" [multiple=""]><option ...>...</select></label>;
;;;              SIZE a positive integer, default 5; VALUE a string, or with
;;;              MULTIPLE a list of strings too. Not a SELECT-INPUT
;;; combobox     <label>L<input type="text" name="N" list="N-options" [value]
;;;              [placeholder]><datalist id="N-options"><option value="v">label</option>
;;;              ...</datalist></label>
;;; OPTIONS are SELECT-INPUT's everywhere: strings or (value . label).
;;; Checked at construction, else CANVAS-ERROR: OPTIONS; SLIDER's MIN, MAX and
;;; STEP; LISTBOX's VALUE and SIZE. The VALUE of a SLIDER, RADIO-GROUP or
;;; COMBOBOX is not checked: a rejected request string renders again, as in
;;; NUMBER-INPUT.
;;;
;;; Field states, on old and new inputs. The full attribute order is
;;;   id type name value <kind-specific> required <read-only> aria-invalid
;;;   aria-describedby, then ATTRS (%STATE-ATTRS; SWITCH has its role after type).
;;; - READ-ONLY: readonly="" on text-input number-input date-input textarea
;;;   combobox; aria-readonly="true" on the others. FILE-INPUT takes none.
;;; - DESCRIPTION (a string): <small id="<name>-description">text</small> after
;;;   the control, before the error fragment, and aria-describedby=
;;;   "<name>-description", with an error "<name>-description <field>-error".
;;; - CHECKBOX :checked :mixed -> aria-checked="mixed" and no checked attribute;
;;;   any other true value is checked.
;;; - FIELD-ERROR field message &key value (#16) -> a CANVAS-COERCION-ERROR, not
;;;   signalled: EXPECTED :application, DETAIL and COERCION-ERROR-TEXT are
;;;   MESSAGE alone. FIELD follows the NAME rule, MESSAGE is a string, else
;;;   CANVAS-ERROR. Every ERROR takes it.

;;; ---- 0.17.0 (#71): the password field ----
;;;
;;; (text-input name :secret t) -> <input type="password" name [placeholder]
;;; autocomplete="current-password" ...>. :AUTOCOMPLETE is :current-password,
;;; :new-password or :one-time-code. The value is never rendered, and the
;;; constructor does not keep it. HTML has no password form of a textarea:
;;; (textarea ... :secret t) is a CANVAS-ERROR.
;;; ATTRS with :type on a control that writes its own type is a CANVAS-ERROR:
;;; the attribute would be there twice, and a browser keeps the first.

(defclass input-component (component)
  ((name :initarg :name :reader input-name)
   (label :initarg :label :initform nil :reader input-label)
   (value :initarg :value :initform nil :reader input-value)
   (required :initarg :required :initform nil :reader input-required-p)
   (error :initarg :error :initform nil :reader input-error)
   ;; 0.9.0: field states
   (read-only :initarg :read-only :initform nil :reader input-read-only-p)
   (description :initarg :description :initform nil :reader input-description)))

(defclass text-input (input-component)
  ((placeholder :initarg :placeholder :initform nil :reader input-placeholder)
   ;; 0.17.0: the password field
   (secret :initarg :secret :initform nil :reader input-secret-p)
   (autocomplete :initarg :autocomplete :initform nil :reader %input-autocomplete
                 :documentation "What was asked for; INPUT-AUTOCOMPLETE adds the default.")))

(defun text-input (name &key label value placeholder required read-only description error id attrs
                          secret autocomplete)
  (%make 'text-input :name name :label label :value (and (not secret) value)
                     :placeholder placeholder
                     :required required :read-only read-only :description description
                     :error error :id id :attrs attrs
                     :secret secret :autocomplete autocomplete))

(defun input-autocomplete (input)
  "The autocomplete keyword a secret TEXT-INPUT is drawn with; NIL for a plain one."
  (and (input-secret-p input)
       (or (%input-autocomplete input) :current-password)))

(defclass number-input (input-component)
  ((min :initarg :min :initform nil :reader input-min)
   (max :initarg :max :initform nil :reader input-max)
   (step :initarg :step :initform nil :reader input-step)))

(defun number-input (name &key label value min max step required read-only description error id attrs)
  (%make 'number-input :name name :label label :value value :min min :max max :step step
                       :required required :read-only read-only :description description
                       :error error :id id :attrs attrs))

(defclass date-input (input-component)
  ((min :initarg :min :initform nil :reader input-min)
   (max :initarg :max :initform nil :reader input-max)))

(defun date-input (name &key label value min max required read-only description error id attrs)
  (%make 'date-input :name name :label label :value value :min min :max max
                     :required required :read-only read-only :description description
                     :error error :id id :attrs attrs))

(defclass checkbox (input-component)
  ((checked :initarg :checked :initform nil :reader input-checked-p)))

(defun checkbox (name &key label checked (value "on") read-only description error id attrs)
  (%make 'checkbox :name name :label label :checked checked :value value
                   :read-only read-only :description description
                   :error error :id id :attrs attrs))

(defclass select-input (input-component)
  ((options :initarg :options :reader input-options)))

(defun select-input (name options &key label value required read-only description error id attrs)
  (%make 'select-input :name name :options options :label label :value value
                       :required required :read-only read-only :description description
                       :error error :id id :attrs attrs))

(defclass textarea (input-component)
  ((rows :initarg :rows :initform nil :reader input-rows)
   (placeholder :initarg :placeholder :initform nil :reader input-placeholder)))

(defun textarea (name &key label value rows placeholder required read-only description error id attrs
                        secret)
  (when secret
    (%canvas-error "a textarea cannot hide its text, HTML has no password form of it: use (text-input ~S :secret t)"
                   name))
  (%make 'textarea :name name :label label :value value :rows rows :placeholder placeholder
                   :required required :read-only read-only :description description
                   :error error :id id :attrs attrs))

(defclass file-input (input-component)
  ((accept :initarg :accept :initform nil :reader input-accept)
   (multiple :initarg :multiple :initform nil :reader input-multiple-p)))

(defun file-input (name &key label accept multiple required description error id attrs)
  (%make 'file-input :name name :label label :accept accept :multiple multiple
                     :required required :description description
                     :error error :id id :attrs attrs))

;;; 0.9.0: SWITCH is not a CHECKBOX and LISTBOX is not a SELECT-INPUT, so a
;;; method on the older class never sees the new one.

(defclass slider (input-component)
  ((min :initarg :min :initform nil :reader input-min)
   (max :initarg :max :initform nil :reader input-max)
   (step :initarg :step :initform nil :reader input-step)))

(defun slider (name &key label value min max step required read-only description error id attrs)
  (%make 'slider :name name :label label :value value :min min :max max :step step
                 :required required :read-only read-only :description description
                 :error error :id id :attrs attrs))

(defclass switch (input-component)
  ((checked :initarg :checked :initform nil :reader input-checked-p)))

(defun switch (name &key label checked (value "on") read-only description error id attrs)
  (%make 'switch :name name :label label :checked checked :value value
                 :read-only read-only :description description
                 :error error :id id :attrs attrs))

(defclass radio-group (input-component)
  ((options :initarg :options :reader input-options)
   (legend :initarg :legend :initform nil :reader radio-group-legend)))

(defun radio-group (name options &key legend value required read-only description error id attrs)
  (%make 'radio-group :name name :options options :legend legend :value value
                      :required required :read-only read-only :description description
                      :error error :id id :attrs attrs))

(defclass listbox (input-component)
  ((options :initarg :options :reader input-options)
   (multiple :initarg :multiple :initform nil :reader input-multiple-p)
   (size :initarg :size :initform 5 :reader input-size)))

(defun listbox (name options &key label value multiple (size 5) required read-only description
                               error id attrs)
  (%make 'listbox :name name :options options :label label :value value
                  :multiple multiple :size size
                  :required required :read-only read-only :description description
                  :error error :id id :attrs attrs))

(defclass combobox (input-component)
  ((options :initarg :options :reader input-options)
   (placeholder :initarg :placeholder :initform nil :reader input-placeholder)))

(defun combobox (name options &key label value placeholder required read-only description
                                error id attrs)
  (%make 'combobox :name name :options options :label label :value value
                   :placeholder placeholder
                   :required required :read-only read-only :description description
                   :error error :id id :attrs attrs))

(defun field-error (field message &key value)
  "0.9.0 (#16): a CANVAS-COERCION-ERROR that is not signalled; EXPECTED :application, DETAIL and COERCION-ERROR-TEXT are MESSAGE."
  (%check-field-name field)
  (unless (stringp message)
    (%canvas-error "a field error's message must be a string: ~S" message))
  (make-condition 'canvas-coercion-error :field field :value value
                                         :expected :application :detail message))

(defstruct (uploaded-file (:constructor make-uploaded-file
                              (&key filename (media-type "application/octet-stream")
                                    (size 0) octets path)))
  "One uploaded file. See the file header."
  (filename nil :type (or null string) :read-only t)
  (media-type "application/octet-stream" :type string :read-only t)
  (size 0 :type (integer 0) :read-only t)
  (octets nil :type (or null (simple-array (unsigned-byte 8) (*))) :read-only t)
  (path nil :type (or null pathname) :read-only t))

(defclass submit-button (component)
  ((label :initarg :label :reader submit-label)
   (name :initarg :name :initform nil :reader submit-name)
   (value :initarg :value :initform nil :reader submit-value)))

(defun submit-button (label &key name value id attrs)
  (%make 'submit-button :label label :name name :value value :id id :attrs attrs))

(defclass form (container-component)
  ((link :initarg :link :initform nil :reader form-link)
   (target :initarg :target :initform nil :reader form-target)
   (swap :initarg :swap :initform nil :reader form-swap)))

(defun form (children &key link id target swap attrs)
  (%make 'form :children children :link link :id id :target target :swap swap :attrs attrs))

;;; Validation

(defun %field-name-p (name)
  (flet ((ok (c) (or (%ascii-alnum-p c) (find c "_.-"))))
    (%token-p name #'ok #'ok)))

(defun %check-field-name (name)
  (unless (%field-name-p name)
    (%canvas-error "field name must match [A-Za-z0-9_.-]+, not ~S" name)))

(defun %option-value (option) (if (consp option) (car option) option))
(defun %option-label (option) (if (consp option) (cdr option) option))

(defun %attrs-write-p (c name)
  "C's caller attributes write the attribute NAME, a string."
  (let ((attrs (component-attrs c)))
    (and (%plist-p attrs)
         (loop for (key value) on attrs by #'cddr
                 thereis (and value (symbolp key) (string-equal key name))))))

(defun %refuse-type (c)
  "CANVAS-ERROR when C's caller attributes have a :type: C writes its own."
  (when (%attrs-write-p c "type")
    (%canvas-error "~(~A~) writes its own type attribute, so :attrs cannot have :type. A password field is (text-input name :secret t)"
                   (type-of c))))

(defmethod validate-component :before ((c text-input))
  ;; before the check of ATTRS, whose report shows a bad value
  (let ((asked (%input-autocomplete c))
        (known '(:current-password :new-password :one-time-code)))
    (cond ((input-secret-p c)
           (unless (or (null asked) (member asked known))
             (%canvas-error "text-input :autocomplete must be one of ~{~S~^, ~}: ~S" known asked))
           (when (%attrs-write-p c "value")
             (%canvas-error "a secret text-input never renders a value: leave :value out of :attrs"))
           (when (%attrs-write-p c "autocomplete")
             (%canvas-error "a secret text-input writes its own autocomplete: use the option :autocomplete, one of ~{~S~^, ~}"
                            known)))
          (asked
           (%canvas-error "text-input :autocomplete is for a password field, with :secret t; for another one use :attrs '(:autocomplete ...)")))))

(defmethod validate-component :before ((c input-component))
  ;; a radio-group's attrs go on its fieldset; the other three have no type
  (unless (typep c '(or select-input listbox textarea radio-group))
    (%refuse-type c)))

(defmethod validate-component :before ((c submit-button))
  (%refuse-type c))

(defmethod validate-component ((c input-component))
  (%check-field-name (input-name c))
  (let ((err (input-error c)))
    (unless (or (null err) (typep err 'canvas-coercion-error))
      (%canvas-error "input :error must be a canvas-coercion-error: ~S" err)))
  (let ((description (input-description c)))
    (unless (or (null description) (stringp description))
      (%canvas-error "input :description must be a string: ~S" description)))
  (call-next-method))

(defun %check-options (what options)
  "CANVAS-ERROR unless OPTIONS is a list of strings or (value . label) conses."
  (unless (and (%proper-list-p options)
               (every (lambda (o) (stringp (%option-value o))) options))
    (%canvas-error "~A options must be strings or (value . label) conses: ~S" what options)))

(defmethod validate-component ((c select-input))
  (%check-options "select" (input-options c))
  (call-next-method))

(defmethod validate-component ((c slider))
  (let ((min (input-min c)) (max (input-max c)) (step (input-step c)))
    (unless (and (typep min '(or null real)) (typep max '(or null real))
                 (or (null min) (null max) (<= min max)))
      (%canvas-error "slider :min and :max must be numbers, :min not above :max: ~S, ~S" min max))
    (unless (or (null step) (and (realp step) (plusp step)))
      (%canvas-error "slider :step must be a positive number: ~S" step)))
  (call-next-method))

(defmethod validate-component ((c radio-group))
  (%check-options "radio-group" (input-options c))
  (call-next-method))

(defmethod validate-component ((c listbox))
  (%check-options "listbox" (input-options c))
  (let ((value (input-value c)) (size (input-size c)))
    (unless (or (null value) (stringp value)
                (and (input-multiple-p c) (%proper-list-p value) (every #'stringp value)))
      (%canvas-error "listbox :value must be a string, or with :multiple a list of strings: ~S"
                     value))
    (unless (typep size '(integer 1))
      (%canvas-error "listbox :size must be a positive integer: ~S" size)))
  (call-next-method))

(defmethod validate-component ((c combobox))
  (%check-options "combobox" (input-options c))
  (call-next-method))

(defun %accept-token-p (string)
  "STRING is a media-type token as the file header defines it:
[A-Za-z0-9] followed by [A-Za-z0-9!#$&^_.+-]*."
  (%token-p string #'%ascii-alnum-p
            (lambda (c) (or (%ascii-alnum-p c) (find c "!#$&^_.+-")))))

(defun %accept-entry-p (entry)
  "ENTRY is \".ext\" (\".\" [A-Za-z0-9] [A-Za-z0-9._+-]*) or TYPE \"/\" (SUBTYPE | \"*\")."
  (if (and (plusp (length entry)) (char= (char entry 0) #\.))
      (%token-p (subseq entry 1) #'%ascii-alnum-p
                (lambda (c) (or (%ascii-alnum-p c) (find c "._+-"))))
      (let ((slash (position #\/ entry)))
        (and slash
             (%accept-token-p (subseq entry 0 slash))
             (let ((subtype (subseq entry (1+ slash))))
               (or (string= subtype "*") (%accept-token-p subtype)))))))

(defun %accept-entries (accept)
  "ACCEPT (NIL, a string or a list of strings) -> the list of trimmed entries,
validated; invalid -> CANVAS-ERROR. See the file header."
  (when accept
    (let ((entries (cond ((stringp accept) (%split accept #\,))
                         ((and (%proper-list-p accept) (every #'stringp accept)) accept)
                         (t (%canvas-error "accept must be NIL, a string or a list of strings: ~S"
                                           accept)))))
      (loop for entry in entries
            for trimmed = (string-trim " " entry)
            unless (%accept-entry-p trimmed)
              do (%canvas-error "invalid accept entry ~S (want .ext, type/subtype or type/*)" entry)
            collect trimmed))))

(defmethod validate-component ((c file-input))
  (%accept-entries (input-accept c))
  (call-next-method))

(defmethod validate-component ((c submit-button))
  (when (submit-name c) (%check-field-name (submit-name c)))
  (call-next-method))

(defmethod validate-component ((c form))
  (let ((link (form-link c)))
    (unless (or (null link) (canvas-link-p link))
      (%canvas-error "form :link must be a canvas-link: ~S" link))
    (unless (or (null (form-target c)) (stringp (form-target c)))
      (%canvas-error "form :target must be a string: ~S" (form-target c)))
    (when (form-swap c) (hx-swap-value (form-swap c))))
  (call-next-method))

;;; Rendering

(defun %number-attr (value)
  "A number for an attribute: integers as is, other reals in plain decimal notation."
  (typecase value
    (integer value)
    (real (let ((*read-default-float-format* 'double-float))
            (format nil "~F" (coerce value 'double-float))))
    (t value)))

(defun %date-attr (value)
  (if (and (consp value) (= 3 (length value)) (every #'integerp value))
      (format nil "~4,'0D-~2,'0D-~2,'0D" (first value) (second value) (third value))
      value))

(defgeneric %read-only-attrs (input)
  (:documentation "The attributes a true :READ-ONLY adds to INPUT's control: readonly
where HTML has it, else aria-readonly; none on a file input.")
  (:method ((c input-component)) '(:aria-readonly "true"))
  (:method ((c text-input)) '(:readonly t))
  (:method ((c number-input)) '(:readonly t))
  (:method ((c date-input)) '(:readonly t))
  (:method ((c textarea)) '(:readonly t))
  (:method ((c combobox)) '(:readonly t))
  (:method ((c file-input)) '()))

(defun %description-id (c)
  (%str (input-name c) "-description"))

(defun %described-p (c)
  "C has a description; \"\" is none (0.15.0, #39)."
  (plusp (length (input-description c))))

(defun %state-attrs (c)
  "The field states of C's control, in order: required, read-only, aria-invalid, aria-describedby."
  (let* ((err (input-error c))
         (ids (append (when (%described-p c) (list (%description-id c)))
                      (when err (list (%str (coercion-error-field err) "-error"))))))
    (append (list :required (and (input-required-p c) t))
            (when (input-read-only-p c) (%read-only-attrs c))
            (list :aria-invalid (and err "true")
                  :aria-describedby (and ids (format nil "~{~A~^ ~}" ids))))))

(defun %control-attrs (c type &rest kind)
  "Input attributes: id, type, name, value, KIND, the field states, then the caller's attrs."
  (append (list :id (component-id c))
          (when type (list :type type))
          (list :name (input-name c))
          kind
          (%state-attrs c)
          (component-attrs c)))

(defun %field-trailer (c)
  "What follows C's control: the description, then the error fragment."
  (list (when (%described-p c)
          (el :small (list :id (%description-id c)) (input-description c)))
        (when (input-error c) (error-fragment (input-error c)))))

(defun %labelled (c control &key control-first)
  (if control-first
      (el :label nil control (input-label c) (%field-trailer c))
      (el :label nil (input-label c) control (%field-trailer c))))

(defmethod render ((c text-input))
  (let ((secret (input-secret-p c))
        (autocomplete (input-autocomplete c)))
    (%labelled c (el :input (%control-attrs c (if secret "password" "text")
                                            :value (and (not secret) (input-value c))
                                            :placeholder (input-placeholder c)
                                            :autocomplete (and autocomplete
                                                               (string-downcase autocomplete)))))))

(defmethod render ((c number-input))
  (%labelled c (el :input (%control-attrs c "number" :value (%number-attr (input-value c))
                                          :min (%number-attr (input-min c))
                                          :max (%number-attr (input-max c))
                                          :step (%number-attr (input-step c))))))

(defmethod render ((c date-input))
  (%labelled c (el :input (%control-attrs c "date" :value (%date-attr (input-value c))
                                          :min (%date-attr (input-min c))
                                          :max (%date-attr (input-max c))))))

(defmethod render ((c checkbox))
  (let* ((checked (input-checked-p c))
         (mixed (eq checked :mixed)))
    (%labelled c (el :input (%control-attrs c "checkbox" :value (input-value c)
                                                         :checked (and checked (not mixed))
                                                         :aria-checked (and mixed "mixed")))
               :control-first t)))

(defun %option-elements (c selected)
  "C's options as <option>s; the values in the list SELECTED are selected."
  (loop for option in (input-options c)
        for v = (%option-value option)
        collect (el :option (list :value v
                                  :selected (and (member v selected :test #'equal) t))
                    (%option-label option))))

(defmethod render ((c select-input))
  (%labelled c (el :select (%control-attrs c nil)
                   (%option-elements c (list (input-value c))))))

(defmethod render ((c textarea))
  (%labelled c (el :textarea (%control-attrs c nil :rows (input-rows c)
                                             :placeholder (input-placeholder c))
                   (input-value c))))

(defmethod render ((c file-input))
  (let ((entries (%accept-entries (input-accept c))))
    (%labelled c (el :input (%control-attrs c "file"
                                            :accept (and entries (format nil "~{~A~^,~}" entries))
                                            :multiple (and (input-multiple-p c) t))))))

(defmethod render ((c slider))
  (%labelled c (el :input (%control-attrs c "range" :value (%number-attr (input-value c))
                                                    :min (%number-attr (input-min c))
                                                    :max (%number-attr (input-max c))
                                                    :step (%number-attr (input-step c))))))

(defmethod render ((c switch))
  ;; role follows type, so the attributes are written out here
  (%labelled c (el :input (append (list :id (component-id c) :type "checkbox" :role "switch"
                                        :name (input-name c) :value (input-value c)
                                        :checked (and (input-checked-p c) t))
                                  (%state-attrs c)
                                  (component-attrs c)))
             :control-first t))

(defmethod render ((c radio-group))
  ;; id and attrs belong to the <fieldset>, the field states to every radio
  (el :fieldset (%own c)
      (when (radio-group-legend c)
        (el :legend nil (radio-group-legend c)))
      (loop for option in (input-options c)
            for v = (%option-value option)
            collect (el :label nil
                        (el :input (append (list :type "radio" :name (input-name c) :value v
                                                 :checked (equal v (input-value c)))
                                           (%state-attrs c)))
                        (%option-label option)))
      (%field-trailer c)))

(defmethod render ((c listbox))
  (let ((value (input-value c)))
    (%labelled c (el :select (%control-attrs c nil :size (input-size c)
                                                   :multiple (and (input-multiple-p c) t))
                     (%option-elements c (if (listp value) value (list value)))))))

(defmethod render ((c combobox))
  (let ((list-id (%str (input-name c) "-options")))
    (%labelled c (list (el :input (%control-attrs c "text" :list list-id
                                                           :value (input-value c)
                                                           :placeholder (input-placeholder c)))
                       (el :datalist (list :id list-id) (%option-elements c '()))))))

(defmethod render ((c submit-button))
  (el :button (%own c :type "submit" :name (submit-name c) :value (submit-value c))
      (submit-label c)))

(defun %holds-file-input-p (nodes)
  "NODES (a RENDER result) hold, at any depth, an <input> whose type is \"file\" (any case)."
  (labels ((walk (node)
             (cond ((listp node) (some #'walk node))
                   ((stack-html:html-element-p node)
                    (or (and (string-equal (stack-html:html-element-name node) "input")
                             (let ((type (stack-html:element-attr node "type")))
                               (and (stringp type) (string-equal type "file"))))
                        (some #'walk (stack-html:html-element-children node)))))))
    (walk nodes)))

(defmethod render ((c form))
  (let* ((id (component-id c))
         (target (form-target c))
         (link (form-link c))
         (hx (when link
               (hx-post link :target (or target (and id (%str "#" id)))
                             :swap (or (form-swap c) (and id (null target) :outer-html)))))
         ;; Rendered once: EL renders these nodes again, which is the identity.
         (children (render (component-children c))))
    (el :form (append (list :id id)
                      hx
                      (when (%holds-file-input-p children)
                        (list :enctype "multipart/form-data"))
                      (component-attrs c))
        children)))

(defmethod render ((c canvas-coercion-error))
  (error-fragment c))

(defun error-fragment (condition)
  "<small id=\"<field>-error\" role=\"alert\">text</small> for a CANVAS-COERCION-ERROR."
  (unless (typep condition 'canvas-coercion-error)
    (%canvas-error "error-fragment needs a canvas-coercion-error: ~S" condition))
  (el :small (list :id (%str (coercion-error-field condition) "-error") :role "alert")
      (coercion-error-text condition)))

;;; Coercion (never the Lisp reader)

(defun %digits-p (string &key (start 0) (end (length string)))
  (and (< start end)
       (loop for i from start below end always (%ascii-digit-p (char string i)))))

(defun %parse-integer-text (s)
  "[+-]?[0-9]+ -> integer, or NIL."
  (let ((start (if (and (plusp (length s)) (find (char s 0) "+-")) 1 0)))
    (when (%digits-p s :start start)
      (parse-integer s))))

(defun %parse-float-text (s)
  "[+-]?(digits[.digits*]|.digits)([eE][+-]?digits)? -> DOUBLE-FLOAT, or NIL."
  (let ((n (length s)) (i 0) (sign 1))
    (flet ((digits ()
             (let ((start i))
               (loop while (and (< i n) (%ascii-digit-p (char s i))) do (incf i))
               (values start i))))
      (when (and (< i n) (find (char s i) "+-"))
        (when (char= (char s i) #\-) (setf sign -1))
        (incf i))
      (multiple-value-bind (int-start int-end) (digits)
        (multiple-value-bind (frac-start frac-end)
            (if (and (< i n) (char= (char s i) #\.))
                (progn (incf i) (digits))
                (values i i))
          (when (and (= int-start int-end) (= frac-start frac-end))
            (return-from %parse-float-text nil))
          (let ((exponent 0))
            (when (and (< i n) (char-equal (char s i) #\e))
              (incf i)
              (let ((esign 1))
                (when (and (< i n) (find (char s i) "+-"))
                  (when (char= (char s i) #\-) (setf esign -1))
                  (incf i))
                (multiple-value-bind (e-start e-end) (digits)
                  (when (= e-start e-end) (return-from %parse-float-text nil))
                  (setf exponent (* esign (parse-integer s :start e-start :end e-end))))))
            (unless (= i n) (return-from %parse-float-text nil))
            (let* ((int (if (= int-start int-end) 0 (parse-integer s :start int-start :end int-end)))
                   (flen (- frac-end frac-start))
                   (frac (if (zerop flen) 0 (parse-integer s :start frac-start :end frac-end)))
                   (mantissa (+ int (/ frac (expt 10 flen)))))
              (cond ((zerop mantissa) (if (minusp sign) -0d0 0d0))
                    ((> (abs exponent) 400) nil)
                    (t (let ((r (* sign mantissa (expt 10 exponent))))
                         (when (<= least-positive-normalized-double-float (abs r)
                                   most-positive-double-float)
                           (coerce r 'double-float))))))))))))

(defun %leap-year-p (year)
  (or (and (zerop (mod year 4)) (plusp (mod year 100)))
      (zerop (mod year 400))))

(defun %parse-date-text (s)
  "YYYY-MM-DD, a real Gregorian date -> (y m d), or NIL."
  (when (and (= (length s) 10)
             (char= (char s 4) #\-) (char= (char s 7) #\-)
             (%digits-p s :start 0 :end 4) (%digits-p s :start 5 :end 7)
             (%digits-p s :start 8 :end 10))
    (let ((y (parse-integer s :start 0 :end 4))
          (m (parse-integer s :start 5 :end 7))
          (d (parse-integer s :start 8 :end 10)))
      (when (and (<= 1 m 12)
                 (<= 1 d (if (and (= m 2) (%leap-year-p y))
                             29
                             (nth (1- m) '(31 28 31 30 31 30 31 31 30 31 30 31)))))
        (list y m d)))))

(defun %coerce-typed (type value trimmed choices test)
  "-> (values result ok)."
  (ecase type
    (:string (values value t))
    (:integer (let ((r (%parse-integer-text trimmed))) (values r (and r t))))
    (:float (let ((r (%parse-float-text trimmed))) (values r (and r t))))
    (:boolean
     (cond ((member trimmed '("on" "true" "1" "yes") :test #'string-equal) (values t t))
           ((member trimmed '("off" "false" "0" "no") :test #'string-equal) (values nil t))
           (t (values nil nil))))
    (:date (let ((r (%parse-date-text trimmed))) (values r (and r t))))
    (:choice
     (let* ((values (mapcar #'%option-value choices))
            (v (or (find trimmed values :test #'string=)
                   (find trimmed values :test test))))
       (values v (and v t))))))

;;; :file coercion

(defun %upload-filename (raw)
  "RAW (a client file name) -> its last path segment (after the last / or \\),
control characters removed; NIL when nothing is left."
  (let* ((cut (position-if (lambda (c) (or (char= c #\/) (char= c #\\))) raw :from-end t))
         (name (%remove-controls (subseq raw (if cut (1+ cut) 0)))))
    (and (plusp (length name)) name)))

(defun %upload-media-type (part field)
  "The lowercase type/subtype of PART's Content-Type, application/octet-stream without one."
  (let ((type (stack-mime:mime-content-type part)))
    (typecase type
      (null "application/octet-stream")
      (stack-mime:media-type (string-downcase (stack-mime:media-type-essentials type)))
      (t (%canvas-error "~A: a MIME part's content type must be a media-type, not a ~(~A~)"
                        field (type-of type))))))

(defun %upload-octets (part field)
  "PART's decoded content as a simple octet vector (NIL -> an empty one)."
  (let ((content (stack-mime:mime-content part)))
    (typecase content
      (null (make-array 0 :element-type '(unsigned-byte 8)))
      ((vector (unsigned-byte 8)) (coerce content '(simple-array (unsigned-byte 8) (*))))
      (string (coerce (stack-mime:decode-content content :binary)
                      '(simple-array (unsigned-byte 8) (*))))
      (t (%canvas-error "~A: a MIME part's content must be octets, not a ~(~A~)"
                        field (type-of content))))))

(defun %upload-item (item field)
  "One :file VALUE item -> :missing, :not-a-file, or an UPLOADED-FILE (fresh for a
part, ITEM itself for an uploaded-file). Any other object is a server bug -> CANVAS-ERROR."
  (typecase item
    (null :missing)
    (string (if (zerop (length item)) :missing :not-a-file))
    (uploaded-file item)
    (stack-mime:mime-entity
     (let* ((disposition (stack-mime:mime-content-disposition item))
            ;; DISPOSITION-FILENAME may signal MIME-PARSE-ERROR (filename*): not wrapped.
            (raw (and disposition (stack-mime:disposition-filename disposition))))
       (cond ((null raw) :not-a-file)
             ((zerop (length raw)) :missing) ; the raw "": "dir/" is a file without a name
             (t (let ((octets (%upload-octets item field)))
                  (make-uploaded-file :filename (%upload-filename raw)
                                      :media-type (%upload-media-type item field)
                                      :size (length octets)
                                      :octets octets))))))
    (t (%canvas-error "~A: an upload must be NIL, a string, a MIME part or an uploaded-file, not a ~(~A~)"
                      field (type-of item)))))

;;; ACCEPT MATCHING as a policy-protocol policy (0.5.0, #10; rule
;;; rules-and-logic). ACCEPT-POLICY entries -> a :FORBID-OVERRIDES policy with
;;; one permit per entry, ids "accept/<entry>": ".ext" on action "filename",
;;; resource glob "*.ext"; "type/*" on action "media-type", glob "type/*";
;;; "type/sub" on "media-type", (:exact "type/sub"). Entries, filename and
;;; media type are compared in lower case. The named default is a forbid
;;; with id "accept". ACCEPT-DECISION file entries -> the permit decision of
;;; the first request (filename, then media type) one matches, else the
;;; media-type request's forbid; POLICY-PROOF-TEXT of it says why.

(defun accept-policy (entries)
  "The policy for the validated accept ENTRIES (see ACCEPT MATCHING above)."
  (stack-policy:make-policy
   :name "accept" :combining :forbid-overrides
   :default '(forbid :id "accept")
   :rules (loop for entry in (remove-duplicates (mapcar #'string-downcase entries)
                                                :test #'string= :from-end t)
                for slash = (position #\/ entry)
                collect `(permit :id ,(%str "accept/" entry)
                                 :action ,(if slash "media-type" "filename")
                                 :resource ,(cond ((null slash) `(:glob ,(%str "*" entry)))
                                                  ((string= "/*" entry :start2 slash)
                                                   `(:glob ,entry))
                                                  (t `(:exact ,entry)))))))

(defun accept-decision (file entries)
  "The policy-protocol DECISION on the UPLOADED-FILE FILE for the validated accept
ENTRIES (see ACCEPT MATCHING above): its effect is :permit when one matches."
  (let ((policy (accept-policy entries))
        (filename (uploaded-file-filename file))
        (decision nil))
    (flet ((try (action value)
             (setf decision (stack-policy:evaluate-policy
                             policy (list :action action
                                          :resource (string-downcase value))))
             (eq :permit (stack-policy:decision-effect decision))))
      (or (and filename (try "filename" filename))
          (try "media-type" (uploaded-file-media-type file)))
      decision)))

(defun %accept-match-p (file entries)
  "FILE matches one of the accept ENTRIES (ACCEPT-DECISION)."
  (eq :permit (stack-policy:decision-effect (accept-decision file entries))))

(defun %coerce-upload (value &key field default required max-size accept multiple)
  "COERCE-PARAM for :file. See the file header."
  (unless (typep max-size '(or null (integer 0)))
    (%canvas-error "~A: :max-size must be NIL or a non-negative integer, not ~S" field max-size))
  (let ((entries (%accept-entries accept)))
    (labels ((offer (condition)
               ;; The restartable form is a literal ERROR, so both restarts are
               ;; associated with CONDITION (CLHS 9.1.4.2.2); they answer for the
               ;; whole field.
               (return-from %coerce-upload
                 (restart-case (error condition)
                   (use-value (new-value)
                     :report "Use a value instead of the upload."
                     new-value)
                   (use-default ()
                     :report "Use the field's default."
                     default))))
             (fail (item expected &optional detail)
               (offer (make-condition 'canvas-coercion-error :field field :value item
                                                             :expected expected :detail detail)))
             (missing ()
               (if required (fail value :required) default))
             (check (item file)
               ;; Not a file, then the size, then the type.
               (when (eq file :not-a-file)
                 (fail item :file))
               (let ((size (uploaded-file-size file)))
                 (when (and max-size (> size max-size))
                   (offer (make-condition 'canvas-upload-too-large :field field :value item
                                                                   :detail max-size :size size))))
               (when (and entries (not (%accept-match-p file entries)))
                 (fail item :accept entries))
               file))
      (if (not multiple)
          (if (consp value)
              (fail value :file)
              (let ((file (%upload-item value field)))
                (if (eq file :missing) (missing) (check value file))))
          (let* ((items (cond ((null value) '())
                              ((atom value) (list value))
                              ((%proper-list-p value) value)
                              (t (%canvas-error "~A: uploads must be one item or a proper list" field))))
                 ;; Classify every item first: server bugs before any coercion error.
                 (pairs (loop for item in items
                              for file = (%upload-item item field)
                              unless (eq file :missing)
                                collect (cons item file))))
            (if pairs
                (loop for (item . file) in pairs
                      collect (check item file))
                (missing)))))))

(defun coerce-param (value type &key (field "value") default required min max
                                  choices (test #'string=) max-size accept multiple)
  "Coerce the request string VALUE to TYPE. See the file header."
  (unless (member type +coercion-types+)
    (%canvas-error "unknown coercion type ~S (one of ~S)" type +coercion-types+))
  (when (eq type :file)
    (return-from coerce-param
      (%coerce-upload value :field field :default default :required required
                            :max-size max-size :accept accept :multiple multiple)))
  (unless (or (null value) (stringp value))
    (%canvas-error "~A: a request value must be a string or NIL, not ~S" field value))
  (when (eq type :choice)
    (unless (and (%proper-list-p choices)
                 (every (lambda (o) (stringp (%option-value o))) choices))
      (%canvas-error "~A: choices must be strings or (value . label) conses: ~S" field choices)))
  (flet ((fail (expected &optional detail)
           (restart-case (error 'canvas-coercion-error :field field :value value
                                                       :expected expected :detail detail)
             (use-value (new-value)
               :report "Use a value instead of the invalid one."
               new-value)
             (use-default ()
               :report "Use the field's default."
               default))))
    (let ((trimmed (and value (string-trim '(#\Space #\Tab) value))))
      (if (or (null trimmed) (zerop (length trimmed)))
          (if required (fail :required) default)
          (multiple-value-bind (result ok) (%coerce-typed type value trimmed choices test)
            (cond ((not ok)
                   (fail type (when (eq type :choice) (mapcar #'%option-value choices))))
                  ((and min (realp result) (< result min)) (fail :min min))
                  ((and max (realp result) (> result max)) (fail :max max))
                  (t result)))))))

(defun coerce-form (params specs)
  "Coerce a param plist against SPECS -> (values plist errors)."
  (unless (%plist-p params)
    (%canvas-error "params must be a plist: ~S" params))
  (let ((plist '())
        (errors '()))
    (dolist (spec specs)
      (unless (and (consp spec) (keywordp (first spec)) (%plist-p (cddr spec)))
        (%canvas-error "invalid form spec ~S (want (key type . keys))" spec))
      (destructuring-bind (key type &rest keys) spec
        (let ((value (handler-bind ((canvas-coercion-error
                                      (lambda (c)
                                        (push c errors)
                                        (invoke-restart (find-restart 'use-default c)))))
                       (apply #'coerce-param (getf params key) type
                              (append keys (list :field (string-downcase (symbol-name key))))))))
          (setf plist (list* value key plist)))))
    (values (nreverse plist) (nreverse errors))))

(defun find-field-error (errors field)
  (find field errors :key #'coercion-error-field :test #'string=))
