(in-package #:canvas-protocol)

;;; htmx attribute helpers, response headers (as data) and SSE helpers.
;;;
;;; HX-GET / HX-POST LINK &key target swap trigger select include vals push-url
;;; confirm indicator -> attribute plist in exactly this key order:
;;;   :hx-get|:hx-post :hx-target :hx-swap :hx-trigger :hx-select :hx-include
;;;   :hx-vals :hx-push-url :hx-confirm :hx-indicator   (NIL keys omitted)
;;; - LINK: a CANVAS-LINK (resolved with LINK-URL) or a URL string (a
;;;   "javascript:" string -> CANVAS-CSP-ERROR). A link resolving to NIL ->
;;;   the helper returns NIL (no attributes at all).
;;; - SWAP: a keyword of +HTMX-SWAP-STYLES+, or a string whose first
;;;   space-separated token is one of their values (modifiers follow);
;;;   else CANVAS-ERROR.
;;; - TRIGGER: a string; "[" (an eval'd filter) -> CANVAS-CSP-ERROR; CR/LF -> CANVAS-ERROR.
;;; - VALS: a param plist, normalized as in resolver.lisp to an alist
;;;   (name . string), then (stack-json:encode alist): json-protocol under the
;;;   current *JSON-BACKEND* (json-backend-jzon, a dependency, is the default).
;;;   No JSON encoder of our own. Determinism comes from json-protocol: an
;;;   alist encodes in alist order (json-protocol 0.2.2 guarantees it), compact.
;;;   An empty normalized alist -> :hx-vals omitted. The string is not
;;;   HTML-safe by itself ("<" stays raw): html-protocol escapes attribute values.
;;; - PUSH-URL: T -> "true", a string as is.
;;;
;;; 0.2.0 (HX2) adds two keys, so the full order is
;;;   :hx-get|:hx-post :hx-target :hx-swap :hx-trigger :hx-select :hx-include
;;;   :hx-vals :hx-push-url :hx-confirm :hx-indicator :hx-sync :data-canvas-keys
;;; - TRIGGER is unchanged: one string, passed as given, so every htmx
;;;   modifier and several comma-separated triggers work ("input changed
;;;   delay:300ms", "keydown from:body", "load, every 5s", "click once
;;;   consume", "canvas:key queue:all"). A "[" is still refused
;;;   (CANVAS-CSP-ERROR, and CSP-VIOLATIONS reports :eval-trigger for one in
;;;   a raw tree): htmx evaluates an event filter such as
;;;   keydown[key=='ArrowUp'] as a JavaScript expression (the Function
;;;   constructor, through maybeEval), which needs 'unsafe-eval' in the CSP.
;;;   The canvas CSP has none, and with allowEval false (+HTMX-CONFIG+)
;;;   htmx 2.0.11's maybeEval hands back its default, a function that always
;;;   answers true, so a filter would silently match every event. Key
;;;   bindings go through KEYS and the same-origin keymap script instead.
;;; - SYNC: (HX-SYNC-VALUE sync) -> :hx-sync.
;;; - KEYS: a key-chord string or a list of them. Each is canonicalized with
;;;   KEY-CHORD; duplicates after that are dropped (first one kept) and the
;;;   rest joined with single spaces -> :data-canvas-keys. KEYS NIL -> no key
;;;   attribute. With KEYS and no TRIGGER, :hx-trigger is +CANVAS-KEY-EVENT+
;;;   ("canvas:key"). With KEYS and a TRIGGER, the trigger must listen for it:
;;;   one of its comma-separated specs, trimmed, has "canvas:key" as its first
;;;   space-separated token ("canvas:key throttle:50ms", "click, canvas:key");
;;;   otherwise CANVAS-ERROR.
;;;   The event comes from the asset canvas-keys.js (see its header: chords,
;;;   form-field focus, the request parameter "key" = the pressed chord), which
;;;   a page loads with (PAGE body :keys t). Without that script no event fires
;;;   and no request is sent.
;;;
;;; HX-SYNC-VALUE sync -> the hx-sync attribute string (also usable in ATTRS
;;; of a form or container, since htmx inherits hx-sync):
;;; - a keyword of +HTMX-SYNC-STRATEGIES+ -> "this:<strategy>" (:queue-all ->
;;;   "this:queue all");
;;; - a string in the one shape htmx 2.0.11 parses: SELECTOR, or SELECTOR ":"
;;;   STRATEGY. htmx splits at ":" and reads only the first two pieces, so at
;;;   most one ":" is allowed. SELECTOR, trimmed, is non-empty ("this",
;;;   "closest form", "#editor"); STRATEGY, trimmed, is one of the
;;;   +HTMX-SYNC-STRATEGIES+ strings (htmx's default for a bare SELECTOR is
;;;   drop). The string is returned as given;
;;; - CR or LF, or anything else -> CANVAS-ERROR.
;;;
;;; HX-SWAP-OOB &key swap target -> (:hx-swap-oob VALUE), the attribute for the
;;; root of a response fragment that htmx swaps out of band, so that one
;;; response updates several panels:
;;; - neither -> "true" (replace the element with the same id);
;;; - SWAP -> its style: a keyword of +HTMX-SWAP-STYLES+ or one of their
;;;   strings. No modifiers: htmx cuts the value at its first ":", so
;;;   "innerHTML show:top" would name the selector "top";
;;; - TARGET (a CSS selector) -> "<style>:<target>", style default "outerHTML";
;;; - an empty or non-string TARGET, a TARGET with CR or LF, a SWAP with a
;;;   space or a ":", an unknown style -> CANVAS-ERROR.
;;;
;;; KEY-CHORD string -> the canonical chord string canvas-keys.js produces:
;;; - "+"-separated tokens: zero or more modifiers, then exactly one key.
;;;   Modifiers, case-insensitive: "ctrl" or "control" -> Ctrl, "alt" -> Alt,
;;;   "shift" -> Shift, "meta" -> Meta; printed in the order Ctrl, Alt,
;;;   Shift, Meta, each followed by "+".
;;; - Key: a name in +CANVAS-KEY-NAMES+, matched case-insensitively and
;;;   printed as listed ("arrowup" -> "ArrowUp", "space" -> "Space"); or one
;;;   ASCII graphic character other than "+" (code 33..126), a letter printed
;;;   in lower case ("Ctrl+Z" -> "Ctrl+z"); or one character above ASCII (0.10.0,
;;;   below). The "+" key is "Plus", the space bar "Space".
;;; - Shift with a one-character key that is not a letter -> CANVAS-ERROR: the
;;;   browser reports the shifted character itself ("?", not Shift+/), so the
;;;   chord could never match. Shift with "Plus" -> CANVAS-ERROR likewise.
;;; - A repeated modifier, an empty token ("Ctrl++", "", "Ctrl+"), a key that
;;;   is none of these, a non-string -> CANVAS-ERROR.
;;;
;;; HTMX-RESPONSE-HEADERS -> alist ("HX-..." . string) sorted by header name
;;; (string<). Keys -> headers: :location HX-Location, :push-url HX-Push-Url,
;;; :redirect HX-Redirect, :refresh HX-Refresh (T -> "true"), :replace-url
;;; HX-Replace-Url, :reselect HX-Reselect, :reswap HX-Reswap (swap rules),
;;; :retarget HX-Retarget, :trigger HX-Trigger, :trigger-after-settle
;;; HX-Trigger-After-Settle, :trigger-after-swap HX-Trigger-After-Swap.
;;; Trigger values: an event name; a list of names -> "a, b"; a plist
;;; (:event "detail" ...) -> JSON object, encoded as VALS (stack-json:encode of
;;; the alist; details must be strings, else CANVAS-ERROR). Event names follow the
;;; SSE rule below. CR or LF in any value -> CANVAS-ERROR. NIL args omitted.
;;;
;;; SSE: event names (and FRAGMENT-EVENT ids) match [A-Za-z0-9_.:-]+, else CANVAS-ERROR.
;;; (sse-connect link) -> (:hx-ext "sse" :sse-connect url), NIL when the URL is NIL.
;;; (sse-swap event &key target swap) -> (:sse-swap event [:hx-target t] [:hx-swap s]);
;;; EVENT may be a list of names (0.15.0, #38): joined with ",", duplicates dropped.
;;; (sse-close event) -> (:sse-close event).
;;; (fragment-event event tree &key id) -> stack-sse:sse-event, :event EVENT,
;;; :data (TO-HTML TREE), :id ID.

;;; ---- 0.9.0 (#36) ----
;;; KEY-CHORD-P string -> KEY-CHORD's canonical chord, or NIL where KEY-CHORD
;;; signals (a non-string too). The "+" key and the space bar are spelled "Plus"
;;; and "Space" ("Ctrl+Plus"), so "+", "Ctrl++", " " and "Ctrl+ " are not chords.
;;;
;;; ---- 0.10.0 (#42) ----
;;; The owner's decision (2026-12-25): one character above ASCII may be the key of
;;; a chord ("Ctrl+" and e acute); "+" and space stay refused. The rest of this
;;; note is the contract's reading of it.
;;; - One character: after NFC, one base character and any combining marks
;;;   (General_Category M*), which is what a KeyboardEvent.key string can hold (UI
;;;   Events). The base is a letter, number, punctuation mark or symbol (L*, N*,
;;;   P*, S*). Refused: controls, format characters, private use, surrogates and
;;;   unassigned (C*), every kind of space (Z*; data-canvas-keys is split at white
;;;   space), a mark alone, two base characters (an emoji sequence).
;;; - Canonical form: NFC, in the lower case of JavaScript's toLowerCase (the
;;;   root locale's full mapping), then NFC again. NFC may land on ASCII (KELVIN SIGN
;;;   -> "k", GREEK QUESTION MARK -> ";"). No compatibility folding: a full-width
;;;   "+" (U+FF0B) is its own key, not "Plus".
;;; - Shift goes with a key whose lower and upper case differ, as with a-z; any
;;;   other key refuses it (a CJK, Hebrew or Arabic letter, a currency sign),
;;;   because the browser reports the shifted character itself.
;;; - KEY-CHORD-P answers the canonical chord. It never signals.
;;; - data-canvas-keys and the request parameter "key" carry the character itself.
;;;   aria-keyshortcuts takes the same key, with Ctrl written Control; nothing here
;;;   writes that attribute.
;;; - The key is the logical one: a layout that has no e acute cannot press
;;;   "Ctrl+" e acute. A chord for the key's position is #45.
;;; - The Unicode properties, case and NFC are unicode-protocol's (cl-stack-unicode);
;;;   a chord in ASCII never calls it. canvas-keys.js does the same with the
;;;   browser's normalize, toLowerCase and \p{M}.

(defparameter +htmx-swap-styles+
  '((:inner-html . "innerHTML") (:outer-html . "outerHTML")
    (:before-begin . "beforebegin") (:after-begin . "afterbegin")
    (:before-end . "beforeend") (:after-end . "afterend")
    (:delete . "delete") (:none . "none"))
  "Keyword -> htmx hx-swap style.")

(defparameter +htmx-sync-strategies+
  '((:drop . "drop") (:abort . "abort") (:replace . "replace") (:queue . "queue")
    (:queue-first . "queue first") (:queue-last . "queue last") (:queue-all . "queue all"))
  "Keyword -> htmx hx-sync strategy (htmx 2.0.11).")

(defparameter +canvas-key-event+ "canvas:key"
  "The event canvas-keys.js dispatches on an element whose data-canvas-keys lists the chord.")

(defparameter +canvas-key-names+
  '("Enter" "Tab" "Escape" "Backspace" "Delete" "Insert" "Home" "End" "PageUp" "PageDown"
    "ArrowUp" "ArrowDown" "ArrowLeft" "ArrowRight" "Space" "Plus"
    "F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12")
  "Named keys KEY-CHORD accepts, spelled as canvas-keys.js reports them
(KeyboardEvent.key, with \" \" as Space and \"+\" as Plus).")

(defun %event-name-p (string)
  "STRING matches [A-Za-z0-9_.:-]+ (ASCII only)."
  (%token-p string
            (lambda (c) (or (%ascii-alnum-p c) (find c "_.:-")))
            (lambda (c) (or (%ascii-alnum-p c) (find c "_.:-")))))

(defun %event-name (name)
  (unless (%event-name-p name)
    (%canvas-error "invalid event name ~S (must match [A-Za-z0-9_.:-]+)" name))
  name)

(defun %no-crlf (what string)
  (when (or (find #\Return string) (find #\Newline string))
    (%canvas-error "~A must not contain CR or LF: ~S" what string))
  string)

(defun %string-option (key value)
  (unless (stringp value)
    (%canvas-error "~(~A~) must be a string: ~S" key value))
  value)

(defun hx-swap-value (swap)
  "SWAP keyword or string -> the hx-swap attribute string. Invalid -> CANVAS-ERROR."
  (cond ((keywordp swap)
         (or (cdr (assoc swap +htmx-swap-styles+))
             (%canvas-error "unknown hx-swap style ~S" swap)))
        ((stringp swap)
         (let ((style (subseq swap 0 (or (position #\Space swap) (length swap)))))
           (unless (member style +htmx-swap-styles+ :key #'cdr :test #'string=)
             (%canvas-error "unknown hx-swap style ~S" swap))
           swap))
        (t (%canvas-error "hx-swap must be a keyword or string: ~S" swap))))

(defun %hx-url (verb link)
  (cond ((stringp link)
         (when (%javascript-url-p link)
           (%csp-error :javascript-url nil (string-downcase (symbol-name verb))))
         link)
        (t (link-url link))))

(defun %hx-trigger (trigger)
  (%string-option :trigger trigger)
  (when (find #\[ trigger)
    (%csp-error :eval-trigger nil "hx-trigger"))
  (%no-crlf "hx-trigger" trigger))

(defun %hx-vals (vals)
  (let ((alist (%normalize-params vals)))
    (when alist (stack-json:encode alist))))

(defun %hx-push-url (push-url)
  (if (eq push-url t) "true" (%string-option :push-url push-url)))

(defun %trim-blank (string)
  "STRING without leading and trailing spaces and tabs."
  (string-trim '(#\Space #\Tab) string))

(defun hx-sync-value (sync)
  "SYNC keyword or string -> the hx-sync attribute string. See the file header."
  (cond ((keywordp sync)
         (%str "this:" (or (cdr (assoc sync +htmx-sync-strategies+))
                           (%canvas-error "unknown hx-sync strategy ~S" sync))))
        ((stringp sync)
         (%no-crlf "hx-sync" sync)
         ;; htmx splits at ":" and reads two pieces: at most one ":".
         (let ((pieces (%split sync #\:)))
           (unless (and (<= (length pieces) 2)
                        (plusp (length (%trim-blank (first pieces))))
                        (or (null (rest pieces))
                            (member (%trim-blank (second pieces)) +htmx-sync-strategies+
                                    :key #'cdr :test #'string=)))
             (%canvas-error "invalid hx-sync ~S (want SELECTOR or SELECTOR:STRATEGY)" sync))
           sync))
        (t (%canvas-error "hx-sync must be a keyword or string: ~S" sync))))

(defun hx-swap-oob (&key swap target)
  "(:hx-swap-oob VALUE) for an out-of-band response fragment. See the file header."
  (let ((style (cond ((null swap) nil)
                     ((keywordp swap)
                      (or (cdr (assoc swap +htmx-swap-styles+))
                          (%canvas-error "unknown hx-swap-oob style ~S" swap)))
                     ;; A style string exactly: no modifiers (not HX-SWAP-VALUE).
                     ((and (stringp swap)
                           (member swap +htmx-swap-styles+ :key #'cdr :test #'string=))
                      swap)
                     (t (%canvas-error "hx-swap-oob :swap must be a swap style without modifiers: ~S"
                                       swap)))))
    (when target
      (unless (and (stringp target) (plusp (length target)))
        (%canvas-error "hx-swap-oob :target must be a non-empty string: ~S" target))
      (%no-crlf "hx-swap-oob target" target))
    (list :hx-swap-oob (cond (target (%str (or style "outerHTML") ":" target))
                             (style style)
                             (t "true")))))

(defparameter +key-modifiers+
  '(("mod" . "Mod") ("ctrl" . "Ctrl") ("control" . "Ctrl")
    ("alt" . "Alt") ("option" . "Alt") ("opt" . "Alt") ("shift" . "Shift")
    ("meta" . "Meta") ("cmd" . "Meta") ("command" . "Meta") ("super" . "Meta") ("win" . "Meta"))
  "KEY-CHORD modifier spellings (case-insensitive) -> canonical modifier.")

(defparameter +key-modifier-order+ '("Mod" "Ctrl" "Alt" "Shift" "Meta")
  "The order KEY-CHORD prints modifiers in.")

(defun %chord-string (modifiers key)
  "MODIFIERS (canonical, any order, repeats allowed) and KEY as a chord."
  (format nil "~{~A+~}~A"
          (remove-if-not (lambda (m) (member m modifiers :test #'string=)) +key-modifier-order+)
          key))

(defun %one-character-p (string)
  "STRING is one base character (a letter, number, punctuation mark or symbol) and
any combining marks: what KeyboardEvent.key holds for a key that types."
  (flet ((category-in-p (char initials)
           (find (char (symbol-name (stack-unicode:general-category (char-code char))) 0)
                 initials)))
    (and (plusp (length string))
         (category-in-p (char string 0) "LNPS")
         (every (lambda (char) (category-in-p char "M")) (subseq string 1)))))

(defun %unicode-chord-key (token)
  "TOKEN, with a character above ASCII, as a chord key: (values KEY SHIFT-P) as
%CHORD-KEY, or NIL. canvas-keys.js folds the pressed key in the same steps."
  (unless (some (lambda (char) (<= #xD800 (char-code char) #xDFFF)) token)
    (let* ((composed (stack-unicode:normalize token :form :nfc))
           (lower (stack-unicode:downcase composed))
           (key (stack-unicode:normalize lower :form :nfc)))
      (when (%one-character-p key)
        (values key (string/= lower (stack-unicode:upcase composed)))))))

(defun %chord-key (token)
  "TOKEN as a chord key: (values KEY SHIFT-P), or NIL when it is none. KEY is a
+CANVAS-KEY-NAMES+ name as listed, one ASCII graphic character other than \"+\", or
one character above ASCII, letters in lower case. SHIFT-P: Shift may go with it."
  (let ((name (find token +canvas-key-names+ :test #'string-equal)))
    (cond (name (values name (string/= name "Plus")))
          ((notevery (lambda (char) (< (char-code char) 128)) token)
           (%unicode-chord-key token))
          ((and (= (length token) 1)
                (char<= #\! (char token 0) #\~)
                (char/= (char token 0) #\+))
           (values (string-downcase token) (alpha-char-p (char token 0)))))))

(defun key-chord (string)
  "The canonical key chord for STRING (\"ctrl+Z\" -> \"Ctrl+z\"). See the file header."
  (unless (stringp string)
    (%canvas-error "a key chord must be a string: ~S" string))
  (let ((tokens (%split string #\+))
        (modifiers '()))
    (multiple-value-bind (key shift-p)
        (when (every #'plusp (mapcar #'length tokens))
          (%chord-key (car (last tokens))))
      (unless key
        (%canvas-error "invalid key chord ~S (want modifiers and one key, joined with +)" string))
      (dolist (token (butlast tokens))
        (let ((modifier (cdr (assoc token +key-modifiers+ :test #'string-equal))))
          (when (or (null modifier) (member modifier modifiers :test #'string=))
            (%canvas-error "invalid key chord ~S: unknown or repeated modifier ~S" string token))
          (push modifier modifiers)))
      (when (and (member "Shift" modifiers :test #'string=) (not shift-p))
        (%canvas-error "invalid key chord ~S: with Shift the browser reports the shifted character"
                       string))
      (%chord-string modifiers key))))

(defun key-chord-p (string)
  "0.9.0 (#36): the canonical chord of STRING, or NIL where KEY-CHORD would signal. Never signals."
  (handler-case (key-chord string)
    (canvas-error () nil)))

;;; ---- 0.15.0 (#43, #44, #46) ----
;;; Mod (#44): a fifth modifier, Meta (Command) on an Apple platform and Ctrl
;;; elsewhere. KEY-CHORD keeps it ("mod+S" -> "Mod+s"), first in the order: only the
;;; view knows its platform. A view resolves it before it compares:
;;;   (resolve-key-chord chord platform) -> the canonical chord without Mod.
;;; PLATFORM is :APPLE or :OTHER. "Mod+Ctrl+s" is a chord; on :OTHER it is "Ctrl+s".
;;; canvas-keys.js does the same with the browser's platform and sends the chord as
;;; :KEYS has it, so a handler compares "Mod+s" on every platform.
;;; Spellings: cmd, command, super, win -> Meta; option, opt -> Alt.
;;;
;;; Sequences (#43): strokes pressed one after another. A sequence is a non-empty
;;; list of canonical chords; its string has one space between them ("Ctrl+k Ctrl+s").
;;;   (key-sequence designator) -> the list. DESIGNATOR is that string or a list of
;;;   chord strings; one chord gives a list of one. Anything else -> CANVAS-ERROR.
;;;   (key-sequence-p designator) -> the list, or NIL where KEY-SEQUENCE signals.
;;;   (key-sequence-string designator) -> the string.
;;; No limit on the length. KEY-CHORD still refuses a space, and :KEYS and
;;; data-canvas-keys still mean alternatives: never put a sequence string there (nor
;;; in aria-keyshortcuts, where a space means "or" too).
;;;
;;; Events (#46): (key-event-chord key &key ctrl alt shift meta composing) -> the
;;; chord of a key press, or NIL when it has none; canvas-keys.js's chord(e) in Lisp.
;;; KEY is a KeyboardEvent.key string (UI Events). A named key that KEY-CHORD does not
;;; know ("F13") comes back as it is.
;;; (key-chord-vectors-pathname) -> vectors/key-chords.json: rows that every
;;; implementation of the grammar can run, in any language (vectors/README.md).

(defun resolve-key-chord (chord platform)
  "CHORD, canonical, with Mod replaced: by Meta on the PLATFORM :APPLE, by Ctrl on :OTHER."
  (unless (member platform '(:apple :other))
    (%canvas-error "a platform is :APPLE or :OTHER, not ~S" platform))
  (let* ((tokens (%split (key-chord chord) #\+))
         (modifiers (butlast tokens)))
    (%chord-string (substitute (if (eq platform :apple) "Meta" "Ctrl") "Mod" modifiers
                               :test #'string=)
                   (car (last tokens)))))

(defun key-sequence (designator)
  "The key sequence DESIGNATOR as a list of canonical chords:
(key-sequence \"ctrl+K ctrl+s\") -> (\"Ctrl+k\" \"Ctrl+s\"). A list of chord strings does too."
  (cond ((stringp designator) (mapcar #'key-chord (%split designator #\Space)))
        ((and (consp designator) (%proper-list-p designator)) (mapcar #'key-chord designator))
        (t (%canvas-error "a key sequence is a string or a list of key chords: ~S" designator))))

(defun key-sequence-p (designator)
  "The canonical chords of DESIGNATOR, or NIL where KEY-SEQUENCE would signal. Never signals."
  (handler-case (key-sequence designator)
    (canvas-error () nil)))

(defun key-sequence-string (designator)
  "The key sequence DESIGNATOR as one string, a space between the chords."
  (format nil "~{~A~^ ~}" (key-sequence designator)))

(defparameter +keys-without-chord+
  '("Shift" "Control" "Alt" "Meta" "AltGraph" "CapsLock" "Dead" "Unidentified" "Process")
  "KeyboardEvent.key values that are no chord (IGNORED in canvas-keys.js).")

(defun key-event-chord (key &key ctrl alt shift meta composing)
  "The chord of the key press KEY (a KeyboardEvent.key string) with its modifier flags, or NIL
when it has none: a modifier alone, a dead key, a press that belongs to a composition."
  (check-type key string)
  (unless (or composing (string= key "") (member key +keys-without-chord+ :test #'string=))
    (flet ((mark-p (char)
             (and (> (char-code char) 127)
                  (char= #\M (char (symbol-name (stack-unicode:general-category (char-code char)))
                                   0)))))
      (let* ((key (stack-unicode:normalize key :form :nfc))
             (single (and (not (mark-p (char key 0))) (every #'mark-p (subseq key 1))))
             (lower (stack-unicode:downcase key))
             (letter (and single (string/= lower (stack-unicode:upcase key)))))
        (%chord-string (remove nil (list (and ctrl "Ctrl")
                                         (and alt "Alt")
                                         ;; "?" already says Shift
                                         (and shift
                                              (or letter (not single) (string= key " "))
                                              "Shift")
                                         (and meta "Meta")))
                       (cond ((string= key " ") "Space")
                             ((string= key "+") "Plus")
                             (letter (stack-unicode:normalize lower :form :nfc))
                             (t key)))))))

(defun key-chord-vectors-pathname ()
  "The pathname of the chord test vectors, a JSON file (vectors/README.md)."
  (asdf:system-relative-pathname "canvas-protocol" "vectors/key-chords.json"))

(defun %listens-for-keys-p (trigger)
  "One comma-separated spec of TRIGGER, trimmed, has +CANVAS-KEY-EVENT+ as its
first space-separated token."
  (some (lambda (spec)
          (let ((spec (%trim-blank spec)))
            (string= +canvas-key-event+ spec :end2 (or (position #\Space spec) (length spec)))))
        (%split trigger #\,)))

(defun %hx-keys (keys trigger)
  "KEYS (a chord or a list of chords) and the caller's TRIGGER ->
(values data-canvas-keys-string effective-trigger). See the file header."
  (let ((chords (cond ((stringp keys) (list (key-chord keys)))
                      ((and (consp keys) (%proper-list-p keys)) (mapcar #'key-chord keys))
                      (t (%canvas-error "keys must be a key chord or a list of them: ~S" keys)))))
    (values (format nil "~{~A~^ ~}" (remove-duplicates chords :test #'string= :from-end t))
            (cond ((null trigger) +canvas-key-event+)
                  ((%listens-for-keys-p (%string-option :trigger trigger))
                   trigger)             ; "[" and CR/LF are still checked by %HX-TRIGGER
                  (t (%canvas-error "with :keys, :trigger must listen for ~A: ~S"
                                    +canvas-key-event+ trigger))))))

(defun %hx (verb link target swap trigger select include vals push-url confirm indicator
            &optional sync keys)
  "Shared body of HX-GET / HX-POST: options are validated first, then a NIL URL -> NIL."
  (multiple-value-bind (key-list trigger)
      (if keys (%hx-keys keys trigger) (values nil trigger))
    (let* ((url (%hx-url verb link))
           (pairs (list (cons :hx-target (and target (%string-option :target target)))
                        (cons :hx-swap (and swap (hx-swap-value swap)))
                        (cons :hx-trigger (and trigger (%hx-trigger trigger)))
                        (cons :hx-select (and select (%string-option :select select)))
                        (cons :hx-include (and include (%string-option :include include)))
                        (cons :hx-vals (and vals (%hx-vals vals)))
                        (cons :hx-push-url (and push-url (%hx-push-url push-url)))
                        (cons :hx-confirm (and confirm (%string-option :confirm confirm)))
                        (cons :hx-indicator (and indicator (%string-option :indicator indicator)))
                        (cons :hx-sync (and sync (hx-sync-value sync)))
                        (cons :data-canvas-keys key-list))))
      (when url
        (list* verb url
               (loop for (key . value) in pairs
                     when value nconc (list key value)))))))

(defun hx-get (link &key target swap trigger select include vals push-url confirm indicator
                         sync keys)
  "Attribute plist for an hx-get to LINK. See the file header."
  (%hx :hx-get link target swap trigger select include vals push-url confirm indicator
       sync keys))

(defun hx-post (link &key target swap trigger select include vals push-url confirm indicator
                          sync keys)
  "Attribute plist for an hx-post to LINK. See the file header."
  (%hx :hx-post link target swap trigger select include vals push-url confirm indicator
       sync keys))

(defun %header-value (key value)
  (cond ((stringp value) value)
        ((eq value t) "true")
        (t (%canvas-error "~(~A~) must be a string or T: ~S" key value))))

(defun %trigger-header (value)
  (cond ((stringp value) (%event-name value))
        ((and (consp value) (symbolp (first value)))
         ;; A plist (:event "detail" ...) -> JSON object, encoded by json-protocol.
         (unless (%plist-p value)
           (%canvas-error "trigger plist must have even length: ~S" value))
         (let ((alist '()))
           (loop for (key detail) on value by #'cddr
                 for name = (%event-name (if (and key (symbolp key))
                                             (string-downcase (symbol-name key))
                                             (%canvas-error "trigger event must be a symbol: ~S" key)))
                 do (unless (stringp detail)
                      (%canvas-error "trigger ~A: detail must be a string: ~S" name detail))
                    (let ((cell (assoc name alist :test #'string=)))
                      (if cell
                          (setf (cdr cell) detail)
                          (setf alist (append alist (list (cons name detail)))))))
           (stack-json:encode alist)))
        ((consp value)
         (format nil "~{~A~^, ~}" (mapcar #'%trigger-header-name value)))
        (t (%canvas-error "invalid trigger ~S" value))))

(defun %trigger-header-name (name)
  (unless (stringp name)
    (%canvas-error "trigger event must be a string: ~S" name))
  (%event-name name))

(defun htmx-response-headers (&key location push-url redirect refresh replace-url
                                   reselect reswap retarget trigger
                                   trigger-after-settle trigger-after-swap)
  "HX-* response headers as an alist, for the codec to send. See the file header."
  (let ((headers
          (loop for (name key value convert)
                  in (list (list "HX-Location" :location location #'%header-value)
                           (list "HX-Push-Url" :push-url push-url #'%header-value)
                           (list "HX-Redirect" :redirect redirect #'%header-value)
                           (list "HX-Refresh" :refresh refresh #'%header-value)
                           (list "HX-Replace-Url" :replace-url replace-url #'%header-value)
                           (list "HX-Reselect" :reselect reselect #'%header-value)
                           (list "HX-Reswap" :reswap reswap
                                 (lambda (k v) (declare (ignore k)) (hx-swap-value v)))
                           (list "HX-Retarget" :retarget retarget #'%header-value)
                           (list "HX-Trigger" :trigger trigger
                                 (lambda (k v) (declare (ignore k)) (%trigger-header v)))
                           (list "HX-Trigger-After-Settle" :trigger-after-settle trigger-after-settle
                                 (lambda (k v) (declare (ignore k)) (%trigger-header v)))
                           (list "HX-Trigger-After-Swap" :trigger-after-swap trigger-after-swap
                                 (lambda (k v) (declare (ignore k)) (%trigger-header v))))
                when value
                  collect (cons name (%no-crlf name (funcall convert key value))))))
    (stable-sort headers #'string< :key #'car)))

(defun sse-connect (link)
  (let ((url (link-url link)))
    (when url
      (list :hx-ext "sse" :sse-connect url))))

(defun %event-names (names)
  "NAMES, a list of event names, as the comma list of htmx's SSE extension."
  (unless (and names (%proper-list-p names))
    (%canvas-error "not an event name or a list of them: ~S" names))
  ;; a name given twice would swap twice
  (format nil "~{~A~^,~}"
          (remove-duplicates (mapcar #'%event-name names) :test #'string= :from-end t)))

(defun sse-swap (event &key target swap)
  "Attribute plist to swap in the data of EVENT, an event name or a list of them."
  (append (list :sse-swap (if (listp event) (%event-names event) (%event-name event)))
          (when target (list :hx-target (%string-option :target target)))
          (when swap (list :hx-swap (hx-swap-value swap)))))

(defun sse-close (event)
  (list :sse-close (%event-name event)))

(defun fragment-event (event tree &key id)
  "An sse-protocol event carrying TREE as an HTML fragment for sse-swap=EVENT."
  (%event-name event)
  (when id (%event-name id))
  (stack-sse:make-sse-event :event event :data (to-html tree) :id id))
