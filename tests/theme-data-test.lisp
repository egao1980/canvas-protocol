(in-package #:canvas-protocol/tests)

;;; 0.11.0 (canvas-protocol#49): the default theme as exported data.
;;; Contract: cl-stack docs/capabilities/canvas.md, "canvas-protocol 0.11.0".
;;; Fixtures (tests/fixtures/theme/): tokens.sexp, styles.sexp, selectors.sexp,
;;; default-theme.json, and canvas-0.10.0.css (the stylesheet of 0.10.0, frozen).

(defvar *theme-sink* nil "Keeps a call's value alive so the compiler cannot drop the call.")

(defun %theme-fixture-path (name)
  (asdf:system-relative-pathname "canvas-protocol" (s+ "tests/fixtures/theme/" name)))

(defun %theme-fixture-text (name)
  (uiop:read-file-string (%theme-fixture-path name) :external-format :utf-8))

(defun %theme-fixture-form (name)
  (with-open-file (in (%theme-fixture-path name) :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package :keyword)))
      (read in))))

(defun %replace-all (string old new)
  (with-output-to-string (out)
    (loop with start = 0
          for at = (search old string :start2 start)
          while at
          do (write-string string out :start start :end at)
             (write-string new out)
             (setf start (+ at (length old)))
          finally (write-string string out :start start))))

(defun %count-of (needle haystack)
  (loop with start = 0
        for at = (search needle haystack :start2 start)
        while at count t do (setf start (+ at (length needle)))))

(defun %hand-rules (css)
  "The hand-written rules of a canvas stylesheet: from the box-sizing rule up to
the comment before the chart rules."
  (subseq css (search "*, *::before" css) (search "/* Chart series" css)))

(defun %rule-bodies (rules selector)
  "The declaration text of every top-level rule of RULES whose selector text is SELECTOR."
  (let ((head (s+ selector " {")))
    (loop with start = 0
          for at = (search head rules :start2 start)
          while at
          when (or (zerop at) (char= #\Newline (char rules (1- at))))
            collect (subseq rules (+ at (length head)) (position #\} rules :start at))
          do (setf start (+ at (length head))))))

(defun %declarations (body)
  "BODY -> alist of property and value text."
  (loop with start = 0
        for end = (or (position #\; body :start start) (length body))
        for text = (string-trim '(#\Space #\Newline #\Tab) (subseq body start end))
        for colon = (position #\: text)
        when colon
          collect (cons (subseq text 0 colon)
                        (string-trim '(#\Space) (subseq text (1+ colon))))
        do (setf start (1+ end))
        while (< start (length body))))

(defun %css-name (token-name)
  (format nil "--~(~A~)" token-name))

(defun %var (token-name)
  (format nil "var(~A)" (%css-name token-name)))

(defun %expected-tokens () (%theme-fixture-form "tokens.sexp"))
(defun %expected-styles () (%theme-fixture-form "styles.sexp"))

(defun %expected-token-css ()
  "The two generated token rules, from tokens.sexp."
  (let ((tokens (%expected-tokens)))
    (format nil ":root{color-scheme:light dark;~{~A~^;~}}~%@media (prefers-color-scheme: dark){:root{~{~A~^;~}}}~%"
            (loop for (name nil light) in tokens
                  collect (s+ (%css-name name) ":" light))
            (loop for (name nil nil dark) in tokens
                  when dark collect (s+ (%css-name name) ":" dark)))))

;;; Tokens

(deftest theme-default-tokens
  (let ((expected (%expected-tokens))
        (tokens (theme-tokens *default-theme*)))
    (ok (typep *default-theme* 'theme))
    (ok (eq :default (theme-name *default-theme*)))
    (ok (= 104 (length expected) (length tokens)))
    (ok (every (lambda (token) (typep token 'theme-token)) tokens))
    (ok (equal (mapcar #'first expected) (mapcar #'theme-token-name tokens))
        "names, in the order of the stylesheet")
    (ok (equal (mapcar #'second expected) (mapcar #'theme-token-kind tokens)))
    (ok (equal '(:bg :surface :raised :hover :fg :muted :line :line-strong :stripe :accent
                 :accent-fg :accent-soft :ok :warn :error :info :shade :shadow :radius
                 :radius-s :control :gap :font :font-mono)
               (subseq (mapcar #'theme-token-name tokens) 0 24))
        "the 24 tokens of 0.9.1 come first, unchanged")
    (loop for (name nil light dark) in expected
          do (ok (string= light (theme-css-value *default-theme* name))
                 (format nil "~(~A~) light" name))
             (ok (string= (or dark light) (theme-css-value *default-theme* name :scheme :dark))
                 (format nil "~(~A~) dark" name)))
    (ok (string= "--accent-soft" (theme-token-css-name (find-theme-token *default-theme* :accent-soft))))
    (ok (null (find-theme-token *default-theme* :no-such-token)))))

(deftest theme-typed-values
  (let ((th *default-theme*))
    (testing "a colour has channels and an alpha"
      (let ((bg (theme-value th :bg))
            (shade (theme-value th :shade))
            (dark (theme-value th :shade :scheme :dark)))
        (ok (typep bg 'theme-color))
        (ok (equal '(255 255 255) (list (theme-color-red bg) (theme-color-green bg) (theme-color-blue bg))))
        (ok (= 1 (theme-color-alpha bg)))
        (ok (string= "#ffffff" (theme-color-hex bg)))
        (ok (string= "#111114" (theme-color-hex (theme-value th :bg :scheme :dark))))
        (ok (equal '(24 24 27) (list (theme-color-red shade) (theme-color-green shade) (theme-color-blue shade))))
        (ok (= 8/25 (theme-color-alpha shade)))
        (ok (string= "#18181b" (theme-color-hex shade)) "the hex text leaves the alpha out")
        (ok (= 11/20 (theme-color-alpha dark)))
        (ok (string= "#3d63dd" (theme-color-hex (parse-theme-color "#3D63DD"))))
        (ok (= 1/2 (theme-color-alpha (parse-theme-color "#000000" 1/2))))))
    (testing "lengths are CSS pixels, numbers are exact"
      (ok (eql 8 (theme-value th :radius)))
      (ok (eql 28 (theme-value th :control)))
      (ok (eql 13 (theme-value th :text)))
      (ok (= 3/2 (theme-value th :leading)))
      (ok (eql 600 (theme-value th :weight-bold)))
      (ok (= -1/100 (theme-value th :tracking)))
      (ok (= 9/20 (theme-value th :disabled-opacity)))
      (ok (= 3/25 (theme-value th :transition)) "seconds")
      (ok (= 27/25 (theme-value th :primary-hover))))
    (testing "insets are top, right, bottom, left"
      (ok (equal '(3 12 3 12) (theme-value th :pad-button)))
      (ok (equal '(12 14 14 14) (theme-value th :pad-card))))
    (testing "a font is a list of family names"
      (ok (equal '("system-ui" "-apple-system" "Segoe UI" "Roboto" "Helvetica Neue" "sans-serif")
                 (theme-value th :font)))
      (ok (equal "Consolas" (fourth (theme-value th :font-mono)))))
    (testing "a shadow is a list of layers"
      (let ((layers (theme-value th :shadow)))
        (ok (= 2 (length layers)))
        (ok (every (lambda (layer) (typep layer 'theme-shadow)) layers))
        (ok (equal '(0 12 32) (list (theme-shadow-x (first layers)) (theme-shadow-y (first layers))
                                    (theme-shadow-blur (first layers)))))
        (ok (= 4/25 (theme-color-alpha (theme-shadow-color (first layers)))))
        (ok (equal '(0 2 8) (let ((layer (second (theme-value th :shadow :scheme :dark))))
                              (list (theme-shadow-x layer) (theme-shadow-y layer)
                                    (theme-shadow-blur layer)))))))
    (testing "a token that has one value has it in both schemes"
      (ok (eql (theme-value th :gap) (theme-value th :gap :scheme :dark)))
      (let ((token (find-theme-token th :radius)))
        (ok (eql 8 (theme-token-light token)))
        (ok (eql 8 (theme-token-dark token)))))))

(deftest theme-value-constructors
  (testing "made values print as CSS"
    (let ((th (make-theme
               :name :probe
               :tokens (list (make-theme-token :a :color (make-theme-color 1 2 3))
                             (make-theme-token :b :color (make-theme-color 1 2 3 1/4) (make-theme-color 0 0 0))
                             (make-theme-token :c :length 0)
                             (make-theme-token :d :length 5/2)
                             (make-theme-token :e :insets '(4 4 4 4))
                             (make-theme-token :f :insets '(1 2 3 4))
                             (make-theme-token :g :number 0.5)
                             (make-theme-token :h :duration 1)
                             (make-theme-token :i :font-family '("Fira Code" "monospace"))
                             (make-theme-token :j :shadow (list (make-theme-shadow 1 -2 0 (make-theme-color 9 9 9))))
                             (make-theme-token :k :em 0)
                             (make-theme-token :l :weight 700)))))
      (ok (string= "#010203" (theme-css-value th :a)))
      (ok (string= "rgba(1, 2, 3, 0.25)" (theme-css-value th :b)))
      (ok (string= "#000000" (theme-css-value th :b :scheme :dark)))
      (ok (string= "0px" (theme-css-value th :c)))
      (ok (string= "2.5px" (theme-css-value th :d)))
      (ok (string= "4px" (theme-css-value th :e)))
      (ok (string= "1px 2px 3px 4px" (theme-css-value th :f)))
      (ok (string= "0.5" (theme-css-value th :g)))
      (ok (string= "1s" (theme-css-value th :h)))
      (ok (string= "\"Fira Code\", monospace" (theme-css-value th :i)))
      (ok (string= "1px -2px 0 #090909" (theme-css-value th :j)))
      (ok (string= "0em" (theme-css-value th :k)))
      (ok (string= "700" (theme-css-value th :l)))))
  (testing "a value of the wrong type is a TYPE-ERROR"
    (ok (signals (setf *theme-sink* (make-theme-color 256 0 0)) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-color 0 0 0 2)) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-token :x :color "red")) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-token :x :length "8px")) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-token :x :insets '(1 2))) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-token :x :no-such-kind 1)) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-token "x" :length 1)) 'type-error))
    (ok (signals (setf *theme-sink* (make-theme-shadow 0 0 0 "#000000")) 'type-error))
    (ok (signals (setf *theme-sink* (parse-theme-color "red")) 'canvas-theme-error))))

(deftest theme-unknown-token
  (ok (signals (setf *theme-sink* (theme-value *default-theme* :no-such-token)) 'canvas-unknown-token))
  (ok (signals (setf *theme-sink* (theme-css-value *default-theme* :no-such-token)) 'canvas-unknown-token))
  (ok (subtypep 'canvas-unknown-token 'canvas-theme-error))
  (ok (subtypep 'canvas-theme-error 'canvas-error))
  (ok (eq :no-such-token
          (handler-case (theme-value *default-theme* :no-such-token)
            (canvas-unknown-token (c) (canvas-unknown-token-name c)))))
  (ok (eql 7 (handler-bind ((canvas-unknown-token (lambda (c) (use-value 7 c))))
               (theme-value *default-theme* :no-such-token)))
      "USE-VALUE gives the value")
  (ok (string= "1px" (handler-bind ((canvas-unknown-token (lambda (c) (use-value "1px" c))))
                       (theme-css-value *default-theme* :no-such-token)))))

;;; The stylesheet

(deftest theme-token-css-generated
  (let ((css (theme-token-css))
        (sheet (canvas-stylesheet)))
    (ok (string= (%expected-token-css) css)
        "two minified rules, each on its own line: every token, then the dark values that differ")
    (ok (string= css (theme-token-css *default-theme*)))
    (ok (typep (theme-token-stylesheet) 'stack-css:stylesheet))
    (ok (= 2 (length (stack-css:stylesheet-rules (theme-token-stylesheet *default-theme*)))))
    (ok (= 1 (%count-of css sheet)) "assets/canvas.css carries the generated token rules once")
    (ok (eql (search css sheet) (+ 3 (search (format nil "*/~%") sheet)))
        "right after the header comment")
    (ok (eql (+ (search css sheet) (length css)) (search "*, *::before" sheet))
        "and right before the first hand-written rule")
    (ok (= 2 (%count-of ":root{color-scheme:light dark;" sheet))
        "no other :root rule but the chart colours'")
    (ok (= 0 (%count-of ":root {" sheet)) "no hand-written :root block is left")))

;; The changes of the look since 0.10.0: (OLD . NEW), each once in the rules of 0.10.0.
;; 0.15.0 (#53): a disabled control does not react to the pointer, as the theme's masks
;; say. :where() adds no specificity, so no other rule wins or loses.
(defparameter *look-changes*
  '(("input:not([type=\"checkbox\"]):not([type=\"radio\"]):hover, select:hover, textarea:hover {"
     . "input:not([type=\"checkbox\"]):not([type=\"radio\"]):hover:where(:enabled), select:hover:where(:enabled), textarea:hover:where(:enabled) {")
    ;; #54: a length of zero has its unit; the computed value is the same
    ("{ border: 0; border-radius: 0; padding: 0; }"
     . "{ border: 0px; border-radius: 0px; padding: 0; }")
    ("
button:hover {" . "
button:hover:where(:enabled) {")
    ("
button:active {" . "
button:active:where(:enabled) {")
    ("
button[type=\"submit\"]:hover {" . "
button[type=\"submit\"]:hover:where(:enabled) {")
    ("
button[disabled]:hover { background: var(--raised); }" . "")
    ("
[role=\"tab\"]:hover {" . "
[role=\"tab\"]:hover:where(:enabled) {")
    ("
[role=\"toolbar\"] button:hover {" . "
[role=\"toolbar\"] button:hover:where(:enabled) {")
    ("figure[data-chart] { margin: 0; }
figure[data-chart] svg { max-width: 100%; height: auto; }"
     . "/* The text of a chart scales with it: below the least width the figure scrolls. */
figure[data-chart] { margin: 0; overflow-x: auto; }
figure[data-chart] svg { max-width: 100%; min-width: 320px; height: auto; }
figure[data-chart-width=\"wide\"] svg { min-width: 480px; }")
    ("figure[data-chart-width=\"wide\"] svg { min-width: 480px; }"
     . "figure[data-chart-width=\"wide\"] svg { min-width: 480px; }
/* A grid with charts has as many columns as fit at their least width (in a card with its padding), at most those asked for. */
@media (min-width: 40rem) {
  [data-layout=\"grid\"]:has(figure[data-chart]) { --chart-columns: 2; --chart-least: 320px; --chart-room: 0px;
    grid-template-columns: repeat(auto-fill, minmax(min(100%, max(var(--chart-least) + var(--chart-room), 100% / (var(--chart-columns) + 1) + 1px)), 1fr)); }
  [data-columns=\"1\"]:has(figure[data-chart]) { --chart-columns: 1; }
  [data-columns=\"3\"]:has(figure[data-chart]) { --chart-columns: 3; }
  [data-columns=\"4\"]:has(figure[data-chart]) { --chart-columns: 4; }
  [data-columns=\"5\"]:has(figure[data-chart]) { --chart-columns: 5; }
  [data-columns=\"6\"]:has(figure[data-chart]) { --chart-columns: 6; }
  [data-layout=\"grid\"]:has(figure[data-chart-width=\"wide\"]) { --chart-least: 480px; }
  [data-layout=\"grid\"]:has(article figure[data-chart]) { --chart-room: 30px; }
}
@media print {
  figure[data-chart] svg { min-width: 0; }
  [data-layout=\"grid\"]:has(figure[data-chart]) { --chart-least: 0px; }
}")
    ("@media (max-width: 40rem) {"
     . "/* Widgets: what floats, selects, opens and drags. By role, aria-*, popover and data-* only. */
[hidden] { display: none !important; }
/* A popover has no shade and stands where the view puts it; data-popover=\"center\" is the middle of the page. */
[popover] { position: fixed; inset: auto; transform: none; margin: 0; max-height: calc(100vh - 16px); overflow: auto; color: var(--fg);
  background: var(--raised); border: 1px solid var(--line-strong); border-radius: var(--radius); box-shadow: var(--shadow); }
[popover]:not(:popover-open) { display: none; }
[popover][role=\"dialog\"] { width: max-content; max-width: min(26rem, calc(100vw - 32px)); padding: 10px 12px; box-shadow: var(--shadow); }
[popover][data-popover=\"center\"] { top: 50%; left: 50%; transform: translate(-50%, -50%); padding: 16px; }
[popover][role=\"listbox\"], [popover][role=\"menu\"] { z-index: 10; }
/* A list fills its container; one that floats is no wider than a field. */
[role=\"listbox\"] { list-style: none; margin: 0; padding: 4px; max-height: 24rem; overflow-y: auto;
  background: var(--raised); border: 1px solid var(--line); border-radius: var(--radius); }
[popover][role=\"listbox\"] { max-width: min(32rem, calc(100vw - 16px)); }
[role=\"tree\"]:has(> li > [data-row]) { max-height: 24rem; overflow-y: auto; }
[role=\"option\"], [role=\"treeitem\"] > [data-row] { padding: 2px 6px; border-radius: 4px; cursor: default; user-select: none; }
[role=\"option\"] > small { display: block; color: var(--muted); }
[role=\"option\"]:hover:not([aria-disabled=\"true\"]), [role=\"treeitem\"] > [data-row]:hover { background: var(--hover); }
[role=\"option\"][aria-selected=\"true\"], [role=\"treeitem\"][aria-selected=\"true\"] > [data-row] { background: var(--accent-soft); }
[role=\"treeitem\"]:has(> [data-row]) { padding: 0; }
[data-marker] { display: inline-block; width: 14px; color: var(--muted); }
[aria-expanded=\"false\"] > [data-row] > [data-marker]::before { content: \"\\25B8\"; }
[aria-expanded=\"true\"] > [data-row] > [data-marker]::before { content: \"\\25BE\"; }
:focus-visible [data-active]:is([role=\"option\"], tr), :focus-visible [data-active] > [data-row], [popover] [data-active][role=\"option\"] {
  outline: 2px solid var(--accent); outline-offset: calc(0px - 2px); }
[aria-disabled=\"true\"] { opacity: 0.45; }
[role=\"menuitemcheckbox\"]::before, [role=\"menuitemradio\"]::before, [role=\"menu\"]:has([aria-checked]) [role=\"menuitem\"]::before {
  content: \"\"; width: 14px; }
[role=\"menuitemcheckbox\"][aria-checked=\"true\"]::before { content: \"\\2713\"; }
[role=\"menuitemradio\"][aria-checked=\"true\"]::before { content: \"\\2022\"; }
/* A switch drawn as one, where the view asks for it: data-switch on the input. */
input[data-switch] { appearance: none; box-sizing: border-box; width: calc(1.25em + 1em); height: 1.25em; padding: 2px;
  border-radius: 1em; background: var(--line-strong); cursor: pointer; }
input[data-switch]::before { content: \"\"; display: block; width: calc(1.25em - 2 * 2px); height: 100%; border-radius: 50%; background: var(--raised); }
input[data-switch]:checked { background: var(--accent); }
input[data-switch]:checked::before { margin-left: 1em; }
@media (forced-colors: active) { input[data-switch] { appearance: auto; } input[data-switch]::before { content: none; } }
details:has(> [role=\"menu\"]) { position: relative; }
details > [role=\"menu\"] { position: absolute; z-index: 5; }
nav:has(> details > [role=\"menu\"]) { display: flex; gap: 4px; }
[data-split] > [role=\"separator\"] { flex: none; width: 8px; margin: 0; border: 0; background: var(--line); cursor: col-resize; touch-action: none; }
[data-split=\"vertical\"] > [role=\"separator\"] { width: auto; height: 8px; cursor: row-resize; }
[data-split] > [role=\"separator\"]:is(:hover, :focus-visible) { background: var(--accent); }
[draggable=\"true\"] { cursor: grab; }
[data-drop=\"on\"] { outline: 2px dashed var(--accent); }
[data-drop=\"before\"] { box-shadow: 0 calc(0px - 2px) 0 var(--accent); }
[data-drop=\"after\"] { box-shadow: 0 2px 0 var(--accent); }
[aria-busy=\"true\"] { cursor: progress; }
button[aria-busy=\"true\"]::after { content: \"\"; width: 1em; height: 1em; border: 2px solid currentColor; border-right-color: transparent;
  border-radius: 50%; animation: canvas-busy 1s linear infinite; }
@keyframes canvas-busy { to { transform: rotate(1turn); } }
@media (prefers-reduced-motion: reduce) { button[aria-busy=\"true\"]::after { animation: none; } }
@media (max-width: 40rem) {")))

(defun %look-of-0.10.0 ()
  "The hand-written rules of 0.10.0 with *LOOK-CHANGES* made."
  (let ((rules (%hand-rules (%theme-fixture-text "canvas-0.10.0.css"))))
    (loop for (old . new) in *look-changes*
          do (assert (= 1 (%count-of old rules)) () "not once in 0.10.0: ~A" old)
             (setf rules (%replace-all rules old new)))
    rules))

(deftest theme-stylesheet-look-unchanged
  ;; The rules of the sheet, with each token added since 0.10.0 replaced by its value,
  ;; are the rules of 0.10.0 character for character: no declaration changed value.
  (let* ((old (%look-of-0.10.0))
         (new (%hand-rules (canvas-stylesheet)))
         (added (nthcdr 24 (%expected-tokens)))
         ;; the parts of a checkbox, a radio button and a range that a browser draws
         (drawn '(:radius-check :check-dot :check-stroke :thumb :radius-full))
         (expanded new))
    (loop for (name nil light) in added
          do (setf expanded (%replace-all expanded (%var name) light)))
    (ok (string= old expanded) "only literals became var(--token)")
    (ok (= 80 (length added)))
    (ok (equal drawn (mapcar #'first (last added 5))))
    (loop for (name) in added
          do (if (member name drawn)
                 (ok (null (search (%var name) new)) (format nil "~(~A~) is for a drawn shape only" name))
                 (ok (search (%var name) new) (format nil "~(~A~) is used by a rule" name))))
    (testing "the literals of the issues are gone from the rules"
      (dolist (literal '("13px/1.5" "font-size: 1" "font-weight: 4" "font-weight: 5" "font-weight: 6"
                         "letter-spacing: 0" "letter-spacing: -" "0.12s" "0.45" "1.08"
                         "padding: 3px 12px" "padding: 3px 9px" "padding: 6px 12px;"
                         "padding: 12px 14px 14px" "border-radius: 4px" "border-radius: 12px"
                         "outline: 2px" "outline-offset: 1px" "0 0 0 3px" "width: 15px" "height: 15px"
                         "min-height: 18px" "{ gap: 6px; }" "{ gap: 24px; }"
                         ;; 0.14.0 (#52)
                         "1px solid" "2px solid" "width: 1px" "width: 3px" "line-height: 1"
                         "font-size: 8px" "opacity: 0" "min-height: 30px" " height: 6px"
                         "border-radius: 9px" "border-radius: 2px" "outline-offset: 2px"
                         "5px 5px" "padding-right: 28px" "padding-left: 14px" "padding-bottom: 1"
                         "padding-bottom: 6" "padding-top: 4" "1.25em"
                         " gap: 1" " gap: 2" " gap: 4" " gap: 6" " gap: 8"
                         "padding: 0 " "padding: 1px" "padding: 2" "padding: 4" "padding: 6"
                         "padding: 8" "padding: 10" "padding: 12px 0" "padding: 16"))
        (ok (null (search literal new)) literal)))
    (testing "the chart rules still end the sheet"
      (let ((sheet (canvas-stylesheet)) (chart (chart-css)))
        (ok (string= chart (subseq sheet (- (length sheet) (length chart)))))))))

(deftest theme-readme-lists-tokens
  (let ((readme (uiop:read-file-string (asdf:system-relative-pathname "canvas-protocol" "README.md")
                                       :external-format :utf-8)))
    (loop for (name) in (%expected-tokens)
          do (ok (search (s+ "`" (%css-name name) "`") readme) (%css-name name)))))

;;; States

(deftest theme-default-styles
  (let ((th *default-theme*))
    (ok (equal '(:normal :read-only :hover :pressed :selected :focused :invalid :disabled)
               (theme-states th))
        "weakest first")
    (ok (equal '((:disabled :hover) (:disabled :pressed) (:disabled :focused)) (theme-masks th)))
    (ok (equal (%expected-styles) (theme-styles th)))
    (ok (= 324 (length (theme-styles th))))
    (ok (equal '(:button :field :checkbox :table-header :table-cell :table-row :tab :tree-item
                 :card :badge :dialog :toolbar-button :link
                 ;; 0.14.0 (#52)
                 :page :heading :text :label :hint :radio :slider :progress :meter :table
                 :table-caption :pager :tab-strip :tab-panel :separator :code :fieldset :legend
                 :details :summary :split :pane :divider :toolbar :status :menu-bar :menu
                 :menu-item :pair-list :pair-key :card-header :card-footer :figure-caption
                 :tree :icon :alert)
               (theme-components th)))
    (ok (every (lambda (fact) (find-theme-token th (fifth fact))) (theme-styles th))
        "every fact names a token of the theme")))

(deftest theme-styles-match-stylesheet
  ;; Every fact is stated by a rule of assets/canvas.css through var(--token),
  ;; or is listed as not in the sheet: the data and the sheet cannot drift.
  (let* ((map (%theme-fixture-form "selectors.sexp"))
         (rules (%hand-rules (canvas-stylesheet)))
         (selectors (getf map :rules))
         (properties (getf map :properties))
         (absent (getf map :not-in-css)))
    (dolist (fact (theme-styles *default-theme*))
      (destructuring-bind (component variant state property token) fact
        (unless (member fact absent :test #'equal)
          (let* ((entry (assoc (list component variant state) selectors :test #'equal))
                 (names (rest (assoc property properties)))
                 (declarations (loop for selector in (rest entry)
                                     append (loop for body in (%rule-bodies rules selector)
                                                  append (%declarations body)))))
            (ok (and entry names
                     (some (lambda (declaration)
                             (and (member (car declaration) names :test #'string=)
                                  (search (%var token) (cdr declaration))))
                           declarations))
                (format nil "~(~S~)" fact))))))
    (ok (= 28 (length absent)))
    (ok (subsetp absent (theme-styles *default-theme*) :test #'equal))))

(deftest theme-component-style
  (let ((th *default-theme*))
    (flet ((style (component &rest keys) (apply #'component-style th component keys)))
      (testing "no state is :normal alone"
        (ok (equal '(:background :raised :border :line-strong :text :fg :radius :radius-s
                     :height :control :padding :pad-button :font-size :text :weight :weight-medium
                     :gap :gap-s)
                   (style :button))
            "a plist of property and token name, properties in the order of the facts")
        (ok (equal (style :button) (style :button :states '(:normal))))
        (ok (equal (style :button) (style :button :variant :base))))
      (testing "the strongest active state that says a property wins it"
        (ok (eq :hover (getf (style :button :states '(:hover)) :background)))
        (ok (eq :line (getf (style :button :states '(:hover :pressed)) :background)))
        (ok (eq :line (getf (style :button :states '(:pressed :hover)) :background)) "order of STATES does not matter")
        (ok (eq :line-strong (getf (style :button :states '(:pressed)) :border)) "the rest falls through to :normal")
        (ok (eq :accent (getf (style :button :states '(:focused)) :outline)))
        (ok (eq :focus-width (getf (style :button :states '(:focused)) :outline-width)))
        (ok (null (getf (style :button) :outline)))
        (ok (eq :muted (getf (style :field :states '(:hover)) :border)))
        (ok (eq :accent (getf (style :field :states '(:hover :focused)) :border)))
        (ok (eq :error (getf (style :field :states '(:hover :focused :invalid)) :border)))
        (ok (eq :accent-soft (getf (style :field :states '(:focused :invalid)) :ring)))
        (ok (eq :surface (getf (style :field :states '(:read-only)) :background)))
        (ok (eq :accent-soft (getf (style :table-row :states '(:hover :selected)) :background)))
        (ok (equal '(:background :surface) (style :table-row :states '(:hover))))
        (ok (null (style :table-row))))
      (testing "a masked state says nothing"
        (let ((disabled (style :button :states '(:hover :pressed :focused :disabled))))
          (ok (eq :raised (getf disabled :background)))
          (ok (eq :disabled-opacity (getf disabled :opacity)))
          (ok (null (getf disabled :outline)))))
      (testing "a variant's fact beats the base's, whatever the state"
        (ok (eq :accent (getf (style :button :variant :primary) :background)))
        (ok (eq :accent-fg (getf (style :button :variant :primary) :text)))
        (ok (eq :accent (getf (style :button :variant :primary :states '(:pressed)) :background)))
        (ok (eq :accent (getf (style :button :variant :primary :states '(:hover)) :background)))
        (ok (eq :primary-hover (getf (style :button :variant :primary :states '(:hover)) :brightness)))
        (ok (null (getf (style :button :states '(:hover)) :brightness)))
        (ok (eq :radius-s (getf (style :button :variant :primary) :radius)) "the base's facts still hold")
        (ok (eq :ok (getf (style :badge :variant :ok) :text)))
        (ok (eq :surface (getf (style :badge :variant :ok) :background)))
        (ok (equal (style :button) (style :button :variant :no-such-variant))
            "an unknown variant has no facts of its own"))
      (testing "unknown names"
        (ok (null (style :no-such-component)))
        (ok (signals (setf *theme-sink* (style :button :states '(:no-such-state))) 'canvas-theme-error)))
      (testing "the value is one more read"
        (ok (string= "#efeff1"
                     (theme-color-hex (theme-value th (getf (style :button :states '(:hover)) :background)))))
        (ok (string= "#26262c"
                     (theme-color-hex (theme-value th (getf (style :button :states '(:hover)) :background)
                                                   :scheme :dark))))))))

(deftest theme-drawn-components
  ;; 0.14.0 (#52): what a backend that draws its own widgets asks for.
  (let ((th *default-theme*))
    (flet ((style (component &rest keys) (apply #'component-style th component keys)))
      (testing "a checkbox and a radio button have their mark only when selected"
        (ok (null (getf (style :checkbox) :mark)))
        (ok (null (getf (style :radio) :mark)))
        (let ((on (style :checkbox :states '(:selected))))
          (ok (equal '(:accent :accent :accent-fg :check-stroke)
                     (list (getf on :background) (getf on :border) (getf on :mark) (getf on :mark-width)))))
        (let ((on (style :radio :states '(:selected))))
          (ok (equal '(:raised :accent :accent :check-dot)
                     (list (getf on :background) (getf on :border) (getf on :mark) (getf on :mark-size))))))
      (testing "kinds of field"
        (ok (eq :arrow-room (getf (style :field :variant :select) :arrow-room)))
        (ok (eq :pad-field (getf (style :field :variant :select) :padding)))
        (ok (eq :pad-area (getf (style :field :variant :multi-line) :padding)))
        (ok (null (getf (style :field) :arrow))))
      (testing "a disclosure inside a tree has no frame"
        (let ((tree (style :details :variant :tree)))
          (dolist (property '(:border-width :radius :padding :gap))
            (let ((value (theme-value th (getf tree property))))
              (ok (if (listp value) (every #'zerop value) (zerop value)) (string property)))))
        (ok (eq :weight (getf (style :summary :variant :tree) :weight))))
      (testing "a pressed toolbar button keeps the colour of the pointer over it"
        (ok (eq :hover (getf (style :toolbar-button :states '(:hover :pressed)) :background)))
        (ok (eq :line (getf (style :menu-item :states '(:hover :pressed)) :background))))
      (testing "an alert is a dialog with a coloured title"
        (ok (equal (style :dialog) (loop for (property nil) on (style :dialog) by #'cddr
                                         append (list property (getf (style :alert) property)))))
        (ok (eq :error (getf (style :alert :variant :error) :title)))
        (ok (eq :warn (getf (style :alert :variant :warning) :title))))
      (testing "every component that takes the focus shows it, and not while disabled"
        (dolist (component '(:button :field :checkbox :radio :slider :table-header :table-row :tab
                             :tree-item :toolbar-button :menu-item :link :summary))
          (ok (not (equal (style component) (style component :states '(:focused)))) (string component))
          (ok (equal (style component :states '(:disabled))
                     (style component :states '(:focused :disabled)))
              (string component)))))))

(deftest theme-style-program-is-datalog
  ;; The rules are a logic-protocol program a caller can query, extend and explain.
  (let* ((th *default-theme*)
         (program (theme-style-program th))
         (assume (theme-style-assumptions th :button :states '(:pressed) :variant :primary)))
    (ok (typep program 'logic-protocol:program))
    (ok (eq program (theme-style-program th)) "built once per theme")
    (ok (equal '((:component :button :primary) (:active :pressed)) assume))
    (ok (equal '((:component :field :base)) (theme-style-assumptions th :field)))
    (ok (signals (setf *theme-sink* (theme-style-assumptions th :field :states '(:no-such-state)))
            'canvas-theme-error))
    (ok (equal '(((?token . :accent)))
               (logic-protocol:query program '(:applies :button :background ?token) :assume assume)))
    (ok (null (logic-protocol:query program '(:applies :button :background :line) :assume assume)))
    (ok (typep (logic-protocol:explain program '(:applies :button :background :accent) :assume assume)
               'logic-protocol:proof)
        "why the primary button is accent while pressed")
    (ok (equal '(((?state . :normal)) ((?state . :pressed)))
               (logic-protocol:query program '(:live ?state) :assume assume)))
    (ok (equal '(((?state . :disabled)) ((?state . :normal)))
               (logic-protocol:query program '(:live ?state)
                                     :assume (theme-style-assumptions th :button :states '(:hover :disabled)))))
    (ok (equal '(((?n . 2)))
               (logic-protocol:query program '(:state-rank :hover ?n))))
    (ok (logic-protocol:query program '(:style :button :base :hover :background :hover)))
    (ok (logic-protocol:query program '(:masks :disabled :hover)))
    (ok (null (logic-protocol:query program '(:applies :button ?property ?token)))
        "nothing applies until a component is assumed")))

;;; A consumer's theme

(defun %derived-theme ()
  (derive-theme *default-theme*
                :name :mine
                :tokens (list (make-theme-token :accent :color (make-theme-color 255 0 0)
                                                (make-theme-color 255 128 128))
                              (make-theme-token :brand :length 40))
                :styles '((:button :base :hover :background :accent-soft)
                          (:button :base :hover :border :accent))))

(deftest theme-derive
  (let ((th (%derived-theme)))
    (ok (eq :mine (theme-name th)))
    (ok (= 105 (length (theme-tokens th))))
    (ok (eq :accent (theme-token-name (nth 9 (theme-tokens th)))) "a replaced token keeps its place")
    (ok (eq :brand (theme-token-name (car (last (theme-tokens th))))) "a new one goes last")
    (ok (string= "#ff0000" (theme-css-value th :accent)))
    (ok (string= "#ff8080" (theme-css-value th :accent :scheme :dark)))
    (ok (string= "#3d63dd" (theme-css-value *default-theme* :accent)) "the base is not changed")
    (ok (= 104 (length (theme-tokens *default-theme*))))
    (ok (equal (theme-states *default-theme*) (theme-states th)))
    (ok (equal (theme-masks *default-theme*) (theme-masks th)))
    (ok (= 325 (length (theme-styles th))) "one fact replaced, one added")
    (ok (= 324 (length (theme-styles *default-theme*))))
    (ok (eq :accent-soft (getf (component-style th :button :states '(:hover)) :background)))
    (ok (eq :accent (getf (component-style th :button :states '(:hover)) :border)))
    (ok (eq :hover (getf (component-style *default-theme* :button :states '(:hover)) :background)))
    (ok (eq :custom (theme-name (derive-theme *default-theme*))))
    (ok (equal (theme-styles *default-theme*) (theme-styles (derive-theme *default-theme*))))
    (testing "what a derived theme may not do"
      (ok (signals (setf *theme-sink*
                         (derive-theme *default-theme*
                                       :tokens (list (make-theme-token :accent :length 3))))
              'canvas-theme-error)
          "change a token's kind")
      (ok (signals (setf *theme-sink*
                         (derive-theme *default-theme*
                                       :styles '((:button :base :hover :background :no-such-token))))
              'canvas-theme-error)
          "name a token it does not have")
      (ok (signals (setf *theme-sink*
                         (derive-theme *default-theme*
                                       :styles '((:button :base :no-such-state :background :accent))))
              'canvas-theme-error)
          "name a state it does not have"))))

(deftest theme-make
  (let ((th (make-theme :name :tiny
                        :tokens (list (make-theme-token :ink :color (make-theme-color 0 0 0))
                                      (make-theme-token :paper :color (make-theme-color 255 255 255)))
                        :states '(:normal :on)
                        :styles '((:lamp :base :normal :background :ink)
                                  (:lamp :base :on :background :paper)))))
    (ok (equal '(:lamp) (theme-components th)))
    (ok (null (theme-masks th)))
    (ok (equal '(:background :ink) (component-style th :lamp)))
    (ok (equal '(:background :paper) (component-style th :lamp :states '(:on))))
    (ok (string= (format nil ":root{--ink:#000000;--paper:#ffffff}~%") (theme-token-css th))
        "one rule when no dark value differs (css-protocol then leaves color-scheme out)"))
  (ok (signals (setf *theme-sink*
                     (make-theme :tokens (list (make-theme-token :a :length 1)
                                               (make-theme-token :a :length 2))))
          'canvas-theme-error)
      "two tokens of one name")
  (ok (signals (setf *theme-sink* (make-theme :states '(:hover :normal))) 'canvas-theme-error)
      "the first state is :normal")
  (ok (signals (setf *theme-sink* (make-theme :states '(:normal :on) :masks '((:on :off))))
          'canvas-theme-error)
      "a mask names states of the theme"))

(deftest theme-served-stylesheet
  (let* ((default (canvas-stylesheet))
         (th (%derived-theme))
         (mine (let ((*canvas-theme* th)) (canvas-stylesheet))))
    (ok (eq :placeholder *canvas-theme*) "the default is unchanged")
    (ok (equalp (theme-stylesheet :placeholder) (theme-stylesheet *default-theme*))
        "the default theme's sheet is the committed file")
    (ok (typep (theme-stylesheet th) '(vector (unsigned-byte 8))))
    (ok (string= mine (%replace-all default (theme-token-css) (theme-token-css th)))
        "a theme's sheet is canvas.css with that theme's token rules")
    (ok (search "--accent:#ff0000;" mine))
    (ok (search "--brand:40px" mine))
    (ok (search "{:root{--bg:#111114;" mine))
    (ok (search "--accent:#ff8080;" mine))
    (ok (null (search "--accent:#3d63dd" mine)))
    (ok (string= (%hand-rules default) (%hand-rules mine)) "the rules are the same")))

;;; The serialised form

(deftest theme-json-document
  (let* ((golden (string-right-trim '(#\Newline #\Return) (%theme-fixture-text "default-theme.json")))
         (json (theme-json *default-theme*))
         (document (theme-document *default-theme*)))
    (ok (string= golden json) "tests/fixtures/theme/default-theme.json")
    (ok (string= json (stack-json:encode document)))
    (ok (equal '("format" "version" "name" "tokens" "states" "masks" "styles") (mapcar #'car document)))
    (ok (equal "canvas-theme" (cdr (assoc "format" document :test #'string=))))
    (ok (eql 1 (cdr (assoc "version" document :test #'string=))))
    (testing "what a reader that is not Lisp sees"
      (let* ((read (stack-json:decode json))
             (tokens (gethash "tokens" read))
             (shade (find "shade" tokens :key (lambda (token) (gethash "name" token)) :test #'equal))
             (shadow (find "shadow" tokens :key (lambda (token) (gethash "name" token)) :test #'equal))
             (card (find "pad-card" tokens :key (lambda (token) (gethash "name" token)) :test #'equal))
             (font (find "font" tokens :key (lambda (token) (gethash "name" token)) :test #'equal)))
        (ok (equal "default" (gethash "name" read)))
        (ok (= 104 (length tokens)))
        (ok (equal "color" (gethash "kind" shade)))
        (ok (equal "#18181b" (gethash "hex" (gethash "light" shade))))
        (ok (= 0.32d0 (gethash "alpha" (gethash "light" shade))))
        (ok (equal "#000000" (gethash "hex" (gethash "dark" shade))))
        (ok (equalp #(12 14 14 14) (gethash "light" card)))
        (ok (equal "Segoe UI" (elt (gethash "light" font) 2)))
        (ok (= 2 (length (gethash "dark" shadow))))
        (ok (eql 40 (gethash "blur" (elt (gethash "dark" shadow) 0))))
        (ok (equal "#000000" (gethash "hex" (gethash "color" (elt (gethash "dark" shadow) 0)))))
        (ok (equalp #("normal" "read-only" "hover" "pressed" "selected" "focused" "invalid" "disabled")
                    (gethash "states" read)))
        (ok (equalp #("disabled" "hover") (elt (gethash "masks" read) 0)))
        (ok (equalp #("button" "base" "normal" "background" "raised") (elt (gethash "styles" read) 0)))
        (ok (= 324 (length (gethash "styles" read))))))))

(deftest theme-json-round-trip
  (let* ((json (theme-json *default-theme*))
         (back (parse-theme-json json))
         (mine (%derived-theme)))
    (ok (typep back 'theme))
    (ok (string= json (theme-json back)))
    (ok (eq :default (theme-name back)))
    (ok (equal (theme-styles *default-theme*) (theme-styles back)))
    (ok (= 8/25 (theme-color-alpha (theme-value back :shade))) "numbers come back exact")
    (ok (= 9/20 (theme-value back :disabled-opacity)))
    (ok (string= (theme-token-css *default-theme*) (theme-token-css back)))
    (ok (equal (component-style *default-theme* :field :states '(:focused :invalid))
               (component-style back :field :states '(:focused :invalid))))
    (ok (string= (theme-json mine) (theme-json (parse-theme-json (theme-json mine)))))
    (testing "a document that is not a theme"
      (ok (signals (setf *theme-sink* (parse-theme-json "{\"format\":\"other\",\"version\":1}"))
              'canvas-theme-error))
      (ok (signals (setf *theme-sink* (parse-theme-json (%replace-all json "\"version\":1" "\"version\":2")))
              'canvas-theme-error)
          "a version this release does not read")
      (ok (signals (setf *theme-sink* (parse-theme-json "[1,2]")) 'canvas-theme-error))
      (ok (signals (setf *theme-sink* (parse-theme-json (%replace-all json "\"kind\":\"length\"" "\"kind\":\"sound\"")))
              'canvas-theme-error)
          "an unknown kind")
      (ok (signals (setf *theme-sink* (parse-theme-json (%replace-all json "\"name\":\"bg\"" "\"name\":\"B G\"")))
              'canvas-theme-error)
          "a name that is not lower-case letters, digits and hyphens")
      (ok (signals (setf *theme-sink* (parse-theme-json (%replace-all json "\"hex\":\"#ffffff\"" "\"hex\":\"white\"")))
              'canvas-theme-error)
          "a colour that is not #rrggbb"))))

(deftest theme-exports
  (dolist (name '("THEME" "MAKE-THEME" "DERIVE-THEME" "*DEFAULT-THEME*" "THEME-NAME" "THEME-TOKENS"
                  "THEME-STATES" "THEME-MASKS" "THEME-STYLES" "THEME-COMPONENTS" "FIND-THEME-TOKEN"
                  "THEME-VALUE" "THEME-CSS-VALUE"
                  "THEME-TOKEN" "MAKE-THEME-TOKEN" "THEME-TOKEN-NAME" "THEME-TOKEN-KIND"
                  "THEME-TOKEN-LIGHT" "THEME-TOKEN-DARK" "THEME-TOKEN-CSS-NAME"
                  "THEME-COLOR" "MAKE-THEME-COLOR" "PARSE-THEME-COLOR" "THEME-COLOR-RED"
                  "THEME-COLOR-GREEN" "THEME-COLOR-BLUE" "THEME-COLOR-ALPHA" "THEME-COLOR-HEX"
                  "THEME-SHADOW" "MAKE-THEME-SHADOW" "THEME-SHADOW-X" "THEME-SHADOW-Y"
                  "THEME-SHADOW-BLUR" "THEME-SHADOW-COLOR"
                  "THEME-TOKEN-STYLESHEET" "THEME-TOKEN-CSS"
                  "COMPONENT-STYLE" "THEME-STYLE-PROGRAM" "THEME-STYLE-ASSUMPTIONS"
                  "THEME-DOCUMENT" "THEME-JSON" "PARSE-THEME-JSON"
                  "CANVAS-THEME-ERROR" "CANVAS-UNKNOWN-TOKEN" "CANVAS-UNKNOWN-TOKEN-NAME"))
    (ok (eq :external (nth-value 1 (find-symbol name :canvas-protocol))) name)))

(deftest theme-symbols-are-theme-protocols
  ;; 0.22.0 (cl-stack#1391): the theme moved; CANVAS:MAKE-THEME is THEME-PROTOCOL:MAKE-THEME
  (let ((new '("THEME-WIDGETS" "WIDGET-THEME" "THEME-ANNOTATION" "THEME-VECTORS-PATHNAME")))
    (do-external-symbols (symbol :theme-protocol)
      (unless (member symbol new :test #'string=)
        (ok (equal (list symbol :external)
                   (multiple-value-list (find-symbol (symbol-name symbol) :canvas-protocol)))
            (symbol-name symbol)))))
  (testing "what needs the stylesheet stayed"
    (dolist (name '("THEME-TOKEN-STYLESHEET" "THEME-TOKEN-CSS" "THEME-STYLESHEET" "*CANVAS-THEME*"))
      (ok (null (find-symbol name :theme-protocol)) name))))
