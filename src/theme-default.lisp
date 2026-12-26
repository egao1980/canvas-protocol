(in-package #:canvas-protocol)

;;; The theme as data (0.11.0, canvas-protocol#49), 4 of 6: the default theme.
;;;
;;; The look of assets/canvas.css. The token rules of the sheet are generated from
;;; here (theme-css.lisp); the style facts are checked against its rules by
;;; tests/theme-data-test.lisp. Lengths are CSS pixels, times seconds.
;;;
;;; 0.14.0 (#52): the facts cover every component, so a backend that draws its own
;;; widgets writes no colour and no measure itself. What a fact cannot say is in the
;;; README ("The facts of a component").

(defun %rgb (integer &optional (alpha 1))
  (make-theme-color (ldb (byte 8 16) integer) (ldb (byte 8 8) integer) (ldb (byte 8 0) integer)
                    alpha))

(defun %default-colour-tokens ()
  (loop for (name light dark)
          in '((:bg #xffffff #x111114)
               (:surface #xf7f7f8 #x18181c)
               (:raised #xffffff #x1f1f24)
               (:hover #xefeff1 #x26262c)
               (:fg #x18181b #xededf0)
               (:muted #x6b6b76 #x9c9ca8)
               (:line #xe3e3e7 #x2a2a31)
               (:line-strong #xcfcfd6 #x3a3a43)
               (:stripe #xf7f7f8 #x18181c)
               (:accent #x3d63dd #x8aa4ff)
               (:accent-fg #xffffff #x0d1020)
               (:accent-soft #xe8edfc #x1d2440)
               (:ok #x1f7a45 #x4cc27a)
               (:warn #x96650a #xe0a83a)
               (:error #xc9303a #xf2696f)
               (:info #x3d63dd #x8aa4ff))
        collect (make-theme-token name :color (%rgb light) (%rgb dark))))

(defun %default-shade-tokens ()
  (list (make-theme-token :shade :color (%rgb #x18181b 32/100) (%rgb #x000000 55/100))
        (make-theme-token :shadow :shadow
                          (list (make-theme-shadow 0 12 32 (%rgb #x18181b 16/100))
                                (make-theme-shadow 0 2 6 (%rgb #x18181b 8/100)))
                          (list (make-theme-shadow 0 16 40 (%rgb #x000000 50/100))
                                (make-theme-shadow 0 2 8 (%rgb #x000000 40/100))))))

(defun %default-measure-tokens ()
  "The tokens that have one value for both schemes."
  (loop for (name kind value)
          in '((:radius :length 8)
               (:radius-s :length 6)
               (:control :length 28)
               (:gap :length 12)
               (:font :font-family
                ("system-ui" "-apple-system" "Segoe UI" "Roboto" "Helvetica Neue" "sans-serif"))
               (:font-mono :font-family
                ("ui-monospace" "SF Mono" "Menlo" "Consolas" "Liberation Mono" "monospace"))
               ;; 0.11.0: what was a literal inside a rule
               (:text :length 13)
               (:text-s :length 12)
               (:text-xs :length 11)
               (:leading :number 15/10)
               (:h1 :length 17)
               (:h2 :length 15)
               (:h3 :length 13)
               (:h4 :length 12)
               (:weight :weight 400)
               (:weight-medium :weight 500)
               (:weight-bold :weight 600)
               (:tracking :em -1/100)
               (:tracking-header :em 4/100)
               (:tracking-caption :em 6/100)
               (:pad-button :insets (3 12 3 12))
               (:pad-field :insets (3 9 3 9))
               (:pad-cell :insets (6 12 6 12))
               (:pad-card :insets (12 14 14 14))
               (:radius-xs :length 4)
               (:radius-l :length 12)
               (:focus-width :length 2)
               (:focus-offset :length 1)
               (:focus-ring :length 3)
               (:disabled-opacity :number 45/100)
               (:primary-hover :number 108/100)
               (:transition :duration 12/100)
               (:check :length 15)
               (:badge :length 18)
               (:gap-s :length 6)
               (:gap-l :length 24))
        collect (make-theme-token name kind value)))

(defun %default-part-tokens ()
  "0.14.0 (#52): the measures of single parts, one value for both schemes. A name
stands for one meaning: two tokens may hold the same number."
  (loop for (name kind value)
          in '((:line-width :length 1)     ; every hairline: a :BORDER that says no width
               (:leading-heading :number 13/10)
               (:leading-code :number 155/100)
               (:tab :length 30)
               (:tab-line :length 2)       ; under a tab, the selected one's in the accent
               (:bar :length 6)            ; progress, meter and the track of a range
               (:sort-arrow :length 8)
               (:radius-badge :length 9)
               (:header-offset :length 2)  ; a header button's outline: offset, so corner radius
               (:placeholder-opacity :number 8/10)
               (:arrow :length 5)          ; a select's arrow: two triangles of this size
               (:arrow-inset :length 10)   ; from the field's right edge to the arrow
               (:arrow-room :length 28)    ; the right padding that keeps text off the arrow
               (:indent :length 14)        ; one level of a tree
               (:divider :length 3)        ; between panes that can be resized
               (:icon :em 125/100)
               (:none :length 0)
               (:gap-xs :length 4)
               (:gap-m :length 8)
               (:gap-card :length 10)      ; between what a frame groups: card, fieldset
               (:gap-pair :length 16)      ; between the keys and the values of a list
               (:gap-tab :length 2)        ; along a strip: tabs, titles of a menu bar
               (:gap-menu :length 1)
               (:gap-details :length 12)   ; under the content of an open one
               (:pad-none :insets (0 0 0 0))
               (:pad-page :insets (20 20 20 20))
               (:pad-badge :insets (0 7 0 7))
               (:pad-code :insets (1 5 1 5))
               (:pad-pre :insets (10 12 10 12))
               (:pad-pane :insets (10 12 10 12))
               (:pad-fieldset :insets (10 14 14 14))
               (:pad-legend :insets (0 6 0 6))
               (:pad-caption :insets (0 2 6 2))
               (:pad-details :insets (0 14 0 14))
               (:pad-summary :insets (8 0 8 0))
               (:pad-tree-summary :insets (2 0 2 0))
               (:pad-tab :insets (4 10 4 10))
               (:pad-tabpanel :insets (12 0 12 0))
               (:pad-pager :insets (4 0 4 0))
               (:pad-menubar :insets (2 2 2 2))
               (:pad-menu :insets (4 4 4 4))
               (:pad-toolbar :insets (4 4 4 4))
               (:pad-tree-item :insets (2 6 2 6))
               (:pad-area :insets (6 9 6 9)) ; a field of several lines
               (:pad-dialog :insets (16 16 16 16))
               ;; Shapes a browser draws itself. No rule of canvas.css uses these.
               (:radius-check :length 3)
               (:check-dot :length 7)      ; the diameter of a radio button's dot
               (:check-stroke :length 2)   ; the line of a checkbox's tick
               (:thumb :length 14)         ; the diameter of a range's thumb
               (:radius-full :length 999)) ; clamp it to half the shorter side
        collect (make-theme-token name kind value)))

(defun %style-facts (groups)
  "Facts from GROUPS (COMPONENT VARIANT STATE {PROPERTY TOKEN}*), in order."
  (loop for (component variant state . plist) in groups
        append (loop for (property token) on plist by #'cddr
                     collect (list component variant state property token))))

(defun %default-part-facts ()
  "0.14.0 (#52): what the facts of 0.11.0 left out, component by component."
  (%style-facts
   '((:button :base :normal :gap :gap-s)
     (:field :base :normal :placeholder :muted :placeholder-opacity :placeholder-opacity
      :selection :accent-soft)
     (:field :select :normal :arrow :muted :arrow-size :arrow :arrow-inset :arrow-inset
      :arrow-room :arrow-room)
     (:field :multi-line :normal :padding :pad-area :leading :leading)
     (:checkbox :base :normal :background :raised :border :line-strong :radius :radius-check)
     (:checkbox :base :selected :background :accent :border :accent :mark :accent-fg
      :mark-width :check-stroke)
     (:table-header :base :hover :text :fg)
     (:table-header :base :selected :text :fg :arrow-size :sort-arrow)
     (:table-header :base :focused :outline :accent :outline-width :focus-width
      :outline-offset :header-offset :radius :header-offset)
     (:table-cell :empty :normal :text :muted)
     (:tab :base :normal :height :tab :padding :pad-tab :border-width :tab-line
      :font-size :text :weight :weight-medium)
     (:tab :base :focused :outline :accent :outline-width :focus-width :outline-offset :focus-offset)
     (:tree-item :base :normal :padding :pad-tree-item :text :fg :weight :weight)
     (:tree-item :base :focused :outline :accent :outline-width :focus-width
      :outline-offset :focus-offset)
     (:card :base :normal :gap :gap-card)
     (:badge :base :normal :padding :pad-badge :radius :radius-badge)
     (:dialog :base :normal :padding :pad-dialog :gap :gap-m :title :fg :message :muted
      :message-gap :gap-s)
     (:toolbar-button :base :normal :height :control :padding :pad-button :radius :radius-s
      :font-size :text :weight :weight-medium :gap :gap-s)
     ;; the pointer that presses it is over it: in the sheet the hover rule wins
     (:toolbar-button :base :pressed :background :hover)
     (:toolbar-button :base :focused :outline :accent :outline-width :focus-width
      :outline-offset :focus-offset)
     (:toolbar-button :base :disabled :opacity :disabled-opacity)
     (:link :base :focused :outline :accent :outline-width :focus-width :outline-offset :focus-offset)
     ;; the page, and text
     (:page :base :normal :background :bg :text :fg :padding :pad-page :gap :gap :font :font
      :font-size :text :leading :leading :weight :weight :selection :accent-soft)
     (:heading :base :normal :text :fg :weight :weight-bold :tracking :tracking
      :leading :leading-heading)
     (:heading :h1 :normal :font-size :h1)
     (:heading :h2 :normal :font-size :h2)
     (:heading :h3 :normal :font-size :h3)
     (:heading :h4 :normal :font-size :h4 :text :muted)
     (:text :base :normal :text :fg :font-size :text :leading :leading)
     (:text :muted :normal :text :muted)
     (:text :small :normal :font-size :text-s)
     (:label :base :normal :text :muted :font-size :text-s :weight :weight-medium :gap :gap-xs)
     (:label :check :normal :text :fg :font-size :text :weight :weight :gap :gap-m)
     (:hint :base :normal :text :muted :font-size :text-s :weight :weight)
     (:hint :error :normal :text :error)
     ;; shapes a browser draws
     (:radio :base :normal :accent :accent :size :check :background :raised :border :line-strong
      :radius :radius-full)
     (:radio :base :selected :border :accent :mark :accent :mark-size :check-dot)
     (:radio :base :focused :outline :accent :outline-width :focus-width :outline-offset :focus-offset)
     (:radio :base :disabled :opacity :disabled-opacity)
     (:slider :base :normal :accent :accent :track :line :thumb :accent :size :thumb :height :bar
      :radius :radius-full)
     (:slider :base :focused :ring :accent-soft :ring-width :focus-ring)
     (:slider :base :disabled :opacity :disabled-opacity)
     (:progress :base :normal :accent :accent :track :line :height :bar :radius :radius-full)
     (:meter :base :normal :accent :accent :track :line :height :bar :radius :radius-full)
     ;; tables and tabs
     (:table :base :normal :border :line :radius :radius)
     (:table-caption :base :normal :text :muted :font-size :text-xs :weight :weight-bold
      :tracking :tracking-caption :padding :pad-caption)
     (:pager :base :normal :text :muted :gap :gap-m :padding :pad-pager)
     (:tab-strip :base :normal :border :line :gap :gap-tab)
     (:tab-panel :base :normal :padding :pad-tabpanel)
     ;; what frames, groups and divides
     (:separator :base :normal :border :line :margin :gap)
     (:separator :menu :normal :margin :gap-xs)
     (:code :base :normal :background :surface :border :line :radius :radius-xs :padding :pad-code
      :font :font-mono :font-size :text-s)
     (:code :block :normal :radius :radius :padding :pad-pre :leading :leading-code)
     (:fieldset :base :normal :border :line :radius :radius :padding :pad-fieldset :gap :gap-card)
     (:legend :base :normal :text :muted :font-size :text-s :weight :weight-bold :padding :pad-legend)
     (:details :base :normal :border :line :radius :radius :padding :pad-details :gap :gap-details)
     (:details :tree :normal :border-width :none :radius :none :padding :pad-none :gap :none)
     (:summary :base :normal :text :fg :padding :pad-summary :weight :weight-medium)
     (:summary :base :hover :text :accent)
     (:summary :base :focused :outline :accent :outline-width :focus-width
      :outline-offset :focus-offset)
     (:summary :tree :normal :padding :pad-tree-summary :weight :weight)
     (:summary :tree :selected :text :accent)
     (:split :base :normal :border :line :radius :radius)
     (:pane :base :normal :padding :pad-pane)
     (:divider :base :normal :border :line :border-width :line-width)
     (:divider :resizable :normal :border-width :divider)
     ;; bars, menus, lists
     (:toolbar :base :normal :background :surface :border :line :radius :radius
      :padding :pad-toolbar :gap :gap-xs)
     (:status :base :normal :text :muted :font-size :text-s)
     (:menu-bar :base :normal :border :line :padding :pad-menubar :gap :gap-tab)
     (:menu :base :normal :background :raised :border :line :radius :radius :shadow :shadow
      :padding :pad-menu :gap :gap-menu)
     (:menu-item :base :normal :text :fg :radius :radius-s :height :control :padding :pad-button
      :font-size :text :weight :weight :gap :gap-s)
     (:menu-item :base :hover :background :hover)
     (:menu-item :base :pressed :background :line)
     (:menu-item :base :focused :outline :accent :outline-width :focus-width
      :outline-offset :focus-offset)
     (:menu-item :base :disabled :opacity :disabled-opacity)
     (:pair-list :base :normal :gap :gap-xs :column-gap :gap-pair)
     (:pair-key :base :normal :text :muted)
     (:card-header :base :normal :gap :gap-m)
     (:card-footer :base :normal :text :muted :font-size :text-s)
     (:figure-caption :base :normal :text :muted :font-size :text-s :gap :gap-xs)
     (:tree :base :normal :indent :indent)
     (:icon :base :normal :size :icon)
     (:alert :base :normal :background :raised :border :line-strong :text :fg :radius :radius-l
      :shadow :shadow :shade :shade :padding :pad-dialog :gap :gap-m :title :fg :message :muted
      :message-gap :gap-s)
     (:alert :error :normal :title :error)
     (:alert :warning :normal :title :warn))))

(defparameter *default-theme*
  (make-theme
   :name :default
   :tokens (append (%default-colour-tokens) (%default-shade-tokens)
                   (%default-measure-tokens) (%default-part-tokens))
   :states '(:normal :read-only :hover :pressed :selected :focused :invalid :disabled)
   :masks '((:disabled :hover) (:disabled :pressed) (:disabled :focused))
   :styles (append
            '((:button :base :normal :background :raised)
              (:button :base :normal :border :line-strong)
              (:button :base :normal :text :fg)
              (:button :base :normal :radius :radius-s)
              (:button :base :normal :height :control)
              (:button :base :normal :padding :pad-button)
              (:button :base :normal :font-size :text)
              (:button :base :normal :weight :weight-medium)
              (:button :base :hover :background :hover)
              (:button :base :pressed :background :line)
              (:button :base :focused :outline :accent)
              (:button :base :focused :outline-width :focus-width)
              (:button :base :focused :outline-offset :focus-offset)
              (:button :base :disabled :opacity :disabled-opacity)
              (:button :primary :normal :background :accent)
              (:button :primary :normal :border :accent)
              (:button :primary :normal :text :accent-fg)
              (:button :primary :hover :brightness :primary-hover)
              (:field :base :normal :background :raised)
              (:field :base :normal :border :line-strong)
              (:field :base :normal :text :fg)
              (:field :base :normal :radius :radius-s)
              (:field :base :normal :height :control)
              (:field :base :normal :padding :pad-field)
              (:field :base :normal :font-size :text)
              (:field :base :normal :weight :weight)
              (:field :base :read-only :background :surface)
              (:field :base :read-only :text :muted)
              (:field :base :hover :border :muted)
              (:field :base :focused :border :accent)
              (:field :base :focused :ring :accent-soft)
              (:field :base :focused :ring-width :focus-ring)
              (:field :base :invalid :border :error)
              (:field :base :disabled :opacity :disabled-opacity)
              (:checkbox :base :normal :accent :accent)
              (:checkbox :base :normal :size :check)
              (:checkbox :base :focused :outline :accent)
              (:checkbox :base :focused :outline-width :focus-width)
              (:checkbox :base :focused :outline-offset :focus-offset)
              (:checkbox :base :disabled :opacity :disabled-opacity)
              (:table-header :base :normal :background :surface)
              (:table-header :base :normal :text :muted)
              (:table-header :base :normal :border :line)
              (:table-header :base :normal :padding :pad-cell)
              (:table-header :base :normal :font-size :text-xs)
              (:table-header :base :normal :weight :weight-bold)
              (:table-header :base :normal :tracking :tracking-header)
              (:table-cell :base :normal :border :line)
              (:table-cell :base :normal :padding :pad-cell)
              (:table-row :base :hover :background :surface)
              (:table-row :base :selected :background :accent-soft)
              (:table-row :base :focused :background :accent-soft)
              (:tab :base :normal :text :muted)
              (:tab :base :normal :radius :radius-s)
              (:tab :base :hover :text :fg)
              (:tab :base :hover :background :surface)
              (:tab :base :selected :text :fg)
              (:tab :base :selected :border :accent)
              (:tab :base :selected :weight :weight-bold)
              (:tree-item :base :normal :radius :radius-xs)
              (:tree-item :base :selected :text :accent)
              (:tree-item :base :selected :weight :weight-bold)
              (:card :base :normal :background :surface)
              (:card :base :normal :border :line)
              (:card :base :normal :radius :radius)
              (:card :base :normal :padding :pad-card)
              (:badge :base :normal :background :surface)
              (:badge :base :normal :border :line)
              (:badge :base :normal :text :muted)
              (:badge :base :normal :height :badge)
              (:badge :base :normal :font-size :text-xs)
              (:badge :base :normal :weight :weight-bold)
              (:badge :info :normal :text :info)
              (:badge :info :normal :border :info)
              (:badge :ok :normal :text :ok)
              (:badge :ok :normal :border :ok)
              (:badge :warn :normal :text :warn)
              (:badge :warn :normal :border :warn)
              (:badge :error :normal :text :error)
              (:badge :error :normal :border :error)
              (:dialog :base :normal :background :raised)
              (:dialog :base :normal :border :line-strong)
              (:dialog :base :normal :text :fg)
              (:dialog :base :normal :radius :radius-l)
              (:dialog :base :normal :shadow :shadow)
              (:dialog :base :normal :shade :shade)
              (:toolbar-button :base :normal :text :fg)
              (:toolbar-button :base :hover :background :hover)
              (:link :base :normal :text :accent))
            (%default-part-facts)))
  "The theme of assets/canvas.css, named :DEFAULT. Binding it changes no page: bind
*CANVAS-THEME*, for example to a DERIVE-THEME of this one.")
