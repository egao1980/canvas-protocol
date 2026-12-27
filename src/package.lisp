(defpackage #:canvas-protocol
  (:use #:cl)
  ;; 0.22.0 (cl-stack#1391): the theme as data is theme-protocol's; the same symbols
  (:import-from #:theme-protocol
                #:canvas-error #:canvas-error-message
                #:canvas-theme-error #:canvas-unknown-token #:canvas-unknown-token-name
                #:theme #:make-theme #:derive-theme #:*default-theme*
                #:theme-name #:theme-tokens #:theme-states #:theme-masks #:theme-styles #:theme-components
                #:find-theme-token #:theme-value #:theme-css-value #:theme-annotation
                #:theme-token #:make-theme-token #:theme-token-name #:theme-token-kind
                #:theme-token-light #:theme-token-dark #:theme-token-css-name
                #:theme-color #:make-theme-color #:parse-theme-color
                #:theme-color-red #:theme-color-green #:theme-color-blue #:theme-color-alpha
                #:theme-color-hex
                #:theme-shadow #:make-theme-shadow
                #:theme-shadow-x #:theme-shadow-y #:theme-shadow-blur #:theme-shadow-color
                #:component-style #:theme-style-program #:theme-style-assumptions
                #:theme-document #:theme-json #:parse-theme-json)
  (:nicknames #:stack-canvas #:canvas)
  (:export
   ;; conditions + restarts
   #:canvas-error #:canvas-error-message
   #:canvas-no-resolver
   #:canvas-csp-error #:csp-error-violations
   #:canvas-coercion-error #:coercion-error-field #:coercion-error-value
   #:coercion-error-expected #:coercion-error-detail #:coercion-error-text
   #:canvas-asset-not-found #:asset-error-name
   #:canvas-asset-checksum-mismatch #:asset-error-expected #:asset-error-actual
   #:unsafe-svg #:canvas-upload-too-large #:upload-error-size
   #:invalid-chart #:invalid-chart-field #:invalid-chart-reason
   #:chart-backend-missing #:chart-backend-missing-chart
   #:use-default #:strip-violations #:use-placeholder
   ;; trees
   #:render #:to-html #:el
   #:component #:component-id #:component-attrs
   ;; layout
   #:stack #:grid #:card #:details #:fieldset #:tabs
   #:code-block #:kv-list #:badge #:live-region
   ;; tables
   #:column #:table-column #:column-header #:column-accessor #:column-name
   #:column-sortable-p #:column-format #:column-align
   #:table #:sort-rows #:page-rows #:parse-sort #:value<
   ;; forms
   #:form #:input-component
   #:text-input #:number-input #:date-input #:checkbox #:select-input
   #:textarea #:submit-button
   #:coerce-param #:coerce-form #:find-field-error #:error-fragment
   #:+coercion-types+
   ;; uploads (0.2.0)
   #:file-input
   #:uploaded-file #:uploaded-file-p #:make-uploaded-file #:uploaded-file-filename
   #:uploaded-file-media-type #:uploaded-file-size #:uploaded-file-octets #:uploaded-file-path
   ;; urls + htmx
   #:*canvas-resolver* #:canvas-resolver #:resolve-canvas-url #:resolve-asset-url
   #:path-resolver #:make-path-resolver #:path-resolver-prefix #:path-resolver-asset-prefix
   #:freeze-resolver #:make-freeze-resolver
   #:canvas-link #:canvas-link-p #:canvas-link-function #:canvas-link-params
   #:canvas-url #:link-url
   #:hx-get #:hx-post #:hx-swap-value #:+htmx-swap-styles+
   ;; hx coverage (0.2.0)
   #:hx-sync-value #:+htmx-sync-strategies+ #:hx-swap-oob
   #:key-chord #:+canvas-key-names+ #:+canvas-key-event+
   #:htmx-response-headers
   ;; sse
   #:sse-connect #:sse-swap #:sse-close #:fragment-event
   ;; page, csp, freeze
   #:page #:+htmx-config+ #:csp-violations #:neutralize #:freeze
   #:+canvas-csp+
   #:*csp-inline-policy*
   ;; engine SVG (0.2.0)
   #:svg-fragment #:+svg-namespace+ #:+xlink-namespace+ #:+svg-elements+
   #:+svg-attributes+ #:+svg-dropped-elements+ #:+svg-dropped-attributes+
   ;; the allowlist and accept matching as policies (0.5.0)
   #:*svg-element-policy* #:*svg-attribute-policy* #:unsafe-svg-decisions
   #:accept-policy #:accept-decision
   ;; assets
   #:+htmx-version+ #:+htmx-sse-version+
   #:asset-names #:asset-bytes #:asset-content-type #:asset-sha256
   #:asset-info #:asset-license
   ;; app assets (0.3.0)
   #:register-asset #:define-asset #:remove-asset #:asset-name-p #:asset-octets
   #:*canvas-theme* #:theme-stylesheet #:canvas-stylesheet
   ;; charts
   #:chart #:chart-p #:make-chart #:chart-kind #:chart-series #:chart-x-axis
   #:chart-y-axis #:chart-title #:chart-description #:chart-legend
   #:chart-width #:chart-height #:chart-bins
   #:series #:make-series #:series-name #:series-points #:series-color #:series-labels
   #:series-mark #:series-markers #:series-effective-mark #:series-markers-p
   #:+series-marks+ #:*auto-markers-limit*
   #:axis #:make-axis #:axis-label #:axis-scale #:axis-min #:axis-max
   #:axis-ticks #:axis-format
   #:validate-chart #:chart-backend #:*chart-backend* #:render-chart #:chart-node
   #:*chart-palette* #:+chart-kinds+ #:+axis-scales+
   ;; theme.lisp
   #:*chart-palette-dark* #:chart-stylesheet #:chart-css
   ;; component validation and slot readers (0.4.0, export only)
   #:validate-component #:component-missing-options #:validate-column
   #:container-component #:component-children
   #:layout-gap #:stack-direction #:grid-columns
   #:card-title #:card-footer
   #:details-summary #:details-open-p
   #:fieldset-legend
   #:tabs-tabs #:tabs-active #:tabs-link #:tabs-content
   #:code-block-text #:code-block-language
   #:kv-list-pairs
   #:badge-text #:badge-status
   #:live-region-link #:live-region-event #:live-region-content #:live-region-swap
   #:table-rows #:table-columns #:table-link #:table-sort #:table-page
   #:table-page-size #:table-caption #:table-empty
   #:form-link #:form-target #:form-swap
   #:input-name #:input-label #:input-value #:input-required-p #:input-error
   #:input-placeholder #:input-min #:input-max #:input-step #:input-checked-p
   #:input-options #:input-rows #:input-accept #:input-multiple-p
   #:submit-label #:submit-name #:submit-value #:*canvas-csp* #:app-asset-names #:with-app-assets
   ;; 0.9.0 (UN): the wider vocabulary
   #:heading
   #:heading-text
   #:heading-level
   #:separator
   #:separator-orientation
   #:progress
   #:progress-value
   #:progress-max
   #:progress-label
   #:image
   #:image-source
   #:image-alt
   #:image-width
   #:image-height
   #:icon
   #:icon-name
   #:icon-label
   #:link
   #:link-label
   #:link-target
   #:item-list
   #:item-list-items
   #:item-list-ordered-p
   #:toolbar
   #:toolbar-label
   #:toolbar-orientation
   #:status-bar
   #:scroll
   #:scroll-direction
   #:scroll-label
   #:split
   #:split-direction
   #:split-position
   #:slider
   #:switch
   #:radio-group
   #:listbox
   #:combobox
   #:input-size
   #:input-read-only-p
   #:input-description
   #:radio-group-legend
   #:tree
   #:tree-label
   #:tree-multiple-p
   #:tree-item
   #:tree-item-label
   #:tree-item-open-p
   #:tree-item-selected-p
   #:field-error
   #:key-chord-p
   #:parse-sort-string
   #:cell-text
   #:canvas-theme-error
   #:canvas-unknown-token
   #:canvas-unknown-token-name
   #:theme
   #:make-theme
   #:derive-theme
   #:*default-theme*
   #:theme-name
   #:theme-tokens
   #:theme-states
   #:theme-masks
   #:theme-styles
   #:theme-components
   #:find-theme-token
   #:theme-value
   #:theme-css-value
   #:theme-token
   #:make-theme-token
   #:theme-token-name
   #:theme-token-kind
   #:theme-token-light
   #:theme-token-dark
   #:theme-token-css-name
   #:theme-color
   #:make-theme-color
   #:parse-theme-color
   #:theme-color-red
   #:theme-color-green
   #:theme-color-blue
   #:theme-color-alpha
   #:theme-color-hex
   #:theme-shadow
   #:make-theme-shadow
   #:theme-shadow-x
   #:theme-shadow-y
   #:theme-shadow-blur
   #:theme-shadow-color
   #:theme-token-stylesheet
   #:theme-token-css
   #:component-style
   #:theme-style-program
   #:theme-style-assumptions
   #:theme-document
   #:theme-json
   #:parse-theme-json
   ;; Draw lists (0.12.0, #40): colours, paints, text styles, paths
   #:make-draw-color
   #:ensure-draw-color
   #:make-fill-paint
   #:make-stroke-paint
   #:make-linear-gradient
   #:make-radial-gradient
   #:ensure-paint
   #:make-text-style
   #:validate-text-style
   #:path-move
   #:path-line
   #:path-quad
   #:path-cubic
   #:path-arc
   #:path-close
   ;; ... operations and lists
   #:draw-rect
   #:draw-rounded-rect
   #:draw-oval
   #:draw-line
   #:draw-path
   #:draw-text
   #:draw-image
   #:draw-save
   #:draw-restore
   #:draw-translate
   #:draw-scale
   #:draw-rotate
   #:draw-transform
   #:draw-clip-rect
   #:draw-clip-rounded-rect
   #:draw-clip-path
   #:draw-layer
   #:draw-shadow
   #:make-draw-list
   #:validate-draw-list
   #:invalid-draw-list
   #:invalid-draw-list-index
   #:invalid-draw-list-operation
   #:invalid-draw-list-reason
   #:draw-operation-bounds
   #:draw-operation-placeholder
   #:draw-operation-features
   ;; ... text measurement
   #:text-measurer
   #:measurer-capabilities
   #:measurer-supports-p
   #:layout-text
   #:text-layout
   #:text-layout-string
   #:text-layout-style
   #:text-layout-wrap-width
   #:text-layout-measurer
   #:text-layout-width
   #:text-layout-height
   #:text-layout-baseline
   #:text-layout-lines
   #:text-index-box
   #:text-index-at
   #:text-word-range
   #:release-text-layout
   #:with-text-layout
   #:text-measurement-unsupported
   #:text-measurement-unsupported-capability
   #:text-measurement-unsupported-measurer
   #:fixed-measurer
   #:make-fixed-measurer
   #:fixed-measurer-advance
   #:fixed-measurer-line-height
   #:fixed-measurer-ascent
   #:string-index-utf-16-offset
   #:utf-16-offset-string-index
   ;; ... renderers
   #:draw-renderer
   #:render-draw-list
   #:renderer-measurer
   #:renderer-unsupported-features
   #:renderer-operation-unsupported-feature
   #:resolve-draw-list
   #:render-unsupported
   #:unsupported-draw-operation
   #:unsupported-draw-operation-operation
   #:unsupported-draw-operation-index
   #:unsupported-draw-operation-renderer
   #:unsupported-draw-operation-feature
   #:skip-operation
   #:recording-renderer
   #:make-recording-renderer
   #:recording-renderer-calls
   #:recording-renderer-operations
   #:reset-recording-renderer
   ;; ... conformance
   #:draw-conformance-cases
   #:run-draw-conformance
   #:judge-draw-probe
   #:draw-probe-facts
   #:draw-judge-program
   #:measurer-conformance-samples
   #:run-measurer-conformance
   ;; ... charts and ticks
   #:chart-draw-list
   #:chart-draw-parts
   ;; 0.16.0 (#22)
   #:chart-color-axis
   #:*chart-sequential-palette*
   #:chart-categories
   #:chart-stacks
   #:box-summary
   #:chart-color-scale
   #:chart-grid
   #:make-chart-grid
   #:chart-grid-p
   #:chart-grid-charts
   #:chart-grid-columns
   #:chart-grid-title
   #:chart-grid-draw-list
   #:nice-ticks
   #:log-ticks
   #:time-ticks
   #:format-number
   #:format-tick
   #:format-log-tick
   #:format-time-tick
   #:format-time
   #:resolve-key-chord
   #:key-sequence
   #:key-sequence-p
   #:key-sequence-string
   #:key-event-chord
   #:key-chord-vectors-pathname
   #:input-secret-p
   #:input-autocomplete
   #:chart-orientation
   #:chart-value-labels
   #:chart-value-lines
   #:chart-value-axis
   #:chart-bar-labels
   #:chart-backend-capabilities
   #:draw-list-bounds
   #:*drawing-backend*
   #:drawing-backend
   #:render-drawing
   #:drawing-node
   #:drawing-backend-missing
   #:drawing-backend-missing-draw-list))

(in-package #:canvas-protocol)
