# canvas-protocol

Live HTML canvases for [cl-stack](https://github.com/egao1980/cl-stack) (H4h). A canvas is a **plain CL function** in a session image: keyword arguments (request strings) in, an [html-protocol](https://github.com/egao1980/html-protocol) tree out. htmx attributes point at other canvas functions; SSE (htmx SSE extension) pushes fragments; `freeze` writes one self-contained static `.html`.

| Piece | |
|-------|--|
| Components | stack / grid / card / details / fieldset / tabs / code-block / kv-list / badge / live-region, tables (sort + paging over hx), inputs + forms with `coerce-param` (conditions + restarts) |
| htmx | `hx-get` / `hx-post` plists, `canvas-link` / `canvas-url` through a resolver GF, `htmx-response-headers` as data, `sse-connect` / `sse-swap` / `fragment-event` |
| Output | classless semantic HTML (closed `data-*` vocabulary), CSP-ready for `script-src 'self'; style-src 'self'` (no inline scripts, no `on*`, no `style=`, no `<style>`), `csp-violations` scan |
| Assets | vendored **htmx 2.0.11** + **htmx-ext-sse 2.2.4** (0BSD, checksums in `assets/SHA256SUMS`), the default classless stylesheet `canvas.css` (`:engels` with `canvas-protocol/engels`) |
| Default theme (0.9.1) | `canvas.css` is dense and flat, light and dark by `prefers-color-scheme`. Every colour, radius and size is a custom property of `:root`, so a page overrides the look there: `--bg` `--surface` `--raised` `--hover` `--fg` `--muted` `--line` `--line-strong` `--stripe` `--accent` `--accent-fg` `--accent-soft` `--ok` `--warn` `--error` `--info` `--shade` `--shadow` `--radius` `--radius-s` `--control` `--gap` `--font` `--font-mono`. A `dialog`, `role="dialog"` or `role="alertdialog"` element is shown centred over a shaded page. No external resources. The HTML of every component is unchanged |
| Charts | backend-neutral chart model + `render-chart` GF (SVG backend: [canvas-backend-svg](https://github.com/egao1980/canvas-backend-svg)). Marks are `currentColor` with `data-series="1".."8"`; `chart-stylesheet` / `chart-css` (built with css-protocol) map them to Okabe–Ito `--chart-1..8`, light and dark, and the placeholder theme ends with `(chart-css)` |
| SVG names | camelCase SVG names (`viewBox`, `preserveAspectRatio`, `linearGradient`, ...) keep their case through `el`, `render`, `neutralize` and `freeze` (html-protocol 0.1.2 `canonical-*-name`) |
| Keys (0.2.0) | `hx-get` / `hx-post` `:keys '("ArrowUp" "Ctrl+z")` bind key chords without eval: `data-canvas-keys` + `hx-trigger="canvas:key"`, served by the same-origin `canvas-keys.js` (`(page body :keys t)`), the chord sent as parameter `key`. `[filter]` triggers stay refused (they need `unsafe-eval`); `:sync` / `hx-sync-value` queue keystrokes in order; `hx-swap-oob` updates several panels from one response |
| Engine SVG (0.2.0) | `svg-fragment` parses third-party SVG text with xml-protocol (no external entities, nothing fetched) into an html-protocol tree through an allowlist: ids, camelCase names, `<use href="#…">` kept; scripts, `on*`, `foreignObject`, external `href`, non-fragment `url(`, htmx attributes signal `unsafe-svg` (restart `strip-violations`); `<style>` is dropped |
| Uploads (0.2.0) | `file-input` (`accept`, `multiple`), forms with a file input get `enctype="multipart/form-data"`, `(coerce-param part :file :max-size n :accept "image/*")` -> `uploaded-file` (filename, media type, size, octets or path) with `canvas-upload-too-large` and the usual `use-value` / `use-default` restarts |
| App assets (0.3.0) | `(define-asset "vendor/kit/kit.wasm" :system "my-app" :file "vendor/kit/kit.wasm" :sha256 "…" :license "Apache-2.0" :license-file "vendor/kit/LICENSE")` (or `register-asset`): an app's own scripts and vendored files, read at load, SHA-256 checked at load (`canvas-asset-checksum-mismatch`), content type from the extension (`.wasm` → `application/wasm`), seen by `asset-names` / `asset-bytes` / `asset-octets` (no copy, for multi-MB files) / `asset-info` / `asset-license` / `resolve-asset-url`. `(page body :scripts '("app/main.js" ("vendor/kit/kit.mjs" :module t)))` adds same-origin `<script src>` tags after the built-ins; `(freeze fn :scripts …)` keeps them as relative `src` (opt-in; frozen pages run no script otherwise). A WASM toolkit also needs `'wasm-unsafe-eval'` in the server's `script-src` |
| Readers (0.4.0) | export only: `validate-component`, `validate-column`, `container-component` / `component-children` and every component slot reader (`card-title`, `details-summary`, `stack-direction`, `layout-gap`, `tabs-active`, `table-rows`, `input-name`, `input-value`, `input-checked-p`, `submit-label`, …), so other protocols (ui-protocol) read props and validate subclasses without `::`. No behaviour change |
| Policies (0.5.0) | the SVG allowlist (`*svg-element-policy*`, `*svg-attribute-policy*`) and upload `accept` matching (`accept-policy`, `accept-decision`) are policy-protocol policies. `unsafe-svg-decisions` gives each violation's decision; `stack-policy:policy-proof-text` says why it was stripped. Same verdicts as 0.4.0 (#10) |
| Series marks (0.6.0) | `(make-series name points :mark m :markers k)`. `:mark` is `:line`, `:scatter`, `:step`, `:area` or NIL (the chart kind's mark), so a scatter can carry a fit `:line` and a `:histogram` chart can carry a density `:line` overlay (binned series keep mark NIL). Bars stay chart-level: a `:bar` chart takes no series mark. `:markers` is `t`, `nil` or `:auto` (default): point markers on `:line` / `:step` / `:area`, `:auto` = on up to `*auto-markers-limit*` (100) points. `series-effective-mark`, `series-markers-p` resolve both for backends. Bad values: `type-error` from `make-series`, `invalid-chart :series` from `validate-chart` (#24) |
| style-src (0.7.0) | `csp-violations` reports `<style>` elements as `:inline-style-element` (style-src 'self' blocks them; `strip-violations` removes them). `(csp-violations tree :policy "style-src 'nonce-n1'")` and `(page body :csp …)` judge both style kinds against the server's CSP header as CSP Level 3 does: style-src-elem / style-src-attr / style-src / default-src fallback, nonces, sha256/384/512 hashes (base64url, no padding), `'unsafe-hashes'`, `'unsafe-inline'` ignored next to a nonce or hash, comma-separated policies. 31 of 31 cases agree with headless Chrome (`tests/fixtures/csp-style`). Default `+canvas-csp+`; the decision is `*csp-inline-policy*` (policy-protocol). Script kinds follow the policy from 0.15.0. `:stylesheet :inline` writes a head `<style>`: the server's policy must allow it (#8) |
| `el` and `<style>` (0.8.0) | `(el :style nil "p{}")` signals `canvas-csp-error` (`:inline-style-element`) at construction, as `(el :p '(:style "…"))` does. Bind `*canvas-csp*` to the server's CSP header text to emit a nonced or hashed `<style>`: `(let ((*canvas-csp* "style-src 'self' 'nonce-n1'")) (el :style '(:nonce "n1") "p{}"))`. `el`, component `:attrs`, `csp-violations` (default `:policy`) and `page` (default `:csp`) all read it, through `*csp-inline-policy*`; `el` refuses inline scripts under every policy (#30). `with-app-assets` / `app-asset-names`: an empty app asset scope and the registered names (#31) |
| Vocabulary (0.9.0) | leaves `heading` `separator` `progress` `image` `icon` `link` `item-list`; containers `toolbar` `status-bar` `scroll` `split`; `tree` / `tree-item` (`<details>`, no script); inputs `slider` `switch` `radio-group` (#19) `listbox` `combobox`. New `data-*`: `data-scroll` `data-split` `data-pane` `data-position` `data-icon`. The HTML of every 0.8.1 call is unchanged |
| Field states (0.9.0) | every input but `file-input` takes `:read-only` (`readonly`, or `aria-readonly` where HTML has none); every input takes `:description` (a `<small>` named by `aria-describedby`) and, as `:error`, `(field-error "age" "You must be 18 or older")`, a coercion error with the application's own message (#16). `(checkbox … :checked :mixed)` renders `aria-checked="mixed"` |
| Small helpers (0.9.0) | `(key-chord-p string)`: the canonical chord or NIL, never an error; the keys `+` and space are spelled `"Plus"` and `"Space"` (`"Ctrl+Plus"`), and a literal `"+"` or `" "` is not a chord. `(parse-sort-string "-name")` → `"name"`, T (#36). `(cell-text row column)`: the text `table` shows in that cell (#21) |
| Unicode chords (0.10.0) | one character above ASCII may be the key of a chord: `(key-chord "ctrl+É")` → `"Ctrl+é"`, `"Ctrl+ж"`, `"Alt+ç"`, `"£"`. A letter, number, punctuation mark or symbol with any combining marks, printed in NFC and lower case, as `canvas-keys.js` reports the key press. Spaces, controls, private use and a second character are refused; Shift goes only with a letter that has two cases. It is the logical key, so the chord exists only on a layout that has the character (a chord by position: #45). New dependency: `cl-stack-unicode` (#42) |
| Theme as data (0.11.0) | `*default-theme*` is the look of `canvas.css` as typed values, for a backend that draws its own widgets. `theme-value` / `theme-css-value` read a token (`:scheme :light` or `:dark`), `component-style` says which tokens a component takes in given states (decided by the Datalog program `theme-style-program`, which `logic-protocol:explain` can explain), `derive-theme` makes a theme of your own, served by binding `*canvas-theme*` to it, `theme-json` / `parse-theme-json` carry one to another process. The token rules of `canvas.css` are `(theme-token-css)`; the look is that of 0.10.0. The 54 tokens: `--bg` `--surface` `--raised` `--hover` `--fg` `--muted` `--line` `--line-strong` `--stripe` `--accent` `--accent-fg` `--accent-soft` `--ok` `--warn` `--error` `--info` `--shade` `--shadow` `--radius` `--radius-s` `--control` `--gap` `--font` `--font-mono` `--text` `--text-s` `--text-xs` `--leading` `--h1` `--h2` `--h3` `--h4` `--weight` `--weight-medium` `--weight-bold` `--tracking` `--tracking-header` `--tracking-caption` `--pad-button` `--pad-field` `--pad-cell` `--pad-card` `--radius-xs` `--radius-l` `--focus-width` `--focus-offset` `--focus-ring` `--disabled-opacity` `--primary-hover` `--transition` `--check` `--badge` `--gap-s` `--gap-l` (#49) |
| Draw lists (0.12.0) | a picture as plain lists, compared with `equal`, for a backend that draws pixels instead of HTML. `draw-rect` … `draw-shadow` build operations, `make-draw-list` a validated list (`invalid-draw-list` names the operation). A `text-measurer` lays text out (`layout-text`, `text-index-box`, `text-index-at`, `text-word-range`; all indices are Lisp string indices); `make-fixed-measurer` needs no font and is exact. A `draw-renderer` has a method on `render-draw-list`; what it cannot draw signals `unsupported-draw-operation` (restarts `skip-operation`, `use-placeholder`). `run-draw-conformance` judges a renderer's pixels on 41 pictures and `run-measurer-conformance` a measurer. `chart-draw-list` draws a chart; `nice-ticks` `log-ticks` `time-ticks` and `format-tick` … are its ticks and labels. New dependency: `datetime-protocol` (#40) |
| Text must be glyphs (0.13.0) | the two text cases of `run-draw-conformance` now fail a renderer that draws a box, a frame, a bar, a hatch or the wrong glyphs for its text. They probe where `.` `'` `L` `O O` and `hello` have ink and where they have none, in the boxes of the renderer's own measurer; a failed probe says which part in `:about` (`"L: nothing right of the stem"`). `:save` and `:restore` can no longer be declared unsupported, and `use-placeholder` for a text that the measurer cannot lay out draws nothing instead of signalling again (#55) |
| Theme facts for every component (0.14.0) | a backend that draws its own widgets takes every colour and measure from `*default-theme*`: 49 components, 324 facts, 104 tokens (see "The facts of a component" below). The 54 tokens and 89 facts of 0.11.0 are unchanged and come first; so is the look of `canvas.css`. The new tokens: `--line-width` `--leading-heading` `--leading-code` `--tab` `--tab-line` `--bar` `--sort-arrow` `--radius-badge` `--header-offset` `--placeholder-opacity` `--arrow` `--arrow-inset` `--arrow-room` `--indent` `--divider` `--icon` `--none` `--gap-xs` `--gap-m` `--gap-card` `--gap-pair` `--gap-tab` `--gap-menu` `--gap-details` `--pad-none` `--pad-page` `--pad-badge` `--pad-code` `--pad-pre` `--pad-pane` `--pad-fieldset` `--pad-legend` `--pad-caption` `--pad-details` `--pad-summary` `--pad-tree-summary` `--pad-tab` `--pad-tabpanel` `--pad-pager` `--pad-menubar` `--pad-menu` `--pad-toolbar` `--pad-tree-item` `--pad-area` `--pad-dialog`; and for shapes a browser draws itself, used by no rule of the sheet, `--radius-check` `--check-dot` `--check-stroke` `--thumb` `--radius-full` (999px: clamp it to half the shorter side) (#52) |
| Key chords (0.15.0) | `Mod` is a fifth modifier: Command on an Apple platform, Ctrl elsewhere. `(key-chord "mod+S")` → `"Mod+s"`; the view resolves it (`(resolve-key-chord "Mod+s" :apple)` → `"Meta+s"`), and `canvas-keys.js` does so in a page and sends the chord as `:keys` has it. `cmd` `command` `super` `win` are Meta, `option` `opt` Alt (#44). `(key-sequence "ctrl+K ctrl+s")` → `("Ctrl+k" "Ctrl+s")`, strokes one after another; `key-sequence-p`, `key-sequence-string`; `:keys` stays a list of alternatives (#43). `(key-event-chord "?" :shift t)` → `"?"`, the chord of a key press. [`vectors/key-chords.json`](vectors/README.md) holds the grammar as rows for an implementation in any language (`key-chord-vectors-pathname`, #46) |
| script-src (0.15.0) | `csp-violations :policy` and `page :csp` judge `:inline-script`, `:event-handler` and `:javascript-url` against the server's header, as they do styles: script-src-elem / script-src-attr / script-src / default-src, nonces, hashes, `'unsafe-hashes'`, `'strict-dynamic'`. 36 of 36 cases agree with headless Chrome (`tests/fixtures/csp-script`). **A policy with no script directive now allows inline scripts, as in a browser.** `:hx-on`, `:js-vals`, `:eval-trigger` and `:embed` are always reported. `*style-src-policy*` is now `*csp-inline-policy*` (#29) |
| safe-html (0.15.0) | html-protocol's `safe-html` (what `template-backend-html` renders) is a child like any other and is written verbatim. The CSP scan, `neutralize` and `freeze` read its markup, which needs an html-protocol backend (`html-backend-plump`) once it holds a tag (#26) |
| Refusals of a renderer's own (0.15.0) | `renderer-operation-unsupported-feature`: a method decides per operation, by a value in it (an image source it cannot draw), with the index of the given list (#57). `(skip-operation condition)` and `(use-placeholder condition)` are functions too, and the report names the renderer's class (#58) |
| Smaller things (0.15.0) | `(component-missing-options component)` → `(:alt)` or `(:target)`; `validate-component` checks the rest, the constructors still refuse both. `link` refuses `//host` and `/\host`. `:description ""` renders nothing (#39). `(sse-swap '("commit" "focus"))` (#38). `(coerce-param "SIMPLE" :choice :choices '("simple") :test #'string-equal)` → `"simple"` (#17). A disabled control no longer reacts to hover (#53). `theme-json` always uses json-protocol's built-in backend, reads `"version": 1.0`, keeps one sheet per theme; a zero length prints `0px` (#54) |
| engels (0.15.0) | `(asdf:load-system "canvas-protocol/engels")`, then `*canvas-theme*` `:engels`: the [engels](https://github.com/egao1980/engels) sheet with the chart rules and a page container. The default theme stays: engels does not style the `data-*` vocabulary (#5) |
| Charts (0.16.0) | three more kinds: `:stacked-bar` (points as for `:bar`; negative values below 0), `:box` (points `("name" . samples)`; quartiles as NumPy's, whiskers to 1.5 times the box, outliers as dots) and `:heatmap` (one series, points `(("x" . "y") . value)`; `:color-axis` is the scale of `*chart-sequential-palette*`, five stops of viridis). `(make-chart-grid charts :columns 2 :share-x t :share-y t :title "…")` puts charts side by side with common axes; `render` gives a figure, `chart-grid-draw-list` one draw list. For a backend: `chart-categories`, `chart-stacks`, `box-summary`, `chart-color-scale`. As SVG from canvas-backend-svg 0.3.0; as pixels through canvas-backend-impeller's `render-draw-list-image` of a `chart-draw-list` (#22). `json-backend-jzon` is no longer a dependency (#63) |
| Password field (0.17.0) | `(text-input "password" :secret t)` renders `type="password"` and never the value: not on the first paint, in a fragment or an event, nor in a form drawn again after an error; the constructor does not keep it (`input-value` is NIL). `autocomplete` is `current-password`, or what `:autocomplete` says: `:new-password` for a sign-up or a change, `:one-time-code`. HTML has no password form of a textarea, so `(textarea … :secret t)` is a `canvas-error`. So is `:type` in `:attrs` of a control that writes its own (it was written twice, and a browser keeps the first) (#71) |
| Chart in a narrow column (0.17.1) | the text of a chart scales with it, so the sheets give a chart a least width and its figure scrolls below that: 320 pixels, or 480 for a chart whose `:width` is above 480 (the default is 640; `chart-node` marks its figure `data-chart-width="wide"`). For a narrow column ask for a narrow chart: `(make-chart … :width 320)` |
| Charts in a grid (0.17.2) | a grid with charts uses as many columns as fit at the least width of its charts, and at most its `:columns` (#76). In print a chart has no least width: nothing is cut. A grid without charts is as before |
| Widgets by role (0.18.0) | `canvas.css` styles what a page with a script of its own floats, selects, opens and drags: an element with `popover`, `role="listbox"` and `option`, a tree row (`data-row`, `data-marker`), the active row of a list (`data-active`), check marks of a `menuitemcheckbox` / `menuitemradio`, the menu of a menu bar, the `role="separator"` of a `data-split`, `aria-disabled`, `aria-busy`, the place of a drop (`data-drop`). `data-switch` on a `role="switch"` input draws it as a switch; without it the input looks as before. **An element that is `hidden` is no longer shown**: until now `display: flex` of a stack, `section`, `form`, `fieldset` and others won over it. No component renders these, so no page of components changes (#77) |
| Horizontal bars (0.19.0) | `(make-chart :bar :orientation :horizontal …)`, also `:stacked-bar`: the categories on the y axis, the first at the top, the values on the x axis with its scale and format. Without `:height` a chart is as high as its rows need. Names have up to two fifths of the width, then `…`. `:value-labels t` writes the value at the end of each bar, the total for a stack (left out where they would lie on each other); `:value-lines t` draws a line at each tick of the value axis, for every kind but `:heatmap`. `make-chart-grid :share-x t` gives horizontal bars one value scale. `chart-draw-list` draws all three; a chart backend names what it draws in `chart-backend-capabilities`, and `render-chart` refuses the rest with `invalid-chart`. For a backend: `chart-orientation`, `chart-value-axis`, `chart-bar-labels`. As SVG from canvas-backend-svg 0.6.0 (#80). In a draw list no label of a tick is cut at the edge of the picture any more |
| Key functions in a page (0.20.0) | `canvas-keys.js` gives a script of the page's own its two pure functions, on the frozen object `canvasKeys`: `canvasKeys.chord(event)` is `key-event-chord` for a DOM `KeyboardEvent` (`null`: no chord; the caller checks `isComposing` and `defaultPrevented`), `canvasKeys.resolve("Mod+s")` is `resolve-key-chord` for the platform the page runs on. Neither sends an event (#82) |
| A draw list as a whole (0.21.0) | `(draw-list-bounds draw-list :measurer m)` is the box `(x y width height)` of what a list draws, or NIL: transforms, saves, layers and clips count, a stroke with its width, joins and caps, a curve and an arc with the part that is drawn. A text is where the measurer puts its lines; a blur is not in it. In a page, `(drawing-node draw-list :width 400 :height 300 :id "plan")` is the html-protocol node that `*drawing-backend*` draws, as `chart-node` does for a chart: a unit is a CSS pixel, what lies outside is cut off, without `:height` it reaches down to the end of the drawing. An image needs `:image-href`, a function from its source to a URL of the page. For a backend: subclass `drawing-backend` (a `draw-renderer`) and write `render-drawing`. With none it is `drawing-backend-missing`, restart `use-value`. canvas-backend-svg 0.7.0 is to be the first (#85) |
| The theme moved (0.22.0) | The theme as data is now [theme-protocol](https://github.com/egao1980/theme-protocol), for ends that need no page. Programs change nothing: `canvas:make-theme`, `canvas:*default-theme*`, `canvas:canvas-error` and the rest are the same symbols, exported here too. `theme-token-stylesheet`, `theme-token-css`, `theme-stylesheet` and `*canvas-theme*` stay here; `canvas.css` is the same, byte for byte (cl-stack#1391) |

0.2.0 (HX2: issues #6 and #7): the exact rules are in each `src/*.lisp` header, and the Rove suite under `tests/` checks them.

0.2.1 requires mime-protocol 0.3.1, so an `uploaded-file` filename is the name the browser sent: raw UTF-8 such as `Ünïcödé — 楽譜.svg`, and `C:\fakepath\x.svg` → `x.svg` (mime-protocol#14). It also requires xml-backend-native 0.1.1, where `svg-fragment` signals `xml-well-formed-error` for a character reference to a control character.

0.6.1: the `svg-fragment` URL rule also refuses (`:css-url`) a value with a backslash (CSS escapes such as `u\72l(`) or with `image(`, `image-set(` / `-webkit-image-set(` or `src(`, any case: these name a URL without a literal `url(`, and a frozen file has no CSP to block the fetch (#11).

Servers live elsewhere: [rpc-backend-htmx](https://github.com/egao1980/rpc-backend-htmx) (htmx as an rpc-protocol transport) and the cl-stack-code web view.

```lisp
(defun counter (&key (n "0"))
  (let ((n (canvas:coerce-param n :integer :default 0)))
    (canvas:card (list (canvas:el :p '(:id "count") (princ-to-string n))
                       (canvas:el :button (canvas:hx-get (canvas:canvas-link 'counter :n (1+ n))
                                                         :target "#counter" :swap :outer-html)
                                  "+1"))
                 :id "counter" :title "Counter")))

(canvas:freeze 'counter :args '(:n "41"))   ; => "<!DOCTYPE html>..."
```

**A handler checks for itself.** A page is stateless: the server does not remember which buttons it rendered as disabled, or left out. `:disabled` and `:hidden` only change what the browser shows. Anyone can send the request, and the handler runs. (ui-protocol keeps the tree on the server and refuses such an event; canvas cannot.) So test the condition in the handler too, with the function that decides the button:

```lisp
(defun publish-button (&key)
  (canvas:el :button (list* :disabled (not (can-publish-p))
                            (canvas:hx-post (canvas:canvas-link 'publish)))
             "Publish"))

(defun publish (&key)
  (unless (can-publish-p)
    (error 'rpc-backend-htmx:htmx-error :status 409 :message "Nothing to publish"))
  (do-publish))
```

The theme as data (0.11.0):

```lisp
(canvas:theme-value canvas:*default-theme* :radius)               ; => 8 (CSS pixels)
(canvas:theme-css-value canvas:*default-theme* :bg :scheme :dark) ; => "#111114"
(getf (canvas:component-style canvas:*default-theme* :button :states '(:hover)) :background)
                                                                  ; => :HOVER, a token name
(let ((canvas:*canvas-theme*
        (canvas:derive-theme canvas:*default-theme*
                             :name :mine
                             :tokens (list (canvas:make-theme-token
                                            :accent :color
                                            (canvas:parse-theme-color "#b3261e")
                                            (canvas:parse-theme-color "#f2b8b5"))))))
  (canvas:freeze 'counter :args '(:n "41")))                      ; the page in that theme

(let ((theme (canvas:parse-theme-json (canvas:theme-json canvas:*default-theme*))))
  (canvas:theme-color-hex (canvas:theme-value theme :accent)))    ; => "#3d63dd"
```

The facts of a component (0.14.0). `(component-style theme component :variant v :states states)` gives property and token name.

| Components | Variants (besides `:base`) |
|------------|----------------------------|
| `:page` `:text` `:heading` `:link` `:code` `:icon` | text `:muted` `:small`; heading `:h1` to `:h4`; code `:block` |
| `:button` `:toolbar-button` `:menu-item` | button `:primary` |
| `:field` `:label` `:hint` `:checkbox` `:radio` `:slider` | field `:select` `:multi-line`; label `:check` (the text beside a box); hint `:error`. A switch is a `:checkbox`; a mixed box is a `:selected` one with another mark |
| `:table` `:table-caption` `:table-header` `:table-row` `:table-cell` `:pager` | cell `:empty` (the text of a table with no rows). A sorted column's header is `:selected` |
| `:tab-strip` `:tab` `:tab-panel` `:toolbar` `:status` `:menu-bar` `:menu` | |
| `:card` `:card-header` `:card-footer` `:fieldset` `:legend` `:details` `:summary` `:split` `:pane` `:divider` `:separator` | details and summary `:tree`; divider `:resizable`; separator `:menu` |
| `:tree` `:tree-item` `:pair-list` `:pair-key` `:badge` `:progress` `:meter` `:figure-caption` | badge `:info` `:ok` `:warn` `:error` |
| `:dialog` `:alert` | alert `:error` `:warning` |

| Property | Meaning |
|----------|---------|
| `:background` `:border` `:text` `:shadow` `:shade` | colours, the shadow, the colour over the page behind a dialog. A component with no fact for one does not draw it; text with no fact for a text property has the page's |
| `:border-width` | a `:border` is `:line-width` thick unless this says otherwise. It is on all sides, but only below a `:tab-strip`, `:tab`, `:menu-bar`, `:table-header` and `:table-cell`, and one line for a `:separator` and a `:divider` |
| `:radius` `:height` `:size` `:padding` `:margin` | corner radius; least height, for `:progress`, `:meter` and `:slider` the bar's height; width and height of a box, a range's thumb or an icon (in em); inner space; space above and below |
| `:gap` `:column-gap` | between children, in rows and columns; `:column-gap` where the columns differ. `:details`: under the content of an open one. `:figure-caption`: above it |
| `:font` `:font-size` `:weight` `:tracking` `:leading` | text; `:leading` is a factor of the font size |
| `:accent` `:track` `:thumb` | the filled part, the unfilled part, the thumb of a range |
| `:mark` `:mark-size` `:mark-width` | the tick or dot of a selected box: colour, a dot's diameter, a tick's line |
| `:arrow` `:arrow-size` `:arrow-inset` `:arrow-room` | a select's arrow: colour, size of each of its two triangles, distance from the right edge, and the right padding (in place of the one in `:padding`) that keeps text off it. `:arrow-size` of a sorted `:table-header`: the font size of its arrow |
| `:placeholder` `:placeholder-opacity` `:selection` | the placeholder's colour and opacity; the background of selected text |
| `:title` `:message` `:message-gap` | a dialog's title and message colour; extra space under the message |
| `:indent` | one level of a tree |
| `:outline` `:outline-width` `:outline-offset` `:ring` `:ring-width` | the focus: an outline, or a ring around a field or range |
| `:opacity` `:brightness` | of the whole component |

Draw lists (0.12.0):

```lisp
(let* ((measurer (canvas:make-fixed-measurer))
       (style (canvas:make-text-style :size 16 :weight 700))
       (renderer (canvas:make-recording-renderer :measurer measurer)))
  (canvas:with-text-layout (label measurer "Total" style)
    (canvas:text-index-at label 21 0)                             ; => 2, T: after the "t"
    (canvas:render-draw-list
     renderer
     (canvas:make-draw-list
      (canvas:draw-rounded-rect 0 0 (+ 16 (canvas:text-layout-width label)) 32 6
                                (canvas:make-draw-color 0 114 178))
      (canvas:draw-text "Total" 8 4 style))
     :screen))
  (first (canvas:recording-renderer-operations renderer)))
;; => (:ROUNDED-RECT 0 0 56 32 (6 6 6 6) (:FILL (:RGBA 0 114 178 1) :BLUR 0))

;; A renderer's own test: draw each case, answer a function from a pixel to its colour.
(canvas:run-draw-conformance
 (lambda (draw-list width height)
   (declare (ignore draw-list width height))
   (lambda (x y)
     (declare (ignore x y))
     (values 255 255 255 255))))                                  ; => 92 failed probes; NIL is a pass
```

Design: [cl-stack/docs/capabilities/canvas.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/canvas.md).

## License

MIT — see [LICENSE](LICENSE). Vendored htmx and htmx-ext-sse are 0BSD (`assets/LICENSE.*`).
