---
system: canvas-protocol
test-system: canvas-protocol/tests
brief: ../lane-cl-stack-ui-un-5c1a/docs/capabilities/canvas.md
---

# canvas-protocol 0.9.0 — the wider vocabulary (slice UN, cl-stack#1130)

Implement everything that the brief section "### canvas-protocol 0.9.0 — the wider vocabulary (slice UN, cl-stack#1130)" and the new tests ask. The locked "## Decisions (locked, all slices)" table of the brief holds throughout.

Lane rules for every step agent: `.team-solve/lane-rules.md`. Read them first.

## The slice

1. **Leaves** `heading separator progress image icon link item-list`, **containers** `toolbar status-bar scroll split` and the **tree** `tree tree-item`: exact HTML, attribute order (id, own attributes, `:attrs`) and the constructor checks (`canvas-error`). Skeleton: `src/vocabulary.lisp`.
2. **Inputs** `slider switch radio-group listbox combobox` (canvas-protocol#19 is the radio group). Skeleton: `src/forms.lisp`, after `file-input`.
3. **Field states (O7)** on every input, old and new: `:read-only`, `:description`, `field-error` (canvas-protocol#16) through every `:error`, `checkbox … :checked :mixed`. The old constructors already take and store `:read-only` and `:description` (`file-input`: `:description` only); they do not render or validate them yet.
4. **canvas-protocol#36**: the additions are `key-chord-p` (the canonical chord, or NIL where `key-chord` would signal, a non-string too; it never signals) and `parse-sort-string`. `key-chord` is unchanged: it keeps every 0.8.1 answer and refusal (`"+"`, `"Ctrl++"`, `" "`, `"Ctrl+ "` and a key above ASCII stay refused; the keys are spelled `"Plus"` and `"Space"`). `parse-sort` keeps its two arguments and its answers.
5. **canvas-protocol#21**: `cell-text`.
6. The closed `data-*` vocabulary gains `data-scroll`, `data-split`, `data-pane`, `data-position` and `data-icon`: style them in `assets/canvas.css` and update `assets/SHA256SUMS` to the new sum.
7. Bump `canvas-protocol.asd` to **0.9.0**. Update the file headers (each `src/*.lisp` header states its components' exact HTML and rules: `vocabulary.lisp` gets a real one, `forms.lisp`, `htmx.lisp` and `table.lisp` gain the 0.9.0 rules) and `README.md`.
8. **Every 0.8.1 call stays byte for byte the same**, and no exported 0.8.1 name changes its signature or meaning. Published consumers (ui-protocol 0.6.0, ui-backend-webview, ui-backend-iup, ui-backend-tui, rpc-backend-htmx) must run unchanged on 0.9.0.

## The skeleton you start from

- `src/package.lisp` exports every 0.9.0 name. Classes, slots and readers are given.
- Every new constructor and function calls `%un-pending` (`src/conditions.lisp`), an `error` that is deliberately not a `canvas-error`. Replace each call with the behaviour and delete `un-pending` and `%un-pending` when none is left.

## The tests (the spec)

`canvas-protocol/tests` (Rove), new in this slice:

| File | Covers |
|------|--------|
| `tests/vocabulary-test.lisp` | exact HTML and every check of the leaves and containers; a URL that resolves to NIL; readers |
| `tests/field-state-test.lisp` | every old input unchanged (literal 0.8.1 output); slider, switch, radio-group, listbox, combobox; `:read-only`; `:description`; `field-error`; the mixed checkbox |
| `tests/tree-component-test.lisp` | `tree` and `tree-item` |
| `tests/un-issues-test.lisp` | canvas-protocol#36 and #21 |
| `tests/un-gallery-test.lisp` | every new component through `csp-violations`, `page` and `freeze` |

At the contract commit 263 of the 333 new cases fail (on `%un-pending`, or on an assertion where an old constructor lacks the new behaviour) and the 226 cases of 0.8.1 pass. The 70 new cases that pass pin what must not change. Done is: `asdf:test-system "canvas-protocol"` passes.

Three readings the tests pin, so there is no choice to make: `progress` prints no `max` when `(= max 1)` (`1.0` too); `image` takes any non-empty string as an asset name, with no `asset-name-p` check (`icon` has it), and a NIL URL from the resolver leaves `src` out; `listbox` with `:multiple` takes a single string `:value` as a selection of one.

## Read-only

- `tests/` (all of it), this file, and the brief `../lane-cl-stack-ui-un-5c1a/docs/capabilities/canvas.md`.
- A test that cannot pass: stop that part, write the file, the line and the proposed fix in `.team-solve/notes.md`, and say so in your reply.
