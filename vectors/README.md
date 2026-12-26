# Key chord test vectors

`key-chords.json` holds the key chord grammar as rows, for every implementation of it: `key-chord` and `key-event-chord` here, `assets/canvas-keys.js`, a terminal backend, a view end in another language. Path in Lisp: `(canvas-protocol:key-chord-vectors-pathname)`.

| List | Row | Meaning |
|------|-----|---------|
| `chords` | `input`, `chord` | the canonical chord of a chord string; `null`: refused |
| `resolve` | `chord`, `apple`, `other` | the chord with `Mod` replaced on an Apple platform and on any other |
| `sequences` | `input`, `sequence` | the chords of a sequence string; `null`: refused |
| `events` | `key`, `code`, `ctrlKey`, `altKey`, `shiftKey`, `metaKey`, `isComposing`, `chord` | a key press with the fields of a DOM `KeyboardEvent`, and its chord; `null`: it has none |

- `note` is for the reader.
- `code` is information only: a chord names the logical key.
- A view that cannot report some rows (a terminal has no `isComposing`) skips them.
- No character is newer than Unicode 15.
- A row that changes its answer changes `version`. New rows do not.
