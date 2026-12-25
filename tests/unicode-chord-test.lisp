(in-package #:canvas-protocol/tests)

;;; 0.10.0, canvas-protocol#42: one character above ASCII is the key of a chord
;;; (the owner's decision, 2026-12-25). The contract is in src/htmx.lisp's header.
;;; CH and *UN-SINK* are un-issues-test's; the source stays ASCII.

(deftest-parametrize unicode-chord-canonical
    ((what input expected)
     ;; the rows 0.9.x refused
     ("e acute" (ch #xE9) (ch #xE9))
     ("E acute" (ch #xC9) (ch #xE9))
     ("Ctrl+E acute" (s+ "Ctrl+" (ch #xC9)) (s+ "Ctrl+" (ch #xE9)))
     ("Cyrillic ZHE after modifiers" (s+ "alt+ctrl+" (ch #x416)) (s+ "Ctrl+Alt+" (ch #x436)))
     ("a CJK ideograph" (s+ "meta+" (ch #x4E2D)) (s+ "Meta+" (ch #x4E2D)))
     ;; other kinds of base character
     ("pound sign" (s+ "ctrl+" (ch #xA3)) (s+ "Ctrl+" (ch #xA3)))
     ("euro sign" (ch #x20AC) (ch #x20AC))
     ("inverted question mark" (ch #xBF) (ch #xBF))
     ("superscript two" (ch #xB2) (ch #xB2))
     ("an Arabic digit" (ch #x663) (ch #x663))
     ("Hebrew alef" (s+ "ctrl+" (ch #x5D0)) (s+ "Ctrl+" (ch #x5D0)))
     ("full-width plus is its own key" (ch #xFF0B) (ch #xFF0B))
     ;; NFC
     ("e and a combining acute" (ch #x65 #x301) (ch #xE9))
     ("E and a combining acute" (s+ "Ctrl+" (ch #x45 #x301)) (s+ "Ctrl+" (ch #xE9)))
     ("no precomposed form: q and a tilde" (ch #x51 #x303) (ch #x71 #x303))
     ("J with a caron: composed only in lower case" (ch #x4A #x30C) (ch #x1F0))
     ("marks in the wrong order" (ch #x61 #x301 #x323) (ch #x1EA1 #x301))
     ("ohm sign" (ch #x2126) (ch #x3C9))
     ("KELVIN SIGN is k" (s+ "ctrl+" (ch #x212A)) "Ctrl+k")
     ("Greek question mark is ;" (ch #x37E) ";")
     ;; case, as toLowerCase
     ("I with a dot above" (ch #x130) (ch #x69 #x307))
     ("capital sigma" (ch #x3A3) (ch #x3C3))
     ("final sigma stays" (ch #x3C2) (ch #x3C2))
     ("capital sharp s" (ch #x1E9E) (ch #xDF))
     ;; Shift with a cased letter
     ("Shift+e acute" (s+ "shift+" (ch #xE9)) (s+ "Shift+" (ch #xE9)))
     ("Shift+ZHE" (s+ "shift+ctrl+" (ch #x416)) (s+ "Ctrl+Shift+" (ch #x436)))
     ("Shift+KELVIN SIGN" (s+ "shift+" (ch #x212A)) "Shift+k"))
  (ok (equal expected (key-chord input)) what)
  (ok (equal expected (key-chord-p input)) "KEY-CHORD-P answers the same")
  (ok (equal expected (key-chord expected)) "the canonical form is a fixed point"))

(deftest unicode-chord-beyond-the-bmp
  ;; A Lisp whose characters are UTF-16 code units (ABCL) has no such character.
  (if (< #x10400 char-code-limit)
      (progn
        (ok (equal (ch #x1F600) (key-chord (ch #x1F600))) "an emoji")
        (ok (equal (s+ "Shift+" (ch #x10428)) (key-chord (s+ "Shift+" (ch #x10400))))
            "a Deseret capital")
        (ok (signals (setf *un-sink* (key-chord (ch #x1F1EB #x1F1F7))) 'canvas-error)
            "a flag is two characters"))
      (skip "no characters beyond the BMP")))

(deftest-parametrize unicode-chord-refusals
    ((what input)
     ("no-break space" (ch #xA0))
     ("Ctrl+no-break space" (s+ "Ctrl+" (ch #xA0)))
     ("em space" (ch #x2003))
     ("ideographic space" (ch #x3000))
     ("line separator" (ch #x2028))
     ("a control character" (ch #x9F))
     ("soft hyphen" (ch #xAD))
     ("zero width joiner" (ch #x200D))
     ("byte order mark" (ch #xFEFF))
     ("private use" (ch #xE000))
     ("unassigned" (ch #x378))
     ("noncharacter" (ch #xFFFF))
     ("a combining mark alone" (ch #x301))
     ("a mark on a space" (ch #x20 #x301))
     ("a mark on the separator" (s+ "Ctrl++" (ch #x338)))
     ("two letters" (ch #x436 #x436))
     ("an ASCII and another letter" (ch #x61 #xE9))
     ("a named key and a mark" (s+ "Enter" (ch #x301)))
     ("a modifier above ASCII" (s+ (ch #xE9) "+a"))
     ("Shift with an ideograph" (s+ "Shift+" (ch #x4E2D)))
     ("Shift with alef" (s+ "Shift+" (ch #x5D0)))
     ("Shift with a pound sign" (s+ "Shift+" (ch #xA3)))
     ("Shift with a Greek question mark" (s+ "Shift+" (ch #x37E))))
  (ok (signals (setf *un-sink* (key-chord input)) 'canvas-error) what)
  (ok (null (key-chord-p input)) "KEY-CHORD-P: NIL, no error"))

(deftest unicode-chord-lone-surrogate
  ;; Lisps that have surrogates as characters: CANVAS-ERROR, not a backend's error.
  (let ((char (code-char #xD800)))
    (if char
        (progn
          (ok (signals (setf *un-sink* (key-chord (string char))) 'canvas-error))
          (ok (null (key-chord-p (s+ "Ctrl+" (string char))))))
        (skip "no surrogate characters"))))

(deftest unicode-chord-fixed-points
  ;; Latin, Greek and Cyrillic: whatever is a chord is its own canonical form,
  ;; and holds no white space.
  (let ((chords (loop for code from #xA1 to #x52F
                      for chord = (key-chord-p (ch code))
                      when chord collect chord)))
    (ok (< 900 (length chords)))
    (ok (every (lambda (chord) (equal chord (key-chord-p chord))) chords))))

(deftest unicode-chord-in-hx-keys
  (let ((keys (list (s+ "ctrl+" (ch #xC9)) (s+ "Ctrl+" (ch #x65 #x301)) (ch #x436))))
    (ok (equal (s+ "Ctrl+" (ch #xE9) " " (ch #x436))
               (getf (hx-get "/x" :keys keys) :data-canvas-keys))
        "two spellings of one chord are one chord")
    (ok (contains (s+ "data-canvas-keys=\"Ctrl+" (ch #xE9) " " (ch #x436) "\"")
                  (to-html (el :section (hx-get "/x" :keys keys) "x")))
        "the attribute carries the characters themselves")))

(deftest unicode-chord-keys-script
  ;; canvas-keys.js folds the pressed key the same way.
  (let ((js (map 'string #'code-char (asset-bytes "canvas-keys.js"))))
    (ok (contains "normalize(\"NFC\")" js))
    (ok (contains "\\p{M}" js))
    (ok (not (contains "k.length === 1" js)) "one character is not one UTF-16 unit")))
