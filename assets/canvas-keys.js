/* canvas-keys.js -- canvas-protocol keyboard bindings. MIT licence.
 *
 * Key filters for htmx without eval. htmx evaluates hx-trigger filters such
 * as keydown[key=='ArrowUp'] with the Function constructor, which the canvas
 * CSP (script-src 'self', htmx allowEval false) forbids; with eval off, htmx
 * 2 treats such a filter as always true. This file is served from 'self'
 * and evaluates nothing.
 *
 * An element with data-canvas-keys="ArrowUp Ctrl+z" receives a non-bubbling
 * "canvas:key" CustomEvent, detail.key = the chord, when that chord is
 * pressed; hx-trigger="canvas:key" turns it into a request, and the chord is
 * sent as the request parameter "key".
 *
 * Chord: [Ctrl+][Alt+][Shift+][Meta+]KEY, KEY = KeyboardEvent.key, with " "
 * named Space and "+" named Plus, and a single letter in lower case. A single
 * character is a base character with any combining marks, above ASCII too, in
 * NFC; a letter is one whose lower and upper case differ (KEY-CHORD in
 * src/htmx.lisp folds the same way). Shift is left out when KEY is a single
 * character other than a letter or a space, because that character already
 * says it ("?", "!", "Plus").
 * An attribute may also say Mod+KEY: Mod is Meta (Command) on an Apple
 * platform and Ctrl elsewhere, decided here, where the platform is known. The
 * request then carries the chord as the attribute has it ("Mod+s").
 * Modifier keys alone, dead keys, IME composition and events another handler
 * has already cancelled produce nothing.
 *
 * Focus: when the event target is a form field (input, textarea, select) or
 * contenteditable, only that field itself is matched; otherwise every
 * [data-canvas-keys] element in the document is. When at least one element
 * matches, the keydown's default action is prevented.
 *
 * For a script of the page's own that handles keys itself, canvasKeys is a
 * frozen object with the two functions the rules above are made of. Both only
 * compute; neither listens nor sends an event.
 *   canvasKeys.chord(event)   the chord of a key press, or null. It does not look
 *                             at isComposing or defaultPrevented: the caller does.
 *   canvasKeys.resolve(chord) the chord with Mod replaced for this platform.
 */
(function () {
  "use strict";

  var IGNORED = {
    "Shift": true, "Control": true, "Alt": true, "Meta": true, "AltGraph": true,
    "CapsLock": true, "Dead": true, "Unidentified": true, "Process": true
  };

  // One character: a base and its combining marks. A named key has several bases.
  var ONE_CHARACTER = /^\P{M}\p{M}*$/u;

  function chord(e) {
    var k = e.key;
    if (typeof k !== "string" || k.length === 0 || IGNORED[k] === true) {
      return null;
    }
    k = k.normalize("NFC");
    var single = ONE_CHARACTER.test(k);
    var letter = single && k.toLowerCase() !== k.toUpperCase();
    var shiftImplied = single && !letter && k !== " ";
    if (k === " ") {
      k = "Space";
    } else if (k === "+") {
      k = "Plus";
    } else if (letter) {
      k = k.toLowerCase().normalize("NFC");
    }
    return (e.ctrlKey ? "Ctrl+" : "") +
      (e.altKey ? "Alt+" : "") +
      (e.shiftKey && !shiftImplied ? "Shift+" : "") +
      (e.metaKey ? "Meta+" : "") + k;
  }

  // userAgentData.platform is "macOS", navigator.platform "MacIntel" or "iPhone".
  var APPLE = /^(mac|iphone|ipad|ipod)/i.test(
    (navigator.userAgentData && navigator.userAgentData.platform) || navigator.platform || "");

  // The chord to compare a key press with: Mod replaced (RESOLVE-KEY-CHORD).
  function resolve(c) {
    if (c.indexOf("Mod+") !== 0) {
      return c;
    }
    var words = c.split("+");
    words[0] = APPLE ? "Meta" : "Ctrl";
    var key = words.pop();
    return ["Ctrl", "Alt", "Shift", "Meta"].filter(function (m) {
      return words.indexOf(m) >= 0;
    }).concat(key).join("+");
  }

  function formField(el) {
    if (!el || el.nodeType !== 1) {
      return false;
    }
    var tag = el.tagName;
    return tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT" ||
      el.isContentEditable === true;
  }

  // The chord of EL's attribute that the pressed chord C is, or null.
  function bound(el, c) {
    var value = el.getAttribute("data-canvas-keys");
    if (value === null) {
      return null;
    }
    var keys = value.split(/\s+/);
    for (var i = 0; i < keys.length; i++) {
      if (resolve(keys[i]) === c) {
        return keys[i];
      }
    }
    return null;
  }

  document.addEventListener("keydown", function (e) {
    if (e.defaultPrevented || e.isComposing) {
      return;
    }
    var c = chord(e);
    if (c === null) {
      return;
    }
    var candidates = formField(e.target) ?
      [e.target] :
      Array.prototype.slice.call(document.querySelectorAll("[data-canvas-keys]"));
    var matched = false;
    for (var i = 0; i < candidates.length; i++) {
      var declared = bound(candidates[i], c);
      if (declared !== null) {
        matched = true;
        candidates[i].dispatchEvent(
          new CustomEvent("canvas:key", { bubbles: false, detail: { key: declared } }));
      }
    }
    if (matched) {
      e.preventDefault();
    }
  });

  document.addEventListener("htmx:configRequest", function (e) {
    var t = e.detail && e.detail.triggeringEvent;
    if (t && t.type === "canvas:key" && t.detail && typeof t.detail.key === "string") {
      e.detail.parameters["key"] = t.detail.key;
    }
  });

  globalThis.canvasKeys = Object.freeze({ chord: chord, resolve: resolve });
})();
