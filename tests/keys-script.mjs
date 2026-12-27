// Runs assets/canvas-keys.js on a stub page against vectors/key-chords.json.
// node tests/keys-script.mjs   (also run by tests/key-vectors-test.lisp)
import { readFileSync } from "node:fs";
import vm from "node:vm";

const file = (name) => readFileSync(new URL("../" + name, import.meta.url), "utf8");
const vectors = JSON.parse(file("vectors/key-chords.json"));
const script = file("assets/canvas-keys.js");
let run = 0, failed = 0;

function check(what, got, want) {
  run++;
  if (got !== want) {
    failed++;
    console.log(`FAIL ${what}: ${JSON.stringify(got)}, not ${JSON.stringify(want)}`);
  }
}

// -> press(event, keys): what the element with data-canvas-keys=KEYS is sent, or null.
function page(navigator) {
  const listeners = {};
  let element = null;
  const document = {
    addEventListener: (type, f) => { listeners[type] = f; },
    querySelectorAll: () => [element]
  };
  class CustomEvent { constructor(type, init) { this.type = type; this.detail = init.detail; } }
  const context = { document, navigator, CustomEvent };
  vm.runInNewContext(script, context);
  const press = (event, keys) => {
    let sent = null, prevented = false;
    element = { getAttribute: () => keys, dispatchEvent: (e) => { sent = e.detail.key; } };
    listeners.keydown({ target: null, defaultPrevented: false,
                        preventDefault: () => { prevented = true; }, ...event });
    check("default prevented", prevented, sent !== null);
    return sent;
  };
  press.canvasKeys = context.canvasKeys;
  return press;
}

function eventOf(chord) {
  const words = chord.split("+"), key = words.pop();
  return { key: key === "Plus" ? "+" : key === "Space" ? " " : key, isComposing: false,
           ctrlKey: words.includes("Ctrl"), altKey: words.includes("Alt"),
           shiftKey: words.includes("Shift"), metaKey: words.includes("Meta") };
}

const mac = page({ platform: "MacIntel" });
const macData = page({ platform: "", userAgentData: { platform: "macOS" } });
const phone = page({ platform: "iPhone" });
const windows = page({ platform: "Win32", userAgentData: { platform: "Windows" } });
const linux = page({ platform: "Linux x86_64" });
const every = [...new Set(vectors.events.map((e) => e.chord).filter(Boolean))].join(" ");

for (const e of vectors.events) {
  check(`event ${JSON.stringify(e)}`, linux(e, every), e.chord);
}
for (const r of vectors.resolve) {
  for (const p of [mac, macData, phone]) check(`${r.chord} on Apple`, p(eventOf(r.apple), r.chord), r.chord);
  for (const p of [windows, linux]) check(`${r.chord} elsewhere`, p(eventOf(r.other), r.chord), r.chord);
  if (r.apple !== r.other) {
    check(`${r.chord}: the other key on Apple`, mac(eventOf(r.other), r.chord), null);
    check(`${r.chord}: the Apple key elsewhere`, linux(eventOf(r.apple), r.chord), null);
  }
}

// 0.20.0: the two pure functions, for a page with a script of its own (#82).
check("canvasKeys", Object.keys(linux.canvasKeys ?? {}).join(" "), "chord resolve");
check("canvasKeys is frozen", Object.isFrozen(linux.canvasKeys ?? {}), true);
if (linux.canvasKeys) {
  // chord() does not look at isComposing: the caller does, as with defaultPrevented.
  for (const e of vectors.events.filter((e) => !e.isComposing)) {
    check(`chord ${JSON.stringify(e)}`, linux.canvasKeys.chord(e), e.chord);
  }
  for (const r of vectors.resolve) {
    for (const p of [mac, macData, phone]) check(`resolve ${r.chord} on Apple`, p.canvasKeys.resolve(r.chord), r.apple);
    for (const p of [windows, linux]) check(`resolve ${r.chord} elsewhere`, p.canvasKeys.resolve(r.chord), r.other);
  }
}
console.log(`${run} checks, ${failed} failed`);
process.exit(failed ? 1 : 0);
