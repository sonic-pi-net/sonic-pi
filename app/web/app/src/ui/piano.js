// SPDX-License-Identifier: AGPL-3.0-or-later
// The one piano keyboard: the completion's (a note, a chord or scale lit on it, a synth or an FX to play), the note
// list's under its rows, and the synth and FX pages' instrument. A key pressed plays; held down, the pointer swept
// across the keys plays each one it passes, as a glissando does — a finger's as well as a mouse's.

import { tr } from "../i18n.js";
import { icon } from "../icons.js";

const NOTE_NAMES = ["C", "C♯", "D", "E♭", "E", "F", "F♯", "G", "A♭", "A", "B♭", "B"];
export const BLACK = new Set([1, 3, 6, 8, 10]);
export const noteName = (n) => `${NOTE_NAMES[((n % 12) + 12) % 12]}${Math.floor(n / 12) - 1}`;

const el = (tag, cls, text) => {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text != null) e.textContent = text;
  return e;
};

/** The instrument pages' keys' height (the home page's synth's too), in px. */
export const INSTRUMENT_KEY_HEIGHT = 78;

/** A piano from `from` to `to`; `lit` notes lit, `root` marked; a key pressed, or swept over held down, plays
 * (onKey). Its white keys `keyWidth` wide and `keyHeight` tall; `labels` (the instrument's letters) set larger. */
export function piano({ from, to, lit = new Set(), root = null, onKey, labels = null, keyWidth = 14, keyHeight = 46 }) {
  const W = keyWidth, B = Math.round(keyWidth * 0.64);
  const keys = el("div", `sp-piano${labels ? " sp-piano-large" : ""}`);
  keys.style.setProperty("--key-h", `${keyHeight}px`);
  let white = 0;
  for (let n = from; n <= to; n++) {
    const black = BLACK.has(((n % 12) + 12) % 12);
    const k = el("button", `sp-key ${black ? "sp-key-black" : "sp-key-white"}${lit.has(n) ? " lit" : ""}${n === root ? " root" : ""}`);
    k.type = "button";
    k.tabIndex = -1;   // played, not focused: the editor keeps its caret, the instrument page its QWERTY keys
    k.dataset.note = n;
    // its tip (tooltip.js): the note as its heading (not the letter printed on the key, which a button's words would
    // otherwise be), then the two ways to write it in code, and the letter that plays it where it has one
    const name = noteName(n), sym = `:${name.toLowerCase().replace("♭", "b").replace("♯", "s")}`;
    k.dataset.tipTitle = name;
    k.title = tr("In code: play %1 or play %2.", sym, n) + (labels?.[n] ? ` ${tr("Keyboard shortcut: %1.", String(labels[n]).toUpperCase())}` : "");
    if (labels?.[n]) k.appendChild(el("span", "sp-key-label", labels[n]));
    if (labels && n % 12 === 0) k.appendChild(el("span", "sp-key-label sp-key-octave", noteName(n)));   // C note name, shown on phones instead of the letters (style.css .sp-key-octave)
    k.style.width = `${black ? B : W}px`;
    if (black) {
      k.style.left = `${white * W - B / 2}px`;
    } else {
      k.style.left = `${white * W}px`;
      white++;
    }
    keys.appendChild(k);
  }
  keys.style.width = `${white * W}px`;
  sweep(keys, (n) => onKey?.(n));
  return keys;
}

// Touch phones get fewer, wider keys (fitKeys). 760px is the phone layout's breakpoint.
const fingerQuery = typeof matchMedia === "function" ? matchMedia("(pointer: coarse) and (max-width: 760px)") : null;

// Keyboard size on phones: range false shows one octave of wide keys, true shows two octaves of narrow keys, as on
// desktop. Stored in localStorage. keySize.set() calls the redraw of every keyboard registered with follow(). Keyboards
// are held by WeakRef, so one removed from the page can be garbage collected along with its redraw.
const RANGE_KEY = "sp-keys-range";
let range = (() => { try { return JSON.parse(localStorage.getItem(RANGE_KEY)) === true; } catch { return false; } })();
const following = new Set(), redraws = new WeakMap();
export const keySize = {
  get range() { return range; },
  set(on) {
    if (on === range) return;
    range = on;
    try { localStorage.setItem(RANGE_KEY, JSON.stringify(on)); } catch {}
    for (const ref of following) { const k = ref.deref(); if (k) redraws.get(k)(); else following.delete(ref); }
  },
  /** Call redraw() whenever the size changes, until owner (the keyboard's container element) is garbage collected. */
  follow(owner, redraw) { redraws.set(owner, redraw); following.add(new WeakRef(owner)); },
};

/** The keyboard size switch, next to the octave buttons (docs.js createInstrument): a .seg chip with two buttons, one
 * octave or two, the current one highlighted. Hidden except on touch phones (style.css .pg-size). */
export function keySizeSwitch() {
  const wrap = el("span", "pg-octave pg-size"), seg = el("span", "seg");
  seg.setAttribute("role", "group");
  seg.setAttribute("aria-label", tr("Octaves shown"));
  const choices = [[false, "keys-few", tr("One octave, wider keys")], [true, "keys-many", tr("Two octaves, narrower keys")]].map(([on, glyph, tip]) => {
    const b = el("button");
    b.innerHTML = icon(glyph, "");
    b.type = "button";
    b.title = tip;
    b.setAttribute("aria-label", tip);
    b.addEventListener("click", () => keySize.set(on));
    seg.appendChild(b);
    return [on, b];
  });
  const paint = () => { for (const [on, b] of choices) { b.classList.toggle("active", on === range); b.setAttribute("aria-pressed", String(on === range)); } };
  paint();
  keySize.follow(wrap, paint);
  wrap.appendChild(seg);
  return wrap;
}

/** Fit a keyboard to `room` px (the instrument's or the MIDI keys' width): as many whole octaves as fit, up to four,
 * with the key width not rounded, so the keys fill the room exactly. fingers false (mouse): keys at least 26 px, at least
 * two octaves. fingers true (touch phone, unless keySize.range is set): keys at least 40 px, at least one octave, which
 * the octave buttons move. */
export function fitKeys(room, fingers = (fingerQuery?.matches ?? false) && !range) {
  const least = fingers ? 40 : 26, octaves = Math.max(fingers ? 1 : 2, Math.min(4, Math.floor(room / (7 * least))));
  return { octaves, keyWidth: Math.max(16, Math.min(fingers ? 64 : 44, room / (octaves * 7 + 1))), keyHeight: INSTRUMENT_KEY_HEIGHT };
}
/** The computer's keys that play: semitones up from the keyboard's first note. */
export const QWERTY_KEYS = "awsedftgyhujkolp";

// Pressed, and swept held down: each key the pointer comes onto plays once, until it is let go. The key is found
// under the pointer (not by the key's own events), so a touch — which the browser keeps on the key it began on — sweeps
// as a mouse does. The latest touch is the one heard, whatever became of the one before: Safari on a phone can leave a
// lift untold, and a keyboard waiting for it would play nothing again.
function sweep(keys, play) {
  let held = null, last = null;
  const keyAt = (x, y) => {
    const k = document.elementFromPoint(x, y)?.closest?.(".sp-key");
    return k && keys.contains(k) ? k : null;
  };
  const hit = (k) => {
    if (!k || k === last) return;
    last = k;
    k.classList.add("down");
    setTimeout(() => k.classList.remove("down"), 150);
    play(Number(k.dataset.note));
  };
  const move = (e) => { if (e.pointerId === held) hit(keyAt(e.clientX, e.clientY)); };
  const end = (e) => {
    if (e.pointerId !== held) return;
    held = last = null;
    window.removeEventListener("pointermove", move);
    window.removeEventListener("pointerup", end);
    window.removeEventListener("pointercancel", end);
  };
  keys.addEventListener("pointerdown", (e) => {
    const k = e.target.closest?.(".sp-key");
    if (!k || e.button > 0) return;
    e.preventDefault();
    k.releasePointerCapture?.(e.pointerId);   // a touch is captured by the key it began on: let it go, so the others hear it
    held = e.pointerId;
    last = null;
    window.addEventListener("pointermove", move);
    window.addEventListener("pointerup", end);
    window.addEventListener("pointercancel", end);
    hit(k);
  });
  keys.addEventListener("mousedown", (e) => e.preventDefault());   // no focus taken: the editor keeps its caret
}
