// SPDX-License-Identifier: AGPL-3.0-or-later
// The docs, as native Sonic Pi v5 has them: Synths, FX, Samples and Lang,
// every snippet runnable. Synths and FX are instrument
// pages: a faceplate of dials for the numeric opts, grouped as native groups
// them, the program those settings make, play and stop, and a QWERTY piano
// (a w s e d f t g y h u j k o l p, z and x for octaves, Space for the demo).
import { tr, trn } from "./i18n.js";
import { renderCode } from "./highlight.js";
import { icon, icon as glyph } from "./icons.js";
import { createSubmenu } from "./ui/submenu.js";
import { packRack } from "./rack.js";
import { createCard, createTransport } from "./ui/card.js";
import { createDeck } from "./ui/deck.js";
import { announce, Announcement } from "./announce.js";
import { gridFor } from "./completion/cm.js";
import { piano, fitKeys, keySize, keySizeSwitch, QWERTY_KEYS, INSTRUMENT_KEY_HEIGHT } from "./ui/piano.js";
import { CORE } from "./instrument-knobs.js";
import { envelopeView, levelAt } from "./ui/envelope.js";

// native's, but the examples and the tutorial: they are pages of the site (its Examples tab, its tutorial's book)
const SECTIONS = [
  ["synths", tr("Synths")],
  ["fx", "FX"], ["samples", tr("Samples")], ["lang", tr("Lang")],
];
const PLACE_KEY = "sp-docs-place";
const store = {
  get: (k) => { try { return JSON.parse(localStorage.getItem(k) ?? "null"); } catch { return null; } },
  set: (k, v) => { try { localStorage.setItem(k, JSON.stringify(v)); } catch {} },
};

const el = (tag, cls, text) => {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text != null) e.textContent = text;
  return e;
};
const button = (cls, text, onClick) => {
  const b = el("button", cls, text);
  b.type = "button";
  if (onClick) b.addEventListener("click", onClick);
  return b;
};
const escapeHTML = (s) => String(s).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);
const optDocHTML = (s) => escapeHTML(s ?? "").replace(/`([^`]+)`/g, "<code>$1</code>");
/** Native lists synths and FX by name: :dark_ambience is Dark Ambience. */
export const titleCase = (key) => key.split("_").map((w) => w.charAt(0).toUpperCase() + w.slice(1)).join(" ");
// A synth's or FX's name as shown, the same everywhere it is named (the list, the card's title, its module): its own
// title, as native's docs have it (SC-808 Closed Hi-Hat), unless that runs words together, when its key is spelt out
// instead. The list once made its names from the keys alone, and read "Sc808 Closed Hihat" beside a card saying
// "SC-808 Closed Hi-Hat" (a reader's report, 2026-09-28).
export const displayName = (p) => (/[a-z][A-Z]/.test(p.title) ? titleCase(p.key) : p.title);

// ── Dials ─────────────────────────────────────────────────────────────────

const GROUPS = ["PITCH", "MOD", "CHARACTER", "FILTER", "ENVELOPE", "OUT"];   // the sound's path: its pitch, what shapes its tone, then its level, then out
const GROUP_NAMES = { PITCH: tr("PITCH"), ENVELOPE: tr("ENVELOPE"), FILTER: tr("FILTER"), MOD: tr("MOD"), CHARACTER: tr("CHARACTER"), OUT: tr("OUT") };   // as shown
// an FX's Out module (createInstrument UNIVERSAL): the opts taken out of their group and shown beside Play and Stop
const UNIVERSAL_FX = ["mix", "note", "amp"];
// a synth's metadata may say which module an opt sits in (its opt's "group"); else its name does
// The synths whose level is shaped before their filter (etc/synthdefs/designs: the rlpf is the last thing before
// the output in both): their modules follow them.
const GROW = 1.5, TALL = 0.33;   // how far a rack grows into a card wider than it needs, and the most of the window's height it grows to
const ENVELOPE_FIRST = new Set(["hoover", "dark_ambience"]);
const ENVELOPE_FIRST_GROUPS = GROUPS.map((g) => (g === "FILTER" ? "ENVELOPE" : g === "ENVELOPE" ? "FILTER" : g));
const groupFor = (o) => (o.group && GROUPS.includes(o.group) ? o.group : groupOf(o.name));
function groupOf(name) {
  if (/^(amp|pan|mix|pre_amp|pre_mix)$/.test(name)) return "OUT";
  if (/^(attack|decay|sustain|release)(_level)?$|^env_/.test(name)) return "ENVELOPE";
  if (/^(note|pitch|detune|freq)$|detune/.test(name)) return "PITCH";
  if (/cutoff|^res$|_res$|^lpf|^hpf|^filter/.test(name)) return "FILTER";
  if (/^mod_|phase|^depth$|^divisor$|^rate$|^pulse_width$|wave/.test(name)) return "MOD";
  return "CHARACTER";
}

// The reference gives no range for a few opts that are still sounds to dial: one whose default is another opt
// (decay_level follows sustain_level, tb303's cutoff_attack follows attack) takes that opt's range and default; the
// rest have theirs here. Setup values with none (seed, buffer, output, max_frames) stay off the faceplate.
const RANGES = {
  divisor: [0, 10], depth: [0, 20], krunch: [0, 20], delay: [0, 20], decay_curve: [-300, 0], detune: [-24, 24],
  amp_min: [0, 1], amp_max: [0, 1],
};
function ranged(o, opts) {
  if (typeof o.min === "number" && typeof o.max === "number") return o;
  const like = typeof o.default === "string" && o.default.startsWith(":") ? opts.find((x) => x.name === o.default.slice(1)) : null;
  if (like && typeof like.min === "number" && typeof like.max === "number") return { ...o, min: like.min, max: like.max, default: like.default, tracks: like.name };   // its range and default its partner's, and tracking it
  const r = typeof o.default === "number" ? RANGES[o.name] : null;
  return r ? { ...o, min: r[0], max: r[1] } : o;
}

// An FX is a pedal: something goes into it. Its page has the sounds to put through — drums, a pluck, a pad, a voice —
// and starts with the drums, whatever the FX: the break is rich from top to bottom, so every FX is heard at work on it
// at once, and the others are a tap away (a pluck's tail for the FX that give space, a pad for those that move a
// sound, the sour tone for those that work on pitch). The sound loops while it
// plays, so a knob turned is heard, and the FX switch takes the FX out of the way to hear the sound as it was.
// `play` is the same sound at a note of the player's own: a key on the FX's piano plays what the card is already
// putting through it, rather than some other synth. A sample has no note to play, so those fall back to a synth.
const FX_INPUTS = [
  { key: "drums", label: tr("Drums"), code: "sample :loop_amen, beat_stretch: 2", sleep: 2 },
  { key: "pluck", label: tr("Pluck"), code: "synth :pluck, note: :e4", sleep: 1, play: (n) => `synth :pluck, note: ${n}` },
  { key: "pad", label: tr("Pad"), code: "synth :dsaw, note: :e2, sustain: 4", sleep: 4, play: (n) => `synth :dsaw, note: ${n}, sustain: 2` },
  // the FX that work on pitch want what native's autotuner asks for: one clean voice, and one a little out of tune —
  // four tenths of a semitone sharp, sour on its own, pulled into tune by the FX (its switch off and on is the two)
  { key: "tone", label: tr("Sour tone"), code: "synth :saw, note: 60.4, sustain: 4", sleep: 4, kinds: ["pitch"], play: (n) => `synth :saw, note: ${n}, sustain: 2` },
  { key: "voice", label: tr("Voice"), code: "sample :ambi_choir", sleep: 4 },
];
const FX_KINDS = {
  space: ["reverb", "gverb", "echo", "ping_pong"],
  motion: ["flanger", "slicer", "panslicer", "wobble", "tremolo", "ixi_techno"],
  pitch: ["autotuner", "pitch_shift", "octaver", "whammy", "vowel"],
};
const FX_FIRST_INPUT = "drums";
const fxKind = (key) => Object.keys(FX_KINDS).find((k) => FX_KINDS[k].includes(key)) ?? "whole";
// the keys are a note to play: an FX that works on pitch has one (the autotuner's note, the whammy's), the rest none
const PITCH_FX = new Set(FX_KINDS.pitch);

/** A paragraph that is a line of code and nothing else. */
const isCodeLine = (e) => e.tagName === "P" && e.children.length === 1 && e.firstElementChild.tagName === "CODE" && e.textContent.trim() === e.firstElementChild.textContent.trim();

/** A control's tooltip: the doc's first sentence and the default, not the whole docstring (that is the detail below). */
function optTip(opt) {
  const first = (opt.doc ?? "").trim().match(/^.*?[.!?](?=\s|$)/s)?.[0] ?? (opt.doc ?? "").trim();
  const d = opt.default;
  const def = typeof d === "string" && d.startsWith(":") ? tr("same as %1", d.slice(1)) : String(d ?? "");
  const said = first && !/[.!?]$/.test(first) ? `${first}.` : first;   // a doc that forgets its full stop
  return def ? tr("%1 Default: %2", said, def) : said;
}

// a panel's label for an opt, as a console abbreviates: attack_level → ATK LVL, max_delay_time → MAX DLY TIME. The
// name in full is the dial's tip's, and its aria-label's.
const PANEL_WORDS = { attack: "atk", decay: "dcy", sustain: "sus", release: "rel", level: "lvl", delay: "dly", frequency: "freq", modulation: "mod", resonance: "res", velocity: "vel", detune: "dtn", vibrato: "vib", phase: "phs", offset: "ofs", width: "wdth", pulse: "pls", cutoff: "cut", amplitude: "amp", depth: "dep", time: "tm", pitch: "pch", resolution: "rsl", length: "len", length1: "len1", length2: "len2", intermediate: "mid", slope: "slp", formant: "fmt", ratio: "rat", shelf: "shlf", low: "lo", high: "hi" };
const panelLabel = (name) => {
  const words = name.replace(/pulse_width/g, "pw").split("_");   // a synth's own PW
  return (words.length > 1 ? words.map((w) => PANEL_WORDS[w] ?? w) : words).join(" ");   // a one-word name stays whole
};

const labelOf = (opt) => opt.panel ?? panelLabel(opt.name);   // an opt in an envelope of its own is named for its stage alone (createInstrument)

/** TutDial::valueText: whole numbers on an integer step, else two places, trimmed. */
export const dialText = (value, step) => (step >= 1 ? String(Math.round(value)) : String(Number(value.toFixed(2))));

// off(): switched off (switchedDial): it shows "off", and is changed only when on. detail: the page has the opt's detail
// further down, which its tip goes on to; false where there is none (site.js mountSeedDial). An opt with a step of its
// own is turned in those steps, counted from its min
export function dial(opt, onChange, { off = null, detail = true } = {}) {
  let lo = opt.min, hi = opt.max;
  const step = opt.step ?? Math.min(1, gridFor(lo, hi));
  const snap = opt.step ? (v) => lo + Math.round((v - lo) / step) * step : (v) => Math.round(v / step) * step;
  if (opt.min_excl) lo += step;
  if (opt.max_excl) hi -= step;
  const def = typeof opt.default === "number" ? Math.min(hi, Math.max(lo, opt.default)) : lo;
  let value = def;
  // a default that names another opt (decay_level: :sustain_level, tb303's cutoff envelope: :attack …): paired, as
  // native's is — it shows and moves with that one until it is turned itself, and a reset pairs it again
  const follows = opt.tracks ?? (typeof opt.default === "string" && opt.default.startsWith(":") ? opt.default.slice(1) : null);
  let partner = null, paired = !!follows;

  const root = el("div", "dial");
  root.tabIndex = 0;
  root.title = follows ? tr("%1\nFollows %2 until you change it. Double-click to follow again.", optTip(opt), follows) : optTip(opt);
  if (detail) root.dataset.tipLink = `#opt-${opt.name}`;   // its tip goes on to the opt's detail below (tooltip.js)
  root.dataset.tipTitle = opt.name;   // and leads with its name, large: the panel's label is a small one
  // a slider to a screen reader: the opt's name, its range and its value
  root.setAttribute("role", "slider");
  root.setAttribute("aria-label", opt.name);
  root.setAttribute("aria-valuemin", String(lo));
  root.setAttribute("aria-valuemax", String(hi));
  const NS = "http://www.w3.org/2000/svg";
  const svg = document.createElementNS(NS, "svg");
  svg.setAttribute("viewBox", "0 0 48 48");
  const arc = (from, to) => {
    const r = 18, cx = 24, cy = 24;
    const a0 = (from * Math.PI) / 180, a1 = (to * Math.PI) / 180;
    const large = to - from > 180 ? 1 : 0;
    return `M ${cx + r * Math.cos(a0)} ${cy + r * Math.sin(a0)} A ${r} ${r} 0 ${large} 1 ${cx + r * Math.cos(a1)} ${cy + r * Math.sin(a1)}`;
  };
  const track = document.createElementNS(NS, "path");
  track.setAttribute("class", "dial-track");
  track.setAttribute("d", arc(135, 405));
  const fill = document.createElementNS(NS, "path");
  fill.setAttribute("class", "dial-fill");
  // native's knob: a dot riding the ring, the value written inside it
  const pointer = document.createElementNS(NS, "circle");
  pointer.setAttribute("class", "dial-pointer");
  pointer.setAttribute("r", "4");
  svg.append(track, fill, pointer);
  const val = el("div", "dial-val");
  // the panel's label: one line, a ship's console's (style.css); the tip has it whole and large
  const label = el("div", `dial-label${labelOf(opt).length > 10 ? " long" : ""}`, labelOf(opt));
  label.setAttribute("aria-hidden", "true");   // the slider is named by aria-label already
  root.append(svg, val, label);

  const isOff = () => !!off?.();
  const changedNow = () => (off ? !isOff() : follows ? !paired : Math.abs(value - def) > step / 2);
  const paint = () => {
    const frac = (value - lo) / (hi - lo || 1);
    const angle = 135 + frac * 270;
    fill.setAttribute("d", frac > 0.001 && !isOff() ? arc(135, angle) : "");
    const a = (angle * Math.PI) / 180;
    pointer.setAttribute("cx", 24 + 18 * Math.cos(a));
    pointer.setAttribute("cy", 24 + 18 * Math.sin(a));
    val.textContent = isOff() ? tr("off") : dialText(value, step);
    root.setAttribute("aria-valuenow", String(value));
    root.setAttribute("aria-valuetext", isOff() ? tr("off") : paired ? tr("%1, tracking %2", dialText(value, step), follows) : dialText(value, step));
    root.classList.toggle("changed", changedNow());
    root.classList.toggle("off", isOff());
    root.classList.toggle("paired", paired);
  };
  const set = (v, notify = true) => {
    v = Math.min(hi, Math.max(lo, snap(v)));
    if (v === value) return;
    value = v;
    paint();
    if (notify) onChange();
  };

  // turned by the player: a paired dial lets go of its partner, and is its own from here
  const turn = (v) => { if (paired) { paired = false; paint(); if (Math.abs(v - value) < step / 2) onChange(); } set(v); };
  const repair = () => { if (!follows) return set(def); paired = true; if (partner) set(partner.value, false); paint(); onChange(); };
  root.addEventListener("pointerdown", (e) => {
    e.preventDefault();   // a drag turns the dial, never selects the page's text around it
    root.setPointerCapture(e.pointerId);
    root.focus({ preventScroll: true });
    const y0 = e.clientY, v0 = value;
    const move = (m) => turn(v0 + ((y0 - m.clientY) / (m.shiftKey ? 1000 : 150)) * (hi - lo));
    const up = () => { root.removeEventListener("pointermove", move); root.removeEventListener("pointerup", up); };
    root.addEventListener("pointermove", move);
    root.addEventListener("pointerup", up);
  });
  root.addEventListener("wheel", (e) => { e.preventDefault(); turn(value - Math.sign(e.deltaY) * Math.max(step, (hi - lo) / 100)); }, { passive: false });
  root.addEventListener("dblclick", repair);
  root.addEventListener("keydown", (e) => {
    const big = Math.max(step, (hi - lo) / 20);
    if (e.key === "ArrowUp" || e.key === "ArrowRight") { turn(value + (e.shiftKey ? step : big)); e.preventDefault(); e.stopPropagation(); }
    if (e.key === "ArrowDown" || e.key === "ArrowLeft") { turn(value - (e.shiftKey ? step : big)); e.preventDefault(); e.stopPropagation(); }
  });
  paint();
  return {
    root,
    name: opt.name,
    get value() { return value; },
    get changed() { return changedNow(); },
    text: () => dialText(value, step),
    repaint: paint,
    reset: () => { if (follows) { paired = true; if (partner) set(partner.value, false); paint(); } else set(def, false); },
    set,
    follows,
    /** Its partner (the dial its default names): paired, it shows the partner's value. */
    pair(d) { partner = d; if (paired) { value = Math.min(hi, Math.max(lo, d.value)); paint(); } },
    /** Its partner has moved: paired, it moves with it. */
    follow() { if (paired && partner) set(partner.value, false); },
  };
}

// An opt whose 0 is the synth's off, not a value to turn to (the data's "off": fx_bitcrusher's cutoff, whose filter
// works only while cutoff > 0): its dial, with a switch on its corner. Off, the dial says so and the program leaves the
// opt out, the synth's own default; on, the program says the dial's value. Turning the dial turns it on, from the top
// of its range, the nearest to off. The switch is the dial's sibling, not inside it: two controls to a screen reader.
function switchedDial(opt, onChange) {
  let on = false;
  const knob = dial({ ...opt, default: opt.max }, () => { if (!on) { on = true; paint(); } onChange(); }, { off: () => !on });
  const sw = el("button", "switch pg-toggle dial-switch");
  sw.type = "button";
  sw.setAttribute("role", "switch");
  sw.setAttribute("aria-label", tr("%1 on", opt.name));
  sw.title = tr("%1: on or off. Default: off", opt.name);
  sw.appendChild(el("span", "track")).setAttribute("aria-hidden", "true");
  const root = el("div", "dial-switched");
  root.append(knob.root, sw);
  const paint = () => { sw.classList.toggle("on", on); sw.setAttribute("aria-checked", String(on)); knob.repaint(); };
  sw.addEventListener("click", () => { on = !on; paint(); onChange(); });
  paint();
  return {
    root,
    name: opt.name,
    get value() { return on ? knob.value : opt.off; },
    get changed() { return on; },
    text: () => (on ? knob.text() : String(opt.off)),   // off: 0, the synth's own off, should anything send it
    reset: () => { on = false; knob.reset(); paint(); },
    set: (v, notify = true) => { on = v !== opt.off; if (on) knob.set(v, false); paint(); if (notify) onChange(); },
    follows: null,
    pair() {},
    follow() {},
  };
}

// A choice among a few values (tb303's wave, hollow's noise, env_curve): chips named from the opt's doc ("0=saw
// wave, 1=pulse", "0 saw, 1 pulse", "0 => 12.5%"), on/off for a bare 0 or 1, else the numbers. A dial's interface.
function choiceNames(opt) {
  const names = new Map(), doc = opt.doc ?? "";
  const zip = /(-?\d+(?:\s*,\s*-?\d+)+)\s*=>\s*(.+)/.exec(doc);   // "1,2,3,4,5 => A,E,I,O,U"
  if (zip) { const vs = zip[1].split(",").map(Number), ws = zip[2].split(","); vs.forEach((v, i) => ws[i] && names.set(v, ws[i].trim())); }
  else for (const piece of doc.split(/,|;| and | or /)) {
    const m = /(-?\d+)\s*(?:=>|=|\s+for\s+(?:an?\s+)?|\s)\s*(.+)/.exec(piece.trim());   // "0=saw wave", "0 saw", "0 => 12.5%", "Use 0 for a sine wave"
    if (!m) continue;
    const v = Number(m[1]);
    const word = m[2].split(/\.(?:\s|$)/)[0].replace(/\(.*?\)/g, "").replace(/^resonant\s+/i, "").replace(/\s+(wave|noise|filter|signal)\b.*$/i, "").trim();
    if (opt.options.includes(v) && word && !names.has(v)) names.set(v, word);
  }
  if (opt.options.every((v) => names.has(v))) return (v) => names.get(v);
  if (opt.options.length === 2 && opt.options.includes(0) && opt.options.includes(1)) return (v) => (v ? "on" : "off");
  return (v) => String(v);
}
function choice(opt, onChange) {
  const def = opt.default;
  let value = def;
  const root = el("div", "choice");
  // off or on (hollow's norm): a switch, as a preference is, not two chips
  if (opt.options.length === 2 && opt.options.includes(0) && opt.options.includes(1)) {
    const sw = el("button", "switch pg-toggle");
    sw.type = "button";
    sw.setAttribute("role", "switch");
    sw.setAttribute("aria-label", opt.name);
    sw.title = optTip(opt);
    sw.appendChild(el("span", "track")).setAttribute("aria-hidden", "true");
    sw.addEventListener("click", () => set(value ? 0 : 1));
    const label = el("div", "dial-label", labelOf(opt));
    label.title = optTip(opt);
    label.dataset.tipLink = `#opt-${opt.name}`;
    label.dataset.tipTitle = opt.name;
    root.classList.add("choice-toggle");
    root.append(sw, label);
    const paint = () => { sw.classList.toggle("on", !!value); sw.setAttribute("aria-checked", String(!!value)); root.classList.toggle("changed", value !== def); };
    const set = (v, notify = true) => { if (v === value) return; value = v; paint(); if (notify) onChange(); };
    paint();
    return { root, name: opt.name, get value() { return value; }, get changed() { return value !== def; }, text: () => String(value), reset: () => set(def, false), set };
  }
  const row = el("div", "seg");
  row.setAttribute("role", "radiogroup");
  row.setAttribute("aria-label", opt.name);
  const name = choiceNames(opt);
  const buttons = opt.options.map((v) => {
    const b = el("button", "", name(v));
    b.type = "button";
    b.title = `${opt.name}: ${v}`;
    b.setAttribute("role", "radio");
    b.addEventListener("click", () => set(v));
    row.appendChild(b);
    return [v, b];
  });
  const label = el("div", "dial-label", labelOf(opt));
  label.title = optTip(opt);
  label.dataset.tipLink = `#opt-${opt.name}`;
  label.dataset.tipTitle = opt.name;
  root.append(row, label);
  const paint = () => {
    for (const [v, b] of buttons) { b.classList.toggle("active", v === value); b.setAttribute("aria-checked", String(v === value)); }
    root.classList.toggle("changed", value !== def);
  };
  const set = (v, notify = true) => { if (v === value) return; value = v; paint(); if (notify) onChange(); };
  paint();
  return { root, name: opt.name, get value() { return value; }, get changed() { return value !== def; }, text: () => String(value), reset: () => set(def, false), set };
}

/**
 * The live synth (or FX): its title, the keys and Play/Stop, the program the dials make, and the dials — the docs
 * pane's instrument page, and the home page's (info.js). A synth's or FX's page from the reference (ref.synths/fx);
 * hooks { play, run, copy, insert }; the deck its Play runs as a card of. Its QWERTY keys are keyHandler's, for
 * whoever holds it to listen on.
 */
// the first sentence of a page's words (its doc_html): a synth's or an FX's description in one line
function firstSentence(html) {
  const d = document.createElement("div");
  d.innerHTML = html ?? "";
  const text = d.textContent.replace(/\s+/g, " ").trim();
  return /^.+?[.!?](?=\s|$)/.exec(text)?.[0] ?? text;
}

// the dials a first look needs (Basic): a synth's note, how long it rings and how loud (CORE), and the two of its own
// its metadata names (gui.basic: native's SynthInfo GUI_BASIC, or a user synth's .json), else its first two; an FX's mix and its own
// first two. The rest (pan, the envelope's levels, the choices…) are All's.
const FX_GENERIC = new Set(["mix", "amp", "pre_amp", "pre_mix"]);
function basicOf(p, isFx, shown) {
  const has = new Set(shown.map((o) => o.name));
  // pan and the envelope are a synth's, shown in its own modules, so they are not among the two of its own that
  // Basic picks. An FX's are its actual controls — the Pan FX's pan, the flanger's decay — so for an FX they count.
  const elsewhere = (name) => !isFx && /^(pan|attack|decay|sustain)(_level)?$/.test(name);
  const own = shown.filter((o) => !FX_GENERIC.has(o.name) && !CORE.includes(o.name) && !elsewhere(o.name)).map((o) => o.name);
  const spare = (p.gui?.basic ?? own).filter((n) => has.has(n)).slice(0, 2);   // the synth's metadata says (native's GUI_BASIC; a user's .json)
  const core = isFx ? [] : CORE.filter((n) => has.has(n));   // an FX's mix, note and amp are its Out module's (UNIVERSAL below), as a synth's note, amp and pan are
  return { names: new Set([...core, ...spare]), spare: new Set(spare) };
}

// Lay out the Envelope module's dials in a grid, one column per stage in playing order (attack, decay, sustain,
// release): each stage's time on row 1 and its level on row 2. A dial with no stage (env_curve) goes in the first free
// cell, which is under release. A synth with fewer than two stages (an sc808 drum's decay) keeps the normal row.
const STAGES = ["attack", "decay", "sustain", "release"];
function stageGrid(row, made, prefix = "") {
  const stage = (d) => (d.name.startsWith(prefix) ? d.name.slice(prefix.length) : d.name);
  const cols = STAGES.filter((s) => made.some((d) => stage(d) === s || stage(d) === `${s}_level`));
  if (cols.length < 2) return;
  row.classList.add("pg-env-grid");
  row.style.setProperty("--stages", cols.length);
  const taken = new Set();
  const put = (d, col, line) => { d.root.style.gridColumn = String(col); d.root.style.gridRow = String(line); taken.add(`${col}/${line}`); };
  for (const d of made) {
    const col = cols.indexOf(stage(d).replace(/_level$/, "")) + 1;
    if (col) put(d, col, d.name.endsWith("_level") ? 2 : 1);
  }
  for (const d of made.filter((x) => !x.root.style.gridColumn)) {
    let col = 1, line = 2;
    while (taken.has(`${col}/${line}`)) if (++col > cols.length) { col = 1; line++; }
    put(d, col, line);
  }
}
// env_curve as a knob that steps through its six values, like a waveform selector on a hardware synth. Each value
// is a detent on the ring. The middle of the ring draws the selected shape as a stage falling from 1 to 0 (levelAt in
// ui/envelope.js), and CURVE_NAMES gives the short name shown under it. Drag, scroll or press an arrow key to step;
// a tap moves to the next value.
const CURVE_NAMES = { 1: "lin", 2: "exp", 3: "sine", 4: "welch", 6: "sqr", 7: "cube" };
function curveKnob(opt, onChange) {
  const options = opt.options, def = options.includes(opt.default) ? opt.default : options[0], name = choiceNames(opt);
  let value = def;
  const root = el("div", "dial pg-curve-knob");
  root.tabIndex = 0;
  root.title = optTip(opt);
  root.dataset.tipLink = `#opt-${opt.name}`;
  root.dataset.tipTitle = opt.name;
  root.setAttribute("role", "slider");
  root.setAttribute("aria-label", opt.name);
  root.setAttribute("aria-valuemin", String(options[0]));
  root.setAttribute("aria-valuemax", String(options.at(-1)));
  const NS = "http://www.w3.org/2000/svg", make = (tag, cls) => { const e = document.createElementNS(NS, tag); if (cls) e.setAttribute("class", cls); return e; };
  const svg = make("svg"); svg.setAttribute("viewBox", "0 0 48 48");
  const angleOf = (i) => ((135 + (i / (options.length - 1)) * 270) * Math.PI) / 180;
  const at = (i, r) => [24 + r * Math.cos(angleOf(i)), 24 + r * Math.sin(angleOf(i))];
  const track = make("path", "dial-track");
  track.setAttribute("d", `M ${at(0, 18).join(" ")} A 18 18 0 1 1 ${at(options.length - 1, 18).join(" ")}`);
  const ticks = options.map((_, i) => { const t = make("line", "pg-curve-tick"); const [x1, y1] = at(i, 21.5), [x2, y2] = at(i, 24); t.setAttribute("x1", x1); t.setAttribute("y1", y1); t.setAttribute("x2", x2); t.setAttribute("y2", y2); return t; });
  const area = make("path", "pg-curve-area"), line = make("path", "pg-curve-line"), pointer = make("circle", "dial-pointer");
  pointer.setAttribute("r", "4");
  svg.append(track, ...ticks, area, line, pointer);
  const val = el("div", "dial-val"), label = el("div", "dial-label", labelOf(opt));
  label.setAttribute("aria-hidden", "true");
  root.append(svg, val, label);
  const paint = () => {
    const i = options.indexOf(value);
    const pts = Array.from({ length: 17 }, (_, k) => `${(15 + 18 * k / 16).toFixed(2)} ${(17 + 14 * (1 - levelAt(1, 0, value, 0, k / 16))).toFixed(2)}`);
    line.setAttribute("d", `M ${pts.join(" L ")}`);
    area.setAttribute("d", `M ${pts.join(" L ")} L 15 31 Z`);
    ticks.forEach((t, k) => t.classList.toggle("on", k === i));
    [pointer.cx.baseVal.value, pointer.cy.baseVal.value] = at(i, 18);
    val.textContent = CURVE_NAMES[value] ?? String(value);
    root.setAttribute("aria-valuenow", String(value));
    root.setAttribute("aria-valuetext", name(value));
    root.classList.toggle("changed", value !== def);
  };
  const set = (v, notify = true) => { if (v === value || !options.includes(v)) return; value = v; paint(); if (notify) onChange(); };
  const step = (n) => set(options[Math.min(options.length - 1, Math.max(0, options.indexOf(value) + n))]);
  root.addEventListener("pointerdown", (e) => {
    e.preventDefault();
    root.setPointerCapture(e.pointerId);
    root.focus({ preventScroll: true });
    const y0 = e.clientY, i0 = options.indexOf(value);
    let moved = false;
    const move = (m) => {
      const n = Math.round((y0 - m.clientY) / 18);   // one detent per 18 px of vertical drag
      if (n || Math.abs(y0 - m.clientY) > 4) moved = true;
      set(options[Math.min(options.length - 1, Math.max(0, i0 + n))]);
    };
    const up = () => {
      root.removeEventListener("pointermove", move); root.removeEventListener("pointerup", up);
      if (!moved) set(options[(options.indexOf(value) + 1) % options.length]);   // a tap with no drag: the next value, wrapping round to the first
    };
    root.addEventListener("pointermove", move);
    root.addEventListener("pointerup", up);
  });
  root.addEventListener("wheel", (e) => { e.preventDefault(); step(-Math.sign(e.deltaY)); }, { passive: false });
  root.addEventListener("dblclick", () => set(def));
  root.addEventListener("keydown", (e) => {
    if (e.key === "ArrowUp" || e.key === "ArrowRight") { step(1); e.preventDefault(); e.stopPropagation(); }
    if (e.key === "ArrowDown" || e.key === "ArrowLeft") { step(-1); e.preventDefault(); e.stopPropagation(); }
  });
  paint();
  return { root, name: opt.name, get value() { return value; }, get changed() { return value !== def; }, text: () => String(value), reset: () => set(def, false), set };
}

export function createInstrument(p, isFx, hooks, deck, { fit = false, place = "docs", heading = 1, open = null, insert = !open, through = "" } = {}) {
  // The synth is a code card (ui/card.js): its name in the card's bar with the card's actions (Maximise shows every dial), the
  // synth itself — its knobs and keys — the card's panel, the code they make the card's code, and the card's foot
  // (the words, Play and Stop with their rings, the strip of its sounds). `face` is the panel.
  const face = el("div", `pg-face${isFx ? " pg-fx" : ""}`);   // an FX's rack is a grid (style.css): few modules, no keys under them
  const name = displayName(p);
  const numeric = p.opts.map((o) => ranged(o, p.opts)).filter((o) => typeof o.min === "number" && typeof o.max === "number" && o.max > o.min && !o.name.endsWith("_slide") && !o.options);
  let shown = numeric;
  if (isFx) shown = [...numeric.filter((o) => o.name !== "mix" && o.name !== "amp"), ...numeric.filter((o) => o.name === "mix" || o.name === "amp")];
  const choices = p.opts.filter((o) => Array.isArray(o.options) && o.options.length > 1 && !o.name.endsWith("_slide"));   // every control the synth has: no cap, and the choices too
  const dials = [];
  const groups = el("div", "pg-groups");
  let envelopeBox = null, envelope = null;   // the Envelope module and the envelopeView drawn in it
  const ownBoxes = [], ownViews = [];        // and those of the envelopes of its own (below)
  let pitchBox = null, outBox = null;   // the rack's PITCH and OUT modules: in All, pitchMode moves their dials (detune, mix, …) into the pitch and universal modules
  // An FX's modules, fewer and fuller: everything about level in one (pre_amp and pre_mix with amp and mix — the
  // signal's way in and out), and a module left holding a single control folded into Character, which is where an
  // opt with no module of its own goes anyway — not six ragged boxes, half of them holding one knob.
  const singles = !isFx ? new Set() : new Set(GROUPS.filter((g) => g !== "CHARACTER" && g !== "OUT"
    && shown.filter((o) => groupFor(o) === g).length + choices.filter((o) => groupFor(o) === g).length === 1));
  const moduleFor = (o) => {
    const g = groupFor(o);
    if (!isFx) return g;
    if (g === "OUT") return "OUT";          // named Levels below: every level opt together
    return singles.has(g) ? "CHARACTER" : g;
  };
  // An envelope of its own: opts that share a name before attack, decay, sustain and release (the TB-303's
  // cutoff_attack, cutoff_decay, …, and their levels) shape something other than the sound's level over a note. They
  // are a module, laid out by stage as the Envelope is and drawn the same way (ui/envelope.js), straight after the
  // module of what they shape, and each is named for its stage alone: the module's name says whose.
  const ownEnvelopes = new Map();   // "cutoff_" → the module it follows
  for (const o of shown) {
    const m = /^(.+_)(attack|decay|sustain|release)$/.exec(o.name);
    if (!m || o.group || ownEnvelopes.has(m[1])) continue;
    if (STAGES.filter((st) => shown.some((x) => x.name === m[1] + st)).length >= 3) ownEnvelopes.set(m[1], moduleFor(shown.find((x) => x.name === m[1].slice(0, -1)) ?? o));
  }
  const ownEnvelopeOf = (o) => { for (const pre of ownEnvelopes.keys()) if (new RegExp(`^${pre}((attack|decay|sustain|release)(_level)?|env_curve)$`).test(o.name)) return pre; return null; };
  const inner = moduleFor;
  const placed = (o) => { const pre = ownEnvelopeOf(o); return pre ? `ENV:${pre}` : inner(o); };
  const moduleOrder = [];
  for (const g of !isFx && ENVELOPE_FIRST.has(p.key) ? ENVELOPE_FIRST_GROUPS : GROUPS) { moduleOrder.push(g); for (const [pre, after] of ownEnvelopes) if (after === g) moduleOrder.push(`ENV:${pre}`); }
  // a module's main knobs, the two the Basic view shows, come first in it (a filter's cutoff and res side by side,
  // whatever the synth lists between them)
  const { spare: mainKnobs } = basicOf(p, isFx, shown);
  const mainFirst = (list) => [...list.filter((o) => mainKnobs.has(o.name)), ...list.filter((o) => !mainKnobs.has(o.name))];
  for (const g of moduleOrder) {
    const own = g.startsWith("ENV:") ? g.slice(4) : null;
    const opts = mainFirst(shown.filter((o) => placed(o) === g)), picks = choices.filter((o) => placed(o) === g);
    if (!opts.length && !picks.length) continue;
    if (own) for (const o of opts) o.panel = panelLabel(o.name.slice(own.length));
    const box = el("section", "pg-group");
    if (g === "ENVELOPE") envelopeBox = box;
    if (own) ownBoxes.push({ box, prefix: own });
    if (g === "PITCH") pitchBox = box;
    if (g === "OUT" && !isFx) outBox = box;
    const name = own ? `${own.slice(0, -1).replace(/_/g, " ").toUpperCase()} ${tr("ENV")}` : g === "OUT" && isFx ? tr("LEVELS") : GROUP_NAMES[g];   // in and out and how much of each: one module, not an Out beside an Out
    box.appendChild(el(`h${Math.min(6, heading + 1)}`, "pg-group-name", name));
    const row = opts.length ? el("div", "pg-dials") : null, made = [];
    if (row) {
      row.style.setProperty("--cols", opts.length <= 3 ? opts.length : Math.ceil(opts.length / 2));   // at most two rows: the faceplate stays short
      row.style.setProperty("--n", opts.length);   // all in one row, where a layout wants it (the home page's)
      for (const o of opts) {
        const d = o.off != null ? switchedDial(o, update) : dial(o, update);
        dials.push(d); made.push(d);
        row.appendChild(d.root);
      }
      box.appendChild(row);
    }
    if (picks.length) {
      const list = el("div", "pg-choices");
      for (const o of picks) {
        const curve = g === "ENVELOPE" && o.name === "env_curve" && row;   // env_curve goes in the Envelope's stage grid as a curveKnob, not in the choices row
        const c = curve ? curveKnob(o, update) : choice(o, update);
        dials.push(c);
        if (curve) { made.push(c); row.appendChild(c.root); } else list.appendChild(c.root);
      }
      if (list.children.length) box.appendChild(list);
    }
    if ((g === "ENVELOPE" || own) && row) stageGrid(row, made, own ?? "");
    groups.appendChild(box);
  }

  // Basic or All: the card's Maximise (ui/card.js). In its place on the page the synth is Basic, the dials a first look
  // needs; maximised, out to fill its pane (the screen, on a phone), it is All of them.
  const { names: basicNames, spare } = basicOf(p, isFx, shown);
  for (const d of dials) if (spare.has(d.name)) d.root.classList.add("pg-spare");   // its own expressive controls: the secondary colour
  let showBasic = true;
  const phone = matchMedia("(max-width: 760px)");
  function maximised(on) {
    showBasic = !on;
    face.classList.toggle("fullscreen", on);
    paintView();
    placeRack();
    if (on) for (const d of dials) if (!basicNames.has(d.name)) { d.root.classList.remove("pg-in"); void d.root.offsetWidth; d.root.classList.add("pg-in"); }
    // opened out in a pane shorter than it is: the page makes the pane the room it is short of, where it can
    if (on) makeRoom(); else hooks.room?.(null);
  }
  // Basic's line, in two regions of its own: the core three (what, how long, how loud), and the synth's own
  // expressive pair in the secondary colour. The dials move there and back (each remembers its row and place), so
  // a dial turned in one view is the same dial in the other.
  const basicLine = el("div", "pg-basic");
  const coreRegion = el("div", "pg-region pg-region-core"), spareRegion = el("div", "pg-region pg-region-spare");
  coreRegion.setAttribute("role", "group"); coreRegion.setAttribute("aria-label", tr("The basics"));
  coreRegion.appendChild(el("span", "pg-module-name", isFx ? tr("Mix") : tr("Env")));   // a synth's core is its envelope; an FX's is how much of it is heard
  spareRegion.setAttribute("role", "group"); spareRegion.setAttribute("aria-label", isFx ? tr("The FX's own") : tr("The synth's own"));
  // named for its role, as the other modules are (Env, Out, In): the synth's own dials. The synth's name is the card's
  // title; on the module it was one word too many, and a long one (SC-808 Closed Hi-Hat) either wrapped over the
  // dials or, kept to a line, made the module a wide empty box
  spareRegion.appendChild(el("span", "pg-module-name", isFx ? "FX" : tr("Synth")));
  basicLine.append(coreRegion, spareRegion);
  // note, amp and pan: every synth's, so every synth has them in the same place — beside Play and Stop, over the keys,
  // in Basic and All alike; the panel above is what differs from synth to synth. An FX's Out is the same idea: how
  // much of it is heard and how loud, with the note it pulls to when it works on pitch
  const UNIVERSAL = isFx ? UNIVERSAL_FX.filter((n) => n !== "note" || PITCH_FX.has(p.key)) : ["note", "amp", "pan"];
  const universal = el("div", "pg-universal");
  universal.setAttribute("role", "group");
  universal.setAttribute("aria-label", isFx ? tr("Mix and amp") : tr("Note, amp and pan"));
  universal.appendChild(el("span", "pg-module-name", tr("Out")));
  // a dial's home is the module it was built in, taken before the universal three are moved out of theirs: an FX
  // shows them in its Levels module in All, and beside Play and Stop in Basic, so they go home and back
  const homes = new Map(dials.map((d) => [d, { row: d.root.parentNode }]));
  const universalDials = UNIVERSAL.map((n) => dials.find((x) => x.name === n)).filter(Boolean);
  for (const d of universalDials) universal.appendChild(d.root);
  const hasUniversal = universalDials.length > 0;
  const order = (names) => [...names].map((n) => dials.find((d) => d.name === n)).filter(Boolean);
  function paintView() {
    face.classList.toggle("basic", showBasic);
    if (showBasic) {
      coreRegion.append(...order([...basicNames].filter((n) => !spare.has(n) && !UNIVERSAL.includes(n))).map((d) => d.root));
      spareRegion.append(...order(spare).map((d) => d.root));
    } else {
      for (const d of dials) homes.get(d).row.appendChild(d.root);   // each back in its row, in the order it was made
      if (!isFx) for (const d of universalDials) universal.appendChild(d.root);   // a synth keeps note, amp and pan over its keys in both views
    }
    if (showBasic) for (const d of universalDials) universal.appendChild(d.root);
    universal.hidden = isFx && !showBasic;   // an FX's levels are its Levels module's in All: no Out module as well
    spareRegion.hidden = !spareRegion.querySelector(".dial");
    coreRegion.hidden = !coreRegion.querySelector(".dial");   // an FX's core (mix, amp) is its Out module's: nothing left here
    // In lives on this line too (placeRack), so the line stays for it — asked of the DOM, not of `inputBox`, which
    // is made further down: paintView runs before it exists, and an FX with no knobs of its own reaches this operand
    basicLine.hidden = !showBasic || (coreRegion.hidden && spareRegion.hidden && !basicLine.querySelector(".pg-region-in"));
    groups.hidden = showBasic;
    for (const d of dials) d.root.hidden = showBasic && !basicNames.has(d.name) && !UNIVERSAL.includes(d.name);
    for (const box of groups.querySelectorAll(":scope > .pg-group")) {   // the modules of knobs; In sits among them and has none
      for (const row of box.querySelectorAll(".pg-dials")) {
        const n = [...row.children].filter((c) => !c.hidden).length;
        row.style.setProperty("--cols", n <= 3 ? n : Math.ceil(n / 2));
        row.style.setProperty("--n", n);
      }
      box.hidden = ![...box.querySelectorAll(".dial, .choice")].some((c) => !c.hidden);
    }
  }
  paintView();

  // the paired: each shown with its partner, and moved with it on every change (update, below)
  for (const d of dials) if (d.follows) { const src = dials.find((x) => x.name === d.follows); if (src) d.pair(src); }
  const followAll = () => { for (const d of dials) if (d.follows) d.follow(); };

  // an FX's demo: what goes into it, and whether the FX itself is in the way (its row, below)
  let input = FX_FIRST_INPUT, fxOn = true;
  const noteDial = () => dials.find((d) => d.name === "note");
  const optsText = (skipNote) => dials.filter((d) => d.changed && !(skipNote && d.name === "note")).map((d) => `${d.name}: ${d.text()}`).join(", ");
  // Draw the envelope from the synth's compiled synthdef (ui/envelope.js), with the values the card sends: the dials
  // that have been changed, times in seconds at the current tempo. An opt the card doesn't send plays at the synthdef's
  // default, except a time opt at a tempo other than 60 bpm: the runtime sends that as its documented default scaled
  // to the tempo (lang.rb __scale_time_args!)
  if (!isFx && envelopeBox && hooks.synthdef) {
    const optOf = new Map(p.opts.map((o) => [o.name, o]));
    const secsPerBeat = () => 60 / (hooks.bpm?.() || 60);
    const sent = (name, synthdefDefault) => {
      const d = dials.find((x) => x.name === name), o = optOf.get(name), time = o?.type === "time";
      if (d?.changed) { const v = Number(d.text()); return (Number.isFinite(v) ? v : d.value) * (time ? secsPerBeat() : 1); }
      if (time && typeof o.default === "number" && o.default * secsPerBeat() !== o.default) return o.default * secsPerBeat();
      return synthdefDefault;
    };
    const follows = (name) => optOf.get(name)?.type === "time";
    envelope = envelopeView(() => hooks.synthdef(p), () => new Set(optOf.keys()), sent, secsPerBeat, "", follows);
    // above the dials, with the length in beats at the right of the module's title row
    envelopeBox.querySelector(":scope > .pg-group-name").after(envelope.length, envelope.root);
    for (const { box, prefix } of ownBoxes) {
      const view = envelopeView(() => hooks.synthdef(p), () => new Set(optOf.keys()), sent, secsPerBeat, prefix, follows);
      box.querySelector(":scope > .pg-group-name").after(view.length, view.root);
      ownViews.push(view);
    }
  }
  // the program follows the keys, as native's does: a played note becomes the note it shows
  let lastNote = null;
  const programFor = (note, { live = false } = {}) => {
    if (isFx) {
      const opts = optsText(false), head = `with_fx :${p.key}${opts ? `, ${opts}` : ""} do`;
      if (note != null) {   // a key: that note through the FX, played by whatever the card is putting through it
        const src = FX_INPUTS.find((i) => i.key === input) ?? FX_INPUTS[0];
        return `${head}\n  ${src.play?.(note) ?? `synth :prophet, note: ${note}, release: 2, cutoff: 80`}\nend`;
      }
      // the demo: the chosen sound looping, through the FX or (the switch off) on its own, so the two can be heard
      // against each other; run live, the FX's node is kept (Time State) so a dial turned while it plays steers it
      const src = FX_INPUTS.find((i) => i.key === input) ?? FX_INPUTS[0];
      const loop = `live_loop :fx_demo do\n  ${src.code}\n  sleep ${src.sleep}\nend`;
      if (!fxOn) return loop;
      return `${live ? `${head.slice(0, -3)} do |fx|\n  set :docs_fx, fx` : head}\n  ${loop.replace(/\n/g, "\n  ")}\nend`;
    }
    const n = note ?? (noteDial() ? noteDial().text() : lastNote ?? 52);
    const opts = optsText(true);
    const played = `use_synth :${p.key}\nplay ${n}${opts ? `, ${opts}` : ""}`;
    return through ? `${through} do\n  ${played.replace(/\n/g, "\n  ")}\nend` : played;   // through: a with_fx to wrap the synth in (the page's data-through), shown in the card's code too
  };

  // The card: the code the dials make its code (reset puts the dials back; copy and insert take the code), Play and
  // Stop its transport, on press as the keys are
  const card = createCard({
    title: name, key: `instrument/${p.key}`, code: programFor(null), actions: insert ? ["reset", "copy", "insert"] : ["reset", "copy"], still: true, onPress: true, level: heading,
    tips: { reset: tr("Reset all controls to their defaults") },   // native's instrument page: the dials go back, not code that was written
    // the synth's one-sentence summary (its metadata's), else its description's first sentence — but not on its own
    // docs page, where its full description is the next thing under the card and the summary only says it again
    blurb: place === "docs" ? "" : (p.summary || firstSentence(p.doc_html)),
    // every hook the card itself reads (ui/card.js): its loop scopes need scopeFrame and loopScopes as much as its
    // buttons need copy and insert — without them a loop's scope is placed on the line and then fed nothing, which
    // draws as a flat line under a synth that is plainly playing
    hooks: { copy: hooks.copy, insert: hooks.insert, dragInsert: hooks.dragInsert, now: hooks.now, synthDefaults: hooks.synthDefaults, scopeFrame: hooks.scopeFrame, loopScopes: hooks.loopScopes },
    panel: face,
    // away from the editor (the home page), Open in Sonic Pi in place of Insert: the code into the editor, its sound going on
    // (neither on a page its reader is to stay on, the plugin's sales page: no editor to insert into, and no leaving)
    open: open && ((code) => open(code, demo.job)),
  });
  card.el.classList.add("pg-card");
  // a knob's tip links to its opt's detail: below it on a docs page; from anywhere else (the home page), that detail on
  // the synth's docs page
  if (place !== "docs") for (const d of dials) for (const t of [d.root, ...d.root.querySelectorAll("[data-tip-link]")]) {
    if (t.dataset.tipLink?.startsWith("#opt-")) t.dataset.tipLink = `code.html#docs/${isFx ? "fx" : "synths"}/${p.key}/${t.dataset.tipLink.slice(1)}`;
  }
  const cardFoot = card.el.querySelector(".qs-card-foot");
  card.onReset = () => { dials.forEach((d) => d.reset()); update(); };
  // Until the synth has loaded (its first sound: the engine fetches its definition), a press is held, not queued:
  // each press takes the place of the last, and the last plays once it has loaded; from then on, every press plays
  let held = null, loading = null;
  const whenLoaded = (fire) => {
    if (isFx || p.user || hooks.synthReady?.(p.key) !== false) return fire();
    held = fire;
    if (loading) return;
    card.setBooting(true);
    loading = Promise.resolve(hooks.loadSynth?.(p.key)).catch(() => {}).finally(() => { loading = null; card.setBooting(false); const f = held; held = null; f?.(); });
  };
  card.onRun = () => whenLoaded(() => demo.onRun?.());
  card.onStop = () => demo.onStop?.();
  card.onMaximise = maximised;
  card.el.addEventListener("keydown", (e) => { if (card.lifted) keyHandler(e); });   // out of its page (ui/card.js fillScreen): the page's own listener no longer hears it

  // What the page's deck plays: the card's program, as a key or Play asks for it. Its own group (Stop fades it and
  // nothing else) and scope slot (the card's rings draw its sound); Play again runs it again. Space plays it too.
  let keyNote = null;   // a key being played: the demo runs its note (demo.code)
  const demo = {
    el: card.el, key: `instrument/${p.key}`, title: p.title, job: null, onRun: null, onStop: null, onReset: null,
    ...(through && { most: 32 }),   // each note runs in its own FX, and a reverb rings on for 11 beats: without a limit, sweeping the keys uses every audio bus
    code: () => {
      if (keyNote != null) return `use_real_time\nuse_debug false\n${programFor(keyNote)}`;   // a key: its note, in the demo's group and scope, so the rings show it and Stop stops it
      sent.clear(); for (const d of dials) sent.set(d.name, d.text());   // what the demo starts with
      // a synth's is one note, as a key's is: played now, not a schedule-ahead later. An FX's is a loop the dials
      // steer, which keeps the schedule-ahead that holds its rhythm steady (its steering is real time)
      return isFx ? programFor(null, { live: true }) : `use_real_time\n${programFor(null, { live: true })}`;   // logged as Play always has been
    },
    setPlaying: (on, readFrame) => card.setPlaying(on, readFrame),
    setBooting: (on) => card.setBooting(on), setError: (m) => card.setError(m), clearOutput: () => card.clearOutput(), flashLines() {}, setHeld() {},
    record: (r) => card.record(r),
    detach: () => card.detach(),
  };
  deck.add(demo);
  const toggleDemo = () => demo.onRun?.();
  // The QWERTY keyboard
  const KEYS = QWERTY_KEYS;
  let base = 48;
  const keysWrap = el("div", "pg-keys");
  const pianoBox = el("div", "pg-piano");
  // four octaves of 30px keys, scrolling where they do not fit (the docs pane); or, fit (the home page's), as many
  // as many whole octaves as fit, the keys widened to fill the width (fewer, wider keys on phones: ui/piano.js fitKeys)
  let drawnFor = 0;
  const drawPiano = () => {
    const labels = {};
    [...KEYS].forEach((k, i) => (labels[base + i] = k));
    let octaves = 4, W = 30;
    if (fit) {
      const room = pianoBox.clientWidth || 600;
      drawnFor = room;
      ({ octaves, keyWidth: W } = fitKeys(room));
    }
    pianoBox.textContent = "";
    pianoBox.appendChild(piano({ from: base, to: base + octaves * 12, labels, onKey: playKey, keyWidth: W, keyHeight: INSTRUMENT_KEY_HEIGHT }));
  };
  if (fit) new ResizeObserver(() => { if (pianoBox.clientWidth && Math.abs(pianoBox.clientWidth - drawnFor) > 4) drawPiano(); }).observe(pianoBox);
  if (fit) keySize.follow(pianoBox, drawPiano);   // redraw when the keyboard size switch changes
  const shiftOctave = (by) => { base = Math.min(96, Math.max(24, base + by)); drawPiano(); };
  const down = button("zoom-btn", "", () => shiftOctave(-12));   // the app's − and + (the panes' zoom buttons), Tabler's circles
  down.innerHTML = glyph("circle-minus", "");
  down.title = tr("Octave down (z)"); down.setAttribute("aria-label", tr("Octave down"));
  const up = button("zoom-btn", "", () => shiftOctave(12));
  up.innerHTML = glyph("circle-plus", "");
  up.title = tr("Octave up (x)"); up.setAttribute("aria-label", tr("Octave up"));
  const withKey = (b, key) => { const w = el("span", "pg-octave"); w.append(b, el("kbd", "", key)); return w; };   // each octave button with its key under it
  keysWrap.append(pianoBox);   // the keys have the whole width: the octave buttons are over them
  // over the keys: Play and Stop and the octave buttons on the left, the universal three on the right
  const deckRow = el("div", "pg-deck");
  const octaves = el("span", "pg-octaves");
  const size = fit ? [keySizeSwitch()] : [];   // the keyboard size switch (touch phones only), placed with the octave buttons
  octaves.append(withKey(down, "z"), withKey(up, "x"), ...size);
  const left = el("span", "pg-deck-left");
  left.append(octaves);
  deckRow.append(left, universal);   // Play, Stop and the octaves; note, amp and pan at the right

  // An FX's own row: what goes into it, and the FX itself on or off. The sound chosen loops while it plays, so a knob
  // turned is heard; the switch off plays that sound alone, to hear what the FX is doing to it.
  const inputBox = el("div", "pg-region pg-region-in");
  if (isFx) {
    inputBox.setAttribute("role", "group");
    inputBox.setAttribute("aria-label", tr("What goes into the FX"));
    inputBox.appendChild(el("span", "pg-module-name", tr("In")));
    const row = el("div", "seg pg-inputs");
    row.setAttribute("role", "radiogroup");
    row.setAttribute("aria-label", tr("What goes into the FX"));
    const chips = FX_INPUTS.filter((src) => !src.kinds || src.kinds.includes(fxKind(p.key))).map((src) => {
      const chip = button("", src.label, () => {
        if (input === src.key) return;
        input = src.key;
        paintInput();
        update();
        if (demo.job != null) { demo.onStop?.(); setTimeout(() => demo.onRun?.(), 320); }   // playing: the new sound, through the same FX
      });
      chip.setAttribute("role", "radio");
      row.appendChild(chip);
      return [src.key, chip];
    });
    const fxSwitch = button("switch pg-fx-on on", null, () => { fxOn = !fxOn; paintInput(); update(); if (demo.job != null) { demo.onStop?.(); setTimeout(() => demo.onRun?.(), 320); } });
    fxSwitch.setAttribute("role", "switch");
    fxSwitch.title = tr("Turn %1 on or off to hear what it does", p.title);
    fxSwitch.append(el("span", "track"), el("span", "", "FX"));
    fxSwitch.firstChild.setAttribute("aria-hidden", "true");
    var paintInput = () => {
      for (const [key, chip] of chips) { chip.classList.toggle("active", key === input); chip.setAttribute("aria-checked", String(key === input)); }
      fxSwitch.classList.toggle("on", fxOn);
      fxSwitch.setAttribute("aria-checked", String(fxOn));
    };
    inputBox.append(fxSwitch, row);   // the switch in the module's top corner, as a pedal's own; the sounds fill the module below it
    paintInput();
    left.appendChild(inputBox);
  }
  function playKey(n) {
    // an FX that takes a note (the autotuner): the key is the note the running FX pulls its voice to — the piano
    // sings it — and starts the voice if it is not going yet
    if (isFx && noteDial()) {
      noteDial().set(n);
      if (demo.job == null) demo.onRun?.();
      const k = keysWrap.querySelector(`[data-note="${n}"]`);
      if (k) { k.classList.add("lit"); setTimeout(() => k.classList.remove("lit"), 180); }
      return;
    }
    whenLoaded(() => { keyNote = n; demo.onRun?.(); keyNote = null; });   // the deck reads the code at once, before its run awaits
    if (noteDial()) noteDial().set(n); else { lastNote = n; update(); }   // the dial's change re-renders the program
    const k = keysWrap.querySelector(`[data-note="${n}"]`);
    if (k) { k.classList.add("lit"); setTimeout(() => k.classList.remove("lit"), 180); }
  }
  drawPiano();

  function update() {
    followAll();   // a dial that tracks another moves with it
    envelope?.repaint();
    for (const v of ownViews) v.repaint();
    card.setCode(programFor(null));
    card.el.classList.toggle("edited", dials.some((d) => d.changed));   // the card's Reset shows
    if (isFx && demo.job != null) steerDemo();
  }
  // The FX demo playing: a dial turned reaches the running FX at once (control, its slidable opts), throttled, so a
  // drag is a stream, not a flood. One that cannot slide (a choice, a buffer size) starts the demo again with it, once,
  // when it has come to rest: a drag through its values is one restart, not one a step, each cut off by the next.
  let steerTimer = null, restartTimer = null;
  const SETTLE = 300;   // ms a dial that cannot slide is left alone before the demo starts again with it
  const slides = new Set(p.opts.filter((o) => o.slidable).map((o) => o.name));
  const sent = new Map();
  const moved = () => dials.some((d) => !slides.has(d.name) && sent.has(d.name) && sent.get(d.name) !== d.text());   // from what the demo started with
  function steerDemo() {
    if (moved()) {
      clearTimeout(restartTimer);
      restartTimer = setTimeout(() => {
        restartTimer = null;
        if (demo.job != null && moved()) { demo.onStop?.(); setTimeout(() => demo.onRun?.(), 320); }   // a fresh FX with the new setting, once the old one has faded
      }, SETTLE);
    }
    if (steerTimer) return;
    steerTimer = setTimeout(() => {
      steerTimer = null;
      if (demo.job == null || restartTimer) return;   // a restart on its way takes every setting with it
      const args = dials.filter((d) => slides.has(d.name)).map((d) => `${d.name}: ${d.text()}`).join(", ");
      if (args) hooks.run(`use_real_time\nuse_debug false\ncontrol get(:docs_fx), ${args}`, { quiet: true });
    }, 40);
  }
  update();

  const pad = el("div", "pg-pad");
  pad.tabIndex = 0;
  // the rack: Basic's modules (or All's groups), and at its right end the universal three
  const modules = el("div", "pg-modules");
  modules.append(basicLine, groups);
  pad.append(modules);
  // as a synth is laid out: its controls on top, the keys under them (with Play and Stop), then the code they make
  if (isFx && !PITCH_FX.has(p.key)) { keysWrap.hidden = true; octaves.hidden = true; }   // nothing to play: the sound is the input's, the keys (and their octaves) a pitch FX's
  face.append(pad, deckRow, keysWrap);   // the code the dials and keys make, under the keys, the width of the synth
  // the rack in the row with Play, Stop and Out when it fits there (its dials beside Out's: all the knobs together),
  // else on a line of its own above: tried in the row, and moved up if the row would run over
  // Tried in turn, the first that fits: the octaves, the rack and Out in the one row; the rack and Out there with the
  // octave buttons in a slim bar over the keys, − over the low end and + over the high, the keys still the full width
  // (a phone: every knob on one line); else the rack on a line above
  const [downKey, upKey] = [...octaves.children];
  const octaveBar = el("div", "pg-octave-bar");
  const flank = (on) => {
    if (keySide.isConnected) return;   // a synth's maximised card on a phone: the octave buttons are in keySide (pitchMode)
    if (on) { octaves.remove(); octaveBar.append(downKey, ...size, upKey); keysWrap.prepend(octaveBar); }   // above the middle of the keys
    else { octaveBar.remove(); octaves.append(downKey, upKey, ...size); left.appendChild(octaves); }
  };
  // Basic, for a synth: the row over the keys holds its opts, the pitch at its bottom left — the octave buttons and
  // the note — and release and amp at its bottom right; the synth's own knobs between them, or on a line above where
  // they do not fit. Pan is the full set's. All puts every opt back where the full set has it.
  const pitch = el("div", "pg-region pg-region-pitch");
  pitch.setAttribute("role", "group");
  pitch.appendChild(el("span", "pg-module-name", tr("Pitch")));
  // On a phone Basic is the same on every card, a synth's and an FX's: one row of knobs, its own and then Out's, and the
  // bar over the keys (octaveBar): − over the low end, the keyboard size switch, + over the high. So a synth has no
  // Pitch module there: its note is in Out.
  // On a synth's maximised phone card there is no room for a bar: keySide holds the size switch and the octave buttons,
  // at the start of the Pitch module, left of Note, or in the rack for a synth with no note opt (the noises). arrange()
  // puts whichever module holds it first in the last row.
  const keySide = el("div", "pg-key-side");
  keySide.setAttribute("role", "group"); keySide.setAttribute("aria-label", tr("Keyboard size and octave"));
  // The Pitch module is the same in Basic and in All (the maximised card), in the same place. The Out module next to it
  // holds release and amp in Basic, and amp and pan in All, where release goes back to the Envelope module.
  let pitchOn = "", pitchAt = "";   // pitchOn: "basic", "all" or "" (no Pitch module: an FX, a synth with no note opt, or Basic on a phone); pitchAt: the layout pitchMode last applied
  const byName = (n) => dials.find((d) => d.name === n);
  // In All, the rack's PITCH and OUT dials (detune, mix, …) move into the pitch and universal modules, so the card shows
  // one module of each name. Back in Basic, any of those dials that paintView hasn't put in the Basic row goes back to
  // its rack module.
  const homeIn = (box) => (box ? dials.filter((d) => !UNIVERSAL.includes(d.name) && box.contains(homes.get(d)?.row)) : []);
  const merged = () => homeIn(pitchBox).every((d) => d.root.parentNode === pitch) && homeIn(outBox).every((d) => d.root.parentNode === universal);
  const homeAgain = (d) => {   // put a dial back in its rack row, at the position it was created in
    const row = homes.get(d).row, after = dials.slice(dials.indexOf(d) + 1).find((x) => x.root.parentNode === row);
    row.insertBefore(d.root, after?.root ?? null);
  };
  function pitchMode(on) {
    const phoneSynth = !isFx && phone.matches, oneRow = phoneSynth && showBasic;
    const view = on && !oneRow ? (showBasic ? "basic" : "all") : "";
    const all = !isFx && !showBasic, phoneAll = phoneSynth && all;   // a phone in All: Pitch and Out are packed with the rack's modules
    const at = `${view} ${phoneSynth} ${all}`;
    if (at === pitchAt && (!all || merged())) return;   // (paintView moves every dial back to its rack row)
    pitchAt = at;
    if (!all) for (const [box, into] of [[pitchBox, pitch], [outBox, universal]]) for (const d of homeIn(box)) if (d.root.parentNode === into) homes.get(d).row.appendChild(d.root);
    pitchOn = view;
    if (phoneAll) {
      octaves.remove(); octaveBar.remove();
      keySide.append(...size, downKey, upKey);
      if (on) pitch.querySelector(":scope > .pg-module-name").after(keySide); else groups.prepend(keySide);
    } else keySide.remove();
    if (oneRow) {
      pitch.remove();
      universal.append(...CORE.map(byName).filter(Boolean).map((d) => d.root));
      byName("pan")?.root.remove();   // pan shows in All only
      universal.setAttribute("aria-label", byName("note") ? tr("Note, release and amp") : tr("Release and amp"));
    } else if (on) {
      if (!phoneSynth) { octaves.remove(); octaveBar.remove(); pitch.append(downKey, upKey, ...size); }
      pitch.setAttribute("aria-label", phoneSynth ? tr("Pitch") : tr("Octave and note"));
      pitch.append(...[byName("note")].filter(Boolean).map((d) => d.root));
      const out = showBasic ? ["release", "amp"] : ["amp", "pan"];
      universal.append(...out.map(byName).filter(Boolean).map((d) => d.root));
      if (showBasic) byName("pan")?.root.remove();   // pan shows in All only
      else { const rel = byName("release"); if (rel) homeAgain(rel); }   // back in the Envelope module, after sustain
      universal.setAttribute("aria-label", showBasic ? tr("Release and amp") : tr("Amp and pan"));
    } else {
      pitch.remove();
      if (!phoneSynth) octaves.append(downKey, upKey, ...size);
      universal.append(...UNIVERSAL.map(byName).filter(Boolean).map((d) => d.root));   // back in Out, in its order
      universal.setAttribute("aria-label", tr("Note, amp and pan"));
      const rel = byName("release");
      if (rel) (showBasic && basicNames.has("release") ? coreRegion : homes.get(rel).row).appendChild(rel.root);
    }
    if (all) {
      const ins = homeIn(pitchBox), outs = homeIn(outBox);
      if (on) { pitch.append(...ins.map((d) => d.root)); if (ins.length) pitchBox.hidden = true; }
      universal.append(...outs.map((d) => d.root)); if (outs.length) outBox.hidden = true;
    }
    // a phone in All: Pitch and Out go into groups, and arrange() packs them with the rack's modules
    if (phoneAll) { if (on) groups.prepend(pitch); groups.append(universal); deckRow.hidden = true; }
    else if (!isFx) { if (view) deckRow.prepend(pitch); deckRow.append(universal); deckRow.hidden = false; }
    else if (universal.parentNode !== deckRow) deckRow.append(universal);
    coreRegion.hidden = !coreRegion.querySelector(".dial");
  }
  // a module's knobs in one row where the room allows (the rack no taller than a knob), else in two
  // Plan the rack's rows for its width (rack.js packRack), with the modules in GROUPS order. Not on a phone: there
  // arrange() orders the modules and the CSS wraps them (style.css, "the instrument on a phone"). packRack plans for a
  // desktop width and keeps each module at its widest, so on a phone the panel would scroll sideways.
  const written = [...groups.children];
  const inOrder = () => written.every((m, i) => i === 0 || m.previousElementSibling === written[i - 1]);
  const pack = (row) => {
    face.classList.remove("pg-dense");
    if (!phone.matches) {
      if (row === groups && !inOrder()) for (const m of written) groups.appendChild(m);   // undo the order arrange() set on a phone
      return packRack(row, { width: pad.clientWidth });
    }
    arrange(row);
    // If the maximised phone card still scrolls, switch to smaller dials (style.css .pg-dense) and arrange again
    if (row === groups && !showBasic && face.classList.contains("fullscreen") && pad.scrollHeight > pad.clientHeight + 1) { face.classList.add("pg-dense"); arrange(row); }
  };
  const arrange = (row) => {
    for (const b of [...row.querySelectorAll(":scope > .pg-break")]) b.remove();   // remove row breaks left by an earlier arrange()
    for (const m of row.children) m.style.flex = "";
    setCols(true);
    // In All, each module's dials wrap across the screen (style.css). Balance the rows: seven dials as four and three,
    // not six and one
    for (const grid of row.querySelectorAll(".pg-dials")) {
      grid.style.maxWidth = grid.style.marginInline = "";
      const shown = [...grid.children].filter((d) => !d.hidden);
      if (showBasic || shown.length < 3 || grid.classList.contains("pg-env-grid")) continue;   // skip the Envelope's stage grid (stageGrid)
      const gap = parseFloat(getComputedStyle(grid).columnGap) || 0, each = Math.max(...shown.map((d) => d.offsetWidth)) + gap;
      if (shown.reduce((w, d) => w + d.offsetWidth + gap, -gap) <= grid.clientWidth) continue;   // they all fit in one row at their natural widths
      const rows = Math.ceil(shown.length / Math.max(1, Math.floor((grid.clientWidth + gap) / each)));
      if (rows > 1) { grid.style.maxWidth = `${Math.ceil(shown.length / rows) * each}px`; grid.style.marginInline = "auto"; }
    }
    // Then order the modules to make the rack as short as possible. cost() compares, in order: (1) total height, where
    // the empty area a module leaves in a taller row (Filter next to the Envelope's two rows of dials) counts as extra
    // height; (2) the number of rows holding one module with fewer than three dials; (3) how far the order is from
    // GROUPS order. The browser wraps the modules in the order we put them. With Pitch and Out there are at most eight
    // modules, so we try every permutation.
    if (row !== groups || showBasic) return;
    const mods = [keySide, pitch, ...written, universal].filter((m) => m.parentNode === groups && !m.hidden);   // in the preferred order: Pitch first, Out last
    if (mods.length < 2 || mods.length > 8) return;
    const keys = mods.findIndex((m) => m.contains(keySide));   // the module holding keySide must start the last row, above the left end of the keys
    // (keySide is narrow enough to fit at the end of any row, so we insert a .pg-break before it when needed, below)
    for (const m of mods) { m.style.flex = "none"; m.style.alignSelf = "flex-start"; }   // measure each module at its natural size, not stretched to its row's height
    const sizes = mods.map((m) => m.getBoundingClientRect());
    for (const m of mods) m.style.flex = m.style.alignSelf = "";
    const knobs = mods.map((m) => [...m.querySelectorAll(".dial, .choice")].filter((d) => !d.hidden).length);
    const room = groups.clientWidth + 0.5, gap = parseFloat(getComputedStyle(groups).columnGap) || 0;
    const cost = (order) => {
      const rows = [];
      let broken = 0;
      for (const i of order) {
        const last = rows.at(-1), fits = last && last.used + gap + sizes[i].width <= room;
        if (fits && i !== keys) { last.used += gap + sizes[i].width; last.mods.push(i); }
        else { if (fits) broken = gap; rows.push({ used: sizes[i].width, mods: [i] }); }   // the .pg-break is a zero-height flex line, which adds one row gap
      }
      if (keys >= 0 && rows.at(-1).mods[0] !== keys) return null;
      let height = broken, alone = 0, empty = 0, moved = 0;
      for (const r of rows) {
        const tall = Math.max(...r.mods.map((i) => sizes[i].height));
        height += tall;
        if (r.mods.length === 1 && knobs[r.mods[0]] < 3) alone++;
        for (const i of r.mods) empty += (tall - sizes[i].height) * sizes[i].width;
      }
      for (let a = 0; a < order.length; a++) for (let b = a + 1; b < order.length; b++) if (order[a] > order[b]) moved++;
      return Object.assign([Math.round(height + gap * rows.length + empty / room), alone, moved], { broken: broken > 0 });
    };
    const less = (x, y) => { for (let k = 0; k < x.length; k++) if (x[k] !== y[k]) return x[k] < y[k]; return false; };
    const orders = (a) => (a.length < 2 ? [a] : a.flatMap((x, i) => orders(a.filter((_, j) => j !== i)).map((o) => [x, ...o])));
    let best = null, low = null;
    for (const o of orders(mods.map((_, i) => i))) { const c = cost(o); if (c && (!low || less(c, low))) { low = c; best = o; } }
    if (!best) return;
    const order = best.map((i) => mods[i]);
    if (order.some((m, i) => i > 0 && m.previousElementSibling !== order[i - 1])) for (const m of order) groups.appendChild(m);
    if (low.broken) mods[keys].before(Object.assign(document.createElement("div"), { className: "pg-break" }));
  };
  const setCols = (one) => { for (const row of groups.querySelectorAll(".pg-dials")) { const n = row.querySelectorAll(":scope > .dial").length; row.style.setProperty("--cols", one || n <= 3 ? Math.max(1, n) : Math.ceil(n / 2)); } };

  function placeRack() {
    const had = [pad, octaves, keysWrap, deckRow].find((w) => w.contains(document.activeElement)) ? document.activeElement : null;
    // In is a module like the rest, and it sits in the same place in both views: at the head of the rack, whichever
    // rack is showing — Basic's line of the FX's own knobs, or All's grid. An FX with no keys has nothing else in the
    // row under All's rack, so that row goes.
    const small = phone.matches, oneRow = small && showBasic;   // a phone's Basic: In, if it has one, then one row of knobs
    if (!small) return oneRack(had);
    unpack();
    if (isFx && keysWrap.hidden && !oneRow) {
      const row = showBasic ? basicLine : groups;
      if (inputBox.parentNode !== row) row.prepend(inputBox);
      if (!showBasic) {
        deckRow.classList.remove("rack-in");
        face.insertBefore(pad, deckRow);   // the rack is the whole panel: it must be out of the row before that row goes
        deckRow.hidden = true;
        pack(groups);   // the rack fills the panel: plan its rows rather than letting them wrap
        if (had && document.activeElement !== had) had.focus({ preventScroll: true });
        return;
      }
      basicLine.hidden = false;   // paintView hid it before In moved in: an FX with no knobs of its own still has this line
      deckRow.hidden = false;
    } else if (isFx && (deckRow.hidden || inputBox.parentNode !== left)) { deckRow.hidden = false; left.appendChild(inputBox); }   // a synth has no In module: its empty box would sit in the row
    pitchMode(!isFx && !!byName("note"));
    pad.hidden = oneRow && coreRegion.hidden && spareRegion.hidden;   // no knobs of its own: Out has the row
    if (oneRow) {
      flank(true);
      deckRow.classList.remove("rack-in");
      universal.before(pad);   // beside Out, under In (style.css), each as much of the row as it has knobs
      for (const m of [pad, universal]) m.style.setProperty("--n", [...m.querySelectorAll(".dial")].filter((d) => !d.hidden).length);
      if (had && document.activeElement !== had) had.focus({ preventScroll: true });
      return;
    }
    if (pitchOn === "all" || (!isFx && !showBasic && phone.matches)) {   // All: the rack goes on its own line above; Pitch and Out stay in the row above the keys, except on a phone, where arrange() packs them with the modules
      deckRow.classList.remove("rack-in");
      face.insertBefore(pad, deckRow);
      pack(groups);
      if (had && document.activeElement !== had) had.focus({ preventScroll: true });
      return;
    }
    if (pitchOn === "basic") {
      deckRow.classList.add("rack-in");
      universal.before(pad);
      if (deckRow.scrollWidth > deckRow.clientWidth + 1) { deckRow.classList.remove("rack-in"); face.insertBefore(pad, deckRow); }   // the synth's own on a line above
      if (had && document.activeElement !== had) had.focus({ preventScroll: true });
      return;
    }
    const tryRow = (octavesHere) => {
      flank(!octavesHere);
      deckRow.classList.add("rack-in");
      universal.before(pad);
      return !face.classList.contains("fullscreen") && deckRow.scrollWidth <= deckRow.clientWidth + 1;
    };
    let placed = false;
    for (const one of [true, false]) { setCols(one); if (tryRow(true) || tryRow(false)) { placed = true; break; } }
    if (!placed) {
      deckRow.classList.remove("rack-in");
      flank(small);   // a phone's keys take them
      face.insertBefore(pad, deckRow);
      pack(showBasic ? basicLine : groups);   // the rack on its own line, with its rows planned for the full width
    }
    if (had && document.activeElement !== had) had.focus({ preventScroll: true });   // moved, a focused control loses its focus
  }
  // On a computer the whole instrument is one rack over its keys: In (an FX's), Pitch, the synth's own modules and
  // Out, in that order, in rows planned together (rack.js). Pitch holds the keys' octave buttons, with the note where
  // there is one, so an instrument with keys has it and one without does not.
  function oneRack(had) {
    const row = showBasic ? basicLine : groups;
    if (octaveBar.isConnected) flank(false);   // left over the keys by a phone's width
    pitchMode(!isFx && !!byName("note"));      // what Pitch and Out hold in this view
    face.classList.add("pg-one");
    deckRow.classList.remove("rack-in");
    face.insertBefore(pad, deckRow);
    if (row === groups && !inOrder()) for (const m of written) groups.appendChild(m);   // undo the order arrange() set on a phone
    const keyed = !keysWrap.hidden;
    if (keyed) {
      octaves.append(downKey, ...size, upKey);
      pitch.querySelector(":scope > .pg-module-name").after(octaves);
      if (!pitchOn) pitch.setAttribute("aria-label", tr("Pitch"));
    }
    if (keyed || pitchOn) row.prepend(pitch); else pitch.remove();
    if (isFx) row.prepend(inputBox);
    row.append(universal);
    basicLine.hidden = !showBasic;
    pad.hidden = false;
    deckRow.hidden = true;
    // A rack with room to spare grows into it, knobs, names and all, by up to GROW; what is left after that the
    // modules spread into.
    basicLine.style.zoom = groups.style.zoom = "";
    const rows = packRack(row, { width: pad.clientWidth });
    const grow = Math.min(GROW, pad.clientWidth / (rows?.need || pad.clientWidth), (innerHeight * TALL) / Math.max(1, row.offsetHeight));
    if (grow > 1.02) row.style.zoom = String(Math.floor(grow * 100) / 100);
    if (had && document.activeElement !== had) had.focus({ preventScroll: true });   // moved, a focused control loses its focus
    makeRoom();   // the rack as planned may be taller than the one the pane was sized for
  }
  // Opened out in a pane shorter than it is, the page makes the pane the room it is short of, where it can
  // (main.js room), and gives back what it turns out not to need; it is put back when the instrument is (maximised).
  function makeRoom() {
    if (!card.el.classList.contains("qs-max") || card.el.classList.contains("qs-max-screen")) return;
    // what the face holds against what it has: more (it scrolls) or less (the pane was made taller than is now needed)
    const last = [...face.children].filter((c) => !c.hidden && c.offsetParent).pop();
    if (!last) return;
    const spare = face.getBoundingClientRect().bottom - parseFloat(getComputedStyle(face).paddingBottom) - last.getBoundingClientRect().bottom;
    hooks.room?.(face.scrollHeight > face.clientHeight ? face.scrollHeight - face.clientHeight : -spare);
  }
  // a phone's width after a computer's: the modules as the plan left them, let go
  function unpack() {
    if (!face.classList.contains("pg-one")) return;
    face.classList.remove("pg-one");
    for (const b of face.querySelectorAll(".pg-break")) b.remove();
    for (const m of face.querySelectorAll(".pg-group, .pg-region, .pg-universal")) { m.style.flex = m.style.maxWidth = ""; if (!m.matches(".pg-group")) m.style.removeProperty("--cols"); }
    octaves.append(downKey, upKey, ...size); left.appendChild(octaves);
    pitchAt = "";   // pitchMode puts Pitch and Out back where a phone has them
  }
  placeRack.width = 0;
  new ResizeObserver(() => { const w = face.clientWidth; if (w && Math.abs(w - placeRack.width) > 1) { placeRack.width = w; requestAnimationFrame(placeRack); } }).observe(face);
  // the piano's keys take no focus (their mousedown is stopped, so the editor keeps its caret);
  // a click on the instrument still has to bring the QWERTY keys here, or a-w-s-e-d type into the code
  for (const w of [keysWrap, deckRow, cardFoot]) w.addEventListener("pointerdown", (e) => { if (!e.target.closest(".dial")) pad.focus({ preventScroll: true }); });
  // and a press there (Play, Stop, the octave buttons) takes no focus of its own: Safari, which does not focus a pressed
  // button, would hand it to the page around the instrument, and the QWERTY keys with it
  for (const w of [deckRow, cardFoot, keysWrap]) w.addEventListener("mousedown", (e) => { if (!e.target.closest(".dial")) e.preventDefault(); });   // pointerdown: the piano cancels its keys' (ui/piano.js), so no mousedown follows

  const keyHandler = (e) => {
    if (e.metaKey || e.ctrlKey || e.altKey || e.target.closest("input, textarea, .cm-editor")) return;   // a dial keeps only its arrows (it stops them); every other key is the instrument's, whatever in it has focus
    const i = KEYS.indexOf(e.key.toLowerCase());
    if (i >= 0 && !e.repeat) { playKey(base + i); e.preventDefault(); }
    else if (e.key === "z") shiftOctave(-12);
    else if (e.key === "x") shiftOctave(12);
    else if (e.key === " ") { toggleDemo(); e.preventDefault(); }
  };
  return { face: card.el, keyHandler };
}

// ── The pane ──────────────────────────────────────────────────────────────

/**
 * @param root element to fill
 * @param ref { lang, synths, fx, samples, examples, support } reference data; support is runtime-support.json, or null
 * @param hooks { run(code) → Promise<job>, stop(job), insert(code), dragInsert(button, what), copy(code), playSample(name) }
 */
export function createDocs(root, ref, hooks) {
  const saved = store.get(PLACE_KEY);
  const place = saved && SECTIONS.some(([id]) => id === saved.section) ? saved : { section: SECTIONS[0][0], key: null };
  // "web" for what the web build never has, "runtime" for what the runtime lacks yet
  const supportOf = (key) => (ref.support?.notOnWeb.includes(key) ? "web" : ref.support?.missing.includes(key) ? "runtime" : null);
  // what the web build says of a function it does not have: never (a browser cannot), or not yet, and why
  const webNote = (key) => { const w = ref.support?.why?.[key]; return w ? (w.kind === "never" ? tr("Never on the web: %1.", w.reason) : tr("Not on the web yet: %1.", w.reason)) : tr("Not in the web build."); };
  const playingJobs = new Map(); // job → reset the button
  let keyHandler = null;

  root.textContent = "";
  root.classList.add("docs");
  const head = el("div", "tabs-head docs-head");
  const tabs = el("div", "seg docs-tabs");
  head.append(tabs);
  const body = el("div", "docs-body");
  // native's list column: its filter on top, then the section's pages (ui/submenu.js)
  const menu = createSubmenu({ label: tr("Contents"), filter: tr("Filter…"), sheet: true, onPick: (key) => open(place.section, key), onFilter: (n) => announce(trn("%1 topic", "%1 topics", n), false, Announcement.Navigation) });   // native's count as the filter is typed
  const content = el("div", "docs-content");
  body.append(menu.el, content);
  // the synth or FX picker button in a narrow pane (renderInstrument); the menu's fold event keeps its aria-expanded and .open in step
  let picker = null;
  menu.el.addEventListener("fold", (e) => { picker?.setAttribute("aria-expanded", String(e.detail.open)); picker?.classList.toggle("open", e.detail.open); });
  root.append(head, body);

  for (const [id, title] of SECTIONS) {
    tabs.appendChild(button("", title, () => show(id)));
  }

  // ── Snippets: the code card (ui/card.js), named for the heading above it, numbered within its section ──
  const deck = createDeck({ play: (code, opts) => hooks.play?.(code, opts) ?? hooks.run(code), stopRun: hooks.stopRun, scopeFrame: hooks.scopeFrame, kept: hooks.kept }, root, "docs");
  const counts = new Map();
  function snippet(page, code, { runnable = true } = {}) {
    let h = page.lastElementChild;
    while (h && !/^H[1-4]$/.test(h.tagName)) h = h.previousElementSibling;
    const section = h?.textContent.trim().replace(/\s+/g, " ") ?? tr("Example");
    const n = (counts.get(section) ?? 0) + 1; counts.set(section, n);
    return deck.add(createCard({ title: n > 1 ? `${section} · ${n}` : section, code, key: `${place.section}/${place.key}/${section}/${n}`, actions: ["edit", "reset", "copy", "insert", "drag"], hooks, playable: runnable })).el;
  }

  // ── Lists ──

  function items(section) {
    switch (section) {
      case "synths": case "fx": {
        // a program's own synths (load_synthdef, their metadata: synth-meta.js) first, under their own heading
        const all = ref[section].pages.map((p) => ({ key: p.key, title: p.user ? p.title : displayName(p), user: !!p.user })).sort((a, b) => a.key.localeCompare(b.key));
        const mine = all.filter((i) => i.user);
        return mine.length ? [{ group: tr("Your synths") }, ...mine, { group: tr("Sonic Pi's") }, ...all.filter((i) => !i.user)] : all;
      }
      case "samples": return ref.samples.groups.map((g) => ({ key: g.title, title: g.title }));
      case "lang": return ref.lang.pages.map((p) => ({ key: p.key, title: p.key, absent: !!supportOf(p.key) }));
      default: return [];
    }
  }

  function renderList() {
    menu.set(items(place.section).map((it) => it.group ? { group: it.group } : { key: it.key, title: it.title, sub: !!it.depth, absent: !!it.absent, hint: it.absent ? tr("Not in the web runtime yet") : null }));
    menu.active(place.key);
  }

  async function show(section, key = null) {
    deck.detach(); counts.clear();   // the page's cards are about to be replaced
    place.section = section;
    [...tabs.children].forEach((b, i) => { const on = SECTIONS[i][0] === section; b.classList.toggle("active", on); b.setAttribute("aria-pressed", String(on)); });
    if (menu.search) menu.search.placeholder = tr("Filter %1…", SECTIONS.find(([id]) => id === section)?.[1] ?? "");
    const all = items(section).filter((i) => !i.group);
    const target = key && all.some((i) => i.key === key) ? key : (place.section === section && all.some((i) => i.key === place.key) ? place.key : all[0]?.key);
    await open(section, target);
  }

  // Picking a page rebuilds the list and the page, and what had focus with them: as native's tutorial pane
  // (restoreFocusAfterBuild, announcePage), focus goes back where it was — the page now lit in the list, or the new
  // page's heading when it came from a link on the page — and the page's title is said.
  async function open(section, key) {
    const had = root.contains(document.activeElement) ? document.activeElement : null;
    const fromList = !!had && menu.list.contains(had), fromPage = !!had && content.contains(had);
    // Moving to another synth or FX stops the one playing: its card is going, and a demo left sounding under a page
    // that no longer shows it can only be stopped from the bar. The same page re-rendered (a dial turned, a resize)
    // keeps playing — the deck adopts the new card by its key.
    if (place.section !== section || place.key !== key) deck.stop();
    place.section = section;
    place.key = key;
    store.set(PLACE_KEY, place);
    if (keyHandler) { root.removeEventListener("keydown", keyHandler); keyHandler = null; }
    renderList();
    content.textContent = "";
    content.scrollTop = 0;
    const page = el("article", "sp-doc");
    content.appendChild(page);
    if (section === "synths" || section === "fx") renderInstrument(page, section, key);
    else if (section === "samples") renderSamples(page, key);
    else if (section === "lang") renderLang(page, key);
    if (!had || place.key !== key) return;   // not the player's pick (a restore, a link), or overtaken by another
    const title = items(section).find((i) => i.key === key)?.title ?? key;
    if (fromList) menu.node(key)?.focus({ preventScroll: true });
    else if (fromPage) { const h = page.querySelector("h1, h2"); if (h) { h.tabIndex = -1; h.focus(); } }
    if (fromList || fromPage) announce(title, false, Announcement.Navigation);
  }

  function renderLang(page, key) {
    const p = ref.lang.pages.find((x) => x.key === key);
    if (!p) return;
    page.appendChild(el("h1", "", p.key));
    const support = supportOf(p.key);
    if (support) {
      const note = el("p", "doc-unsupported");
      if (support === "web") note.textContent = webNote(p.key);
      else note.append(tr("Not in the web runtime yet."), " ", Object.assign(el("a", "", tr("See what the runtime does in the spec browser.")), { href: "specs.html" }));
      page.appendChild(note);
    }
    // the summary leads, when it came in at the end of its line; then how it is called, unless that is only its name again
    const summary = el("p", "doc-summary");
    summary.appendChild(el("span", "", p.summary));
    if (p.introduced) summary.appendChild(el("span", "doc-meta", tr("Introduced in v%1", String(p.introduced).replace(/^v/, ""))));   // the data says "v4.0" already
    page.appendChild(summary);
    if (String(p.usage).trim() !== p.key) {
      const usage = el("div", "doc-usage");
      usage.appendChild(renderCode(p.usage));
      page.appendChild(usage);
    }
    page.insertAdjacentHTML("beforeend", p.doc_html);
    if (p.examples?.length) {
      page.appendChild(el("h2", "", tr("Examples")));
      for (const ex of p.examples) page.appendChild(snippet(page, ex.code, { runnable: ex.runnable }));
    }
  }

  function renderSamples(page, key) {
    const g = ref.samples.groups.find((x) => x.title === key);
    if (!g) return;
    page.appendChild(el("h1", "", g.title));
    const grid = el("div", "sample-grid");
    // what every name in the group starts with, up to an underscore (":drum_"): said in each row, dimmed, so the
    // part that tells them apart is what is read
    let shared = g.samples[0] ?? "";
    for (const s of g.samples) while (!s.startsWith(shared)) shared = shared.slice(0, -1);
    shared = g.samples.length > 1 ? shared.slice(0, shared.lastIndexOf("_") + 1) : "";
    for (const s of g.samples) {
      const row = el("div", "sample-row");
      // its button says it is loading until the sample is in (a first play fetches it): a wait worth showing only (style.css)
      const preview = () => {
        if (play.classList.contains("loading")) return;
        play.classList.add("loading");
        play.setAttribute("aria-busy", "true");
        Promise.resolve(hooks.playSample(s)).finally(() => { play.classList.remove("loading"); play.removeAttribute("aria-busy"); });
      };
      const play = button("sp-mini-btn sp-mini-icon", "", preview);
      play.innerHTML = icon("player-play");
      play.title = `sample :${s}`;
      // the row is the sample's name alone (the page is a list of samples: "sample" on every row told nothing, and
      // pushed the names out of a narrow pane); Insert puts the whole call in the code
      const code = renderCode(`:${s}`), name = code.querySelector(".sp-symbol") ?? code;
      if (shared.length >= 2) { name.textContent = s.slice(shared.length); name.prepend(el("span", "sample-dim", `:${shared}`)); }
      const insert = button("sp-mini-btn sample-insert", "", () => hooks.insert(`sample :${s}`));
      insert.innerHTML = icon("plus");
      insert.setAttribute("aria-label", tr("Insert"));
      insert.title = tr("Insert sample :%1 into the code", s);
      hooks.dragInsert?.(insert, () => ({ code: `sample :${s}` }));
      row.append(play, code, insert);
      // the whole row plays it, a bigger target than its button: all but Insert, and a selection being made in it
      row.addEventListener("click", (e) => { if (!e.target.closest("button") && !String(getSelection()).trim()) preview(); });
      grid.appendChild(row);
    }
    page.appendChild(grid);
  }

  // ── The instrument page, laid out as native's: the faceplate of dials, the
  // program they make, the transport and keyboard, every opt with its
  // default; then the description and each opt's own doc ──


  function renderInstrument(page, section, key) {
    const p = ref[section].pages.find((x) => x.key === key);
    if (!p) return;
    const isFx = section === "fx";
    const inst = createInstrument(p, isFx, hooks, deck, { fit: true });   // its keys fitted to the pane, as the home page's are
    page.appendChild(inst.face);
    // In a narrow pane the card's title is a button that opens the synth or FX list (style.css .pg-pick), as the
    // strip's chip does, and the chip is then hidden so the card starts at the top. A tap on the button while the list
    // is open only closes it: fold.js already closes the list on any tap outside the strip, so the click must not
    // toggle it open again.
    const head = inst.face.querySelector(":scope > .qs-card-head");
    if (head) {
      const name = head.querySelector(".qs-card-title")?.textContent ?? displayName(p);
      picker = el("button", "pg-pick");
      picker.type = "button";
      picker.innerHTML = `<span></span><svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.5" stroke-linecap="butt" stroke-linejoin="miter" stroke-miterlimit="2" aria-hidden="true"><path d="M6 9l6 6l6 -6"/></svg>`;
      picker.firstChild.textContent = name;
      picker.setAttribute("aria-label", isFx ? tr("%1: choose another FX", name) : tr("%1: choose another synth", name));
      picker.setAttribute("aria-expanded", "false");
      let wasOpen = false;
      picker.addEventListener("pointerdown", () => { wasOpen = menu.el.classList.contains("open"); });
      picker.addEventListener("click", () => { if (!wasOpen) menu.el.toggleFold(); wasOpen = false; });
      head.prepend(picker);
    }
    keyHandler = inst.keyHandler;
    root.addEventListener("keydown", keyHandler);
    const doc = el("div", "pg-doc");
    doc.innerHTML = p.doc_html;
    // native's docs sometimes give an example a paragraph a line (<p><code>line</code></p> …): the run is one
    // program, so it becomes one card, as every other example on the page is
    for (const first of [...doc.children]) {
      if (first.parentNode !== doc || !isCodeLine(first)) continue;   // still in the page, not merged into a card already
      const run = [first];
      while (run.at(-1).nextElementSibling && isCodeLine(run.at(-1).nextElementSibling)) run.push(run.at(-1).nextElementSibling);
      if (run.length < 2) continue;
      const code = run.map((e) => e.textContent.replace(/^\n|\n$/g, "")).join("\n");
      const holder = el("div");
      first.before(holder);
      run.forEach((e) => e.remove());
      holder.replaceWith(snippet(doc, code, { runnable: true }));
    }

    page.append(doc);   // the dials say each opt and its default (their tooltips); the detail is below

    page.appendChild(el("div", "pg-subhead", tr("Opts in detail")));
    const grid = el("div", "opt-grid");
    for (const o of p.opts) {
      const card = el("div", "opt-card");
      card.id = `opt-${o.name}`;
      const range = o.options ? o.options.join(", ") : typeof o.min === "number" ? `${o.min} … ${o.max}` : "";
      card.innerHTML = `<div class="opt-name"><code>${escapeHTML(o.name)}:</code>${o.slidable ? ` <span class="opt-slidable">${escapeHTML(tr("slidable"))}</span>` : ""}</div>`
        + `<div class="opt-default">${escapeHTML(tr("Default:"))} <code>${escapeHTML(o.default ?? tr("none"))}</code>${range ? ` · ${escapeHTML(tr("Range:"))} <code>${escapeHTML(range)}</code>` : ""}</div>`
        + `<p>${optDocHTML(o.doc)}</p>`;
      grid.appendChild(card);
    }
    // in a narrow pane an opt is a line and the start of its words (style.css): a tap opens the rest, and shuts it
    grid.addEventListener("click", (e) => { if (!e.target.closest("a, button") && !String(getSelection()).trim()) e.target.closest(".opt-card")?.classList.toggle("open"); });
    page.appendChild(grid);
  }

  /** Opens the docs for a word from the editor: a synth, an FX, a function, a sample. */
  function showFor(word, hint = null) {
    const bare = word.replace(/^:/, "");
    const has = (s) => (s === "lang" ? ref.lang.pages.some((p) => p.key === bare) : ref[s].pages?.some((p) => p.key === bare));
    const order = hint ? [hint, "synths", "fx", "lang"] : word.startsWith(":") ? ["synths", "fx", "lang"] : ["lang", "synths", "fx"];
    for (const s of order) if (has(s)) return show(s, bare), true;
    const g = ref.samples.groups.find((x) => x.samples.includes(bare));
    if (g) return show("samples", g.title), true;
    return false;
  }

  show(place.section, place.key);

  return {
    show,
    showFor,
    /** The synths have changed (a program loaded one of its own): the list says so, if it is showing them. */
    refreshList() { if (place.section === "synths") renderList(); },
    /** The session's live jobs: a sample's play button whose job has finished rests again. */
    jobs(live) {
      for (const [job, reset] of playingJobs) {
        if (!live.includes(job)) { playingJobs.delete(job); reset(); }
      }
    },
    error: (r, explain) => deck.error(r, explain),
    flashLines: (job, lines, joined) => deck.flashLines(job, lines, joined), setHeld: (entries) => deck.setHeld(entries),
    look: (job, look) => deck.look(job, look),
    release: (job) => deck.release(job),
    get playing() { return deck.playing; },
    runs: (live) => deck.runs(live),
    owns: (job) => deck.owns(job),
    record: (r) => deck.record(r),
    get starting() { return deck.starting; },
  };
}
