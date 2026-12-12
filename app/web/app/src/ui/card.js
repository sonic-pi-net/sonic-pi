// SPDX-License-Identifier: AGPL-3.0-or-later
// The code card: one component for every short program the GUI shows — the quickstart pane's cards, the docs'
// and the app tutorial's snippets, the site's examples and hero, the web tutorial's blocks. Native's quickstart
// card (widgets/quickstart) and sonic-pi.net's: a title bar with its actions, the code, then the blurb beside
// the scope that is the play control (the transport disc with the stereo rings drawn round it).
//
//   const card = createCard({ title, code, blurb, key, actions: ["copy", "insert", "drag"], hooks, root });
//   deck.add(card);            // a deck (./deck.js) plays it: one card at a time, on a scope slot of its own
//   parent.append(card.el);
//
// The code shows as a still block until Edit is pressed, when an editor takes its place (a page of hundreds of
// cards stays quick): edit a number, play it again. The block is the editor's own tree of elements and token
// classes (highlight.js renderLines), so the two lay out alike and nothing moves on the toggle. With `remember`,
// an edit outlives a reload until Reset. Play runs the code as a job of the card's; pressed again it runs it
// again, so a live loop takes the new code; Stop ends every job the card started and nothing else (./deck.js).
// The line a sound came from flashes, as the editor's do. An error in the program shows in the footer, as the
// app's error strip. Every colour is the theme's; the sizes take the --qs-code-size and --qs-title-size tokens,
// so a pane sets its own (style.css, site.css).
import { EditorView, keymap, Decoration } from "@codemirror/view";
import { EditorState, Prec } from "@codemirror/state";
import { defaultKeymap, history, historyKeymap, indentLess } from "@codemirror/commands";
import { indentUnit } from "@codemirror/language";
import { highlighting } from "../highlight.js";
import { renderLines } from "../highlight.js";
import { loopScopeField, setLoopScopes, loopScopeCanvas, newlineAndIndent, indentLinesToDepth, reindentBuffer } from "../editor.js";
import { LoopScopeState, drawLoopScope, SCROLL_WINDOW, SWEEP_WINDOW, SWEEP_SEARCH } from "../loopscope.js";
import { css, colour, blend, cssColour } from "../theme.js";
import { createEventStrip } from "./strip.js";
import { loopName } from "../loop-name.js";
import { hangColumn, keepSpans } from "../hang.js";
import { FLASH_EASING, FLASH_HOLD_MS, codeSpan } from "../flash.js";
import { cardKick } from "../run-kick.js";
import { lookSpan, lookHold, lookLight } from "../look-spans.js";
import { carry, carryNothing } from "../drop-preview.js";
import { TRANSPORT, TRANSPORT_STOP, SIZE_LABELS, MAX_LABELS, sizeOf } from "./card-html.js";

const MAX_TIPS = { max: "Fill the pane with this card.", min: "Put this card back in its place." };

// The classes CodeMirror puts on an editor in a root (its base theme's, the highlighter's): a still block wears
// them too, so CodeMirror's own rules lay both out alike. Asked once per root, of a throwaway editor, which
// also mounts CodeMirror's styles there before any block shows.
const cmClasses = new WeakMap();
// Where a card's code wraps (card.css .flip), the rows after a line's first start under its call's first argument,
// and an option stays on a row with its value (hang.js). For that each line carries the column, as --hang, and each
// option with its value is an element of class sp-keep: in the still block (hangLines) and in the editor (hanging)
// alike.
function hangLines(block) {
  for (const line of block.querySelectorAll(".cm-line")) {
    const text = line.textContent;
    if (!text) continue;
    line.style.setProperty("--hang", hangColumn(text));
    for (const [from, to] of keepSpans(text)) {
      const stretch = document.createRange(), walk = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
      let at = 0, set = 0;
      for (let n = walk.nextNode(); n && set !== 3; n = walk.nextNode()) {
        const end = at + n.data.length;
        if (!(set & 1) && from < end) { stretch.setStart(n, from - at); set |= 1; }
        if (!(set & 2) && to <= end) { stretch.setEnd(n, to - at); set |= 2; }
        at = end;
      }
      if (set !== 3) continue;
      // a stretch that starts or ends at a token's edge takes the token's whole element, not the text in it
      const first = stretch.startContainer, last = stretch.endContainer;
      if (stretch.startOffset === 0 && first.parentNode !== line && !first.previousSibling) stretch.setStartBefore(first.parentNode);
      if (stretch.endOffset === last.data.length && last.parentNode !== line && !last.nextSibling) stretch.setEndAfter(last.parentNode);
      const keep = document.createElement("span");
      keep.className = "sp-keep";
      try { stretch.surroundContents(keep); } catch { /* it ends inside a token: that option wraps as any text does */ }
    }
  }
}
const keepMark = Decoration.mark({ class: "sp-keep" });
// the lowest precedence: the highlighter's token elements go inside an option's, which is then one box
const hanging = Prec.lowest(EditorView.decorations.compute(["doc"], (state) => {
  const marks = [];
  for (let n = 1; n <= state.doc.lines; n++) {
    const line = state.doc.line(n);
    if (!line.length) continue;
    marks.push(Decoration.line({ attributes: { style: `--hang: ${hangColumn(line.text, state.tabSize)}` } }).range(line.from));
    for (const [from, to] of keepSpans(line.text)) marks.push(keepMark.range(line.from + from, line.from + to));
  }
  return Decoration.set(marks, true);
}));

function editorClasses(root) {
  let classes = cmClasses.get(root);
  if (!classes) {
    const probe = new EditorView({ state: EditorState.create({ doc: "", extensions: [highlighting] }), root });
    classes = [...probe.dom.classList].filter((c) => c !== "cm-editor");
    probe.destroy();
    cmClasses.set(root, classes);
  }
  return classes;
}

const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };
const store = {
  get: (k) => { try { return localStorage.getItem(k); } catch { return null; } },
  set: (k, v) => { try { v == null ? localStorage.removeItem(k) : localStorage.setItem(k, v); } catch {} },
};

import { icon, paths } from "../icons.js";   // the cards' action glyphs, from the one registry

// native's transportRing: the disc, and the glyph cut out of it
export { TRANSPORT, TRANSPORT_STOP } from "./card-html.js";   // the one Play and Stop, the build's cards' too

// native's CardScope (widgets/cardscope.h), to the same proportions, on a scope slot of the card's own as
// native's is; gain is its setDrive's default
const RING = { radius: 0.42, step: 0.12, swing: 0.04, stroke: 0.028, idle: 0.22, gain: 1, points: 256 };   // step: a second ring's way in (native: 0.42 and 0.3)

// A row's code as a range of its text: its first character to its last (../flash.js codeSpan). One Range, set to
// each row asked about: a live Range is kept up to date by the browser on every change to the page, so one made
// for every flash and left to the collector taxed every change until it went (editor.js codeRange).
let probe = null, rowProbe = null;   // rowProbe: the same for rowsOf, set to each text node of a row in turn
// every card's lit lines' code (createCard's litFor): StaticRanges, which cost nothing once made
const litText = typeof CSS !== "undefined" && CSS.highlights && typeof Highlight === "function" ? new Highlight() : null;
if (litText) CSS.highlights.set("sp-lit", litText);
function codeRange(row) {
  const span = codeSpan(row.textContent);
  return span && textRange(row, span);
}
// characters span[0] to span[1] of a row's text, as that Range
function textRange(row, span) {
  const range = (probe ??= document.createRange()), walk = document.createTreeWalker(row, NodeFilter.SHOW_TEXT);
  let at = 0, set = 0;
  for (let n = walk.nextNode(); n && set !== 3; n = walk.nextNode()) {
    const end = at + n.data.length;
    if (!(set & 1) && span[0] < end) { range.setStart(n, span[0] - at); set |= 1; }
    if (!(set & 2) && span[1] <= end) { range.setEnd(n, span[1] - at); set |= 2; }
    at = end;
  }
  return set === 3 ? range : null;
}

/**
 * The card's rings: the waveform wrapped around a circle on each transport control — the left channel round
 * Play, the right round Stop — each radius swinging with the signal. Idle rings settle back to faint circles,
 * and hover lights the one under the pointer.
 * @param scopes  [{ box, canvas, channels }] in channel order: the left channel's, the right's. A scope may draw
 *                more than one channel (channels: [0, 1]), each ring a step further in — the bar's stop has both.
 * @param o.colours  { accent, accentInner, idle } in place of the theme's
 * @param o.gain     the signal's multiplier before it bends the ring (a small ring wants more)
 * @param o.swing    how far a full-scale signal bends the ring, as a share of the side (native: 0.04)
 */
export function cardRings(scopes, { colours = null, gain = RING.gain, swing = RING.swing } = {}) {
  const reduceMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
  let live = false, raf = 0, bufs = null, read = null;
  const lit = scopes.map(() => false);

  const ring = (canvas, samples, stroke, alpha, baseR = RING.radius) => {
    const ctx = canvas.getContext("2d");
    const side = canvas.width, c = side / 2, radius = baseR * side, amp = swing * side;
    ctx.strokeStyle = stroke;
    ctx.globalAlpha = alpha;
    ctx.lineWidth = RING.stroke * side;
    ctx.lineCap = ctx.lineJoin = "round";
    ctx.beginPath();
    if (!samples) ctx.arc(c, c, radius, 0, 2 * Math.PI);
    else {
      const n = samples.length, step = Math.max(1, Math.floor(n / RING.points));   // a ring this size needs no more points than this
      for (let i = 0; i <= n; i += step) {
        const theta = ((i % n) / n) * 2 * Math.PI;
        const r = radius + Math.max(-1, Math.min(1, samples[i % n] * gain)) * amp;
        const x = c + r * Math.cos(theta), y = c + r * Math.sin(theta);
        if (i === 0) ctx.moveTo(x, y); else ctx.lineTo(x, y);
      }
    }
    ctx.stroke();
    ctx.globalAlpha = 1;
  };

  function paint(samples) {
    const dpr = window.devicePixelRatio || 1;
    scopes.forEach(({ box, canvas, channels }, k) => {
      channels ??= [k];   // one ring, its own channel, unless the scope names its channels
      const side = Math.round((box.clientWidth || 92) * dpr);
      if (side && canvas.width !== side) canvas.width = canvas.height = side;
      if (!canvas.width) return;
      // native: the rings rest in the foreground colour and take the accent once they are live; a second ring, a step in, in the accent's softer half
      const accent = live || lit[k];
      canvas.getContext("2d").clearRect(0, 0, side, side);
      channels.forEach((ch, j) => {
        const stroke = !accent ? (colours?.idle ?? css("Foreground")) : j === 0 ? (colours?.accent ?? css("HighlightedBackground")) : (colours?.accentInner ?? cssColour(blend(colour("Foreground"), colour("HighlightedBackground"), 0.5)));
        ring(canvas, samples?.[ch], stroke, accent ? 1 : RING.idle, RING.radius - RING.step * j);
      });
    });
  }

  let drawn = null;   // the last frame's write position: the same frame again is not drawn again
  function frame() {
    if (!live) return;
    const f = read?.();
    if (f && f.writePosition != null && f.writePosition === drawn) { raf = requestAnimationFrame(frame); return; }
    drawn = f?.writePosition ?? null;
    if (f) {
      const { interleaved, channels, frames } = f;
      const want = Math.max(2, ...scopes.map((s) => (s.channels ?? []).length ? Math.max(...s.channels) + 1 : scopes.length));
      if (bufs?.[0].length !== frames || bufs.length !== want) bufs = Array.from({ length: want }, () => new Float32Array(frames));
      for (let i = 0; i < frames; i++) bufs.forEach((b, k) => { b[i] = interleaved[i * channels + Math.min(k, channels - 1)]; });
      paint(bufs);
    } else paint(null);
    raf = requestAnimationFrame(frame);
  }

  return {
    /** Play: the rings follow the card's own scope stream, readFrame() giving its newest frames. */
    play(readFrame) {
      read = readFrame;
      live = true;
      cancelAnimationFrame(raf);
      if (read && !reduceMotion.matches) raf = requestAnimationFrame(frame);   // under reduced motion the rings light up but stay still
      else paint(null);
    },
    stop() {
      live = false;
      cancelAnimationFrame(raf);
      paint(null);
    },
    /** The ring round scope k lit (hover, focus) or not. */
    hover(k, on) {
      lit[k] = on;
      if (!live) paint(null);
    },
    repaint: () => paint(null),
  };
}

/**
 * The transport: Play and Stop, each a disc in a scope box with the card's rings drawn round it once it plays (the
 * left channel round Play, the right round Stop) — the quickstart card's, and the live synth's on a docs page.
 * At rest a box's ring is CSS (card.css .qs-scope::before): a page of hundreds makes no canvas until one plays.
 *   const t = createTransport({ onRun, onStop }); host.append(t.el); t.setPlaying(true, readFrame)
 */
export function createTransport({ onRun = null, onStop = null, onPress = false } = {}) {
  const transport = el("div", "qs-transport");
  const scope = (cls) => ({ box: el("div", `qs-scope ${cls}`), canvas: null });
  const left = scope("qs-scope-play"), right = scope("qs-scope-stop");
  const run = el("button", "qs-run");
  run.type = "button";
  run.title = "Play this card";   // native's CodeCard
  run.innerHTML = `${TRANSPORT}<span class="sr-only">Play</span>`;
  // onPress (an instrument's, beside its keys): Play and Stop act as the pointer goes down, as a key does, not when it
  // comes up; a click from the keyboard (Enter, Space) still acts, and the press's own click is not taken twice
  const act = (b, fn) => {
    let pressed = false;
    if (onPress) b.addEventListener("pointerdown", (e) => { if (e.button > 0 || b.disabled) return; pressed = true; fn?.(); });
    b.addEventListener("click", (e) => { if (pressed && e.detail > 0) { pressed = false; return; } pressed = false; fn?.(); });
  };
  act(run, () => onRun?.());
  left.box.appendChild(run);
  const halt = el("button", "qs-run qs-stop");
  halt.type = "button";
  halt.title = "Stop this card.";
  halt.innerHTML = `${TRANSPORT_STOP}<span class="sr-only">Stop</span>`;
  halt.disabled = true;
  act(halt, () => onStop?.());
  right.box.appendChild(halt);
  transport.append(left.box, right.box);
  let rings = null;
  return {
    el: transport, run, halt,
    get rings() { return rings; },
    /** Waiting on the engine (it is starting, or a synthdef or a sample the program names is loading): an arc goes
     *  round the play button until the run has started, and a screen reader is told it is busy. */
    setBusy(on) { transport.classList.toggle("busy", on); if (on) run.setAttribute("aria-busy", "true"); else run.removeAttribute("aria-busy"); },
    /** Playing or not: Stop live, the rings following readFrame() (the run's scope stream) while it plays. */
    setPlaying(on, readFrame = null) {
      transport.classList.toggle("playing", on);
      halt.disabled = !on;
      if (on && !rings) {
        for (const s of [left, right]) { s.canvas = el("canvas", "qs-rings"); s.canvas.setAttribute("aria-hidden", "true"); s.box.prepend(s.canvas); }
        rings = cardRings([left, right]);
      }
      if (on) rings.play(readFrame); else rings?.stop();
    },
    /** Off the page: the rings stop drawing. */
    detach() { rings?.stop(); },
  };
}

// an icon button that still says what it does, to a screen reader (its label) and on hover (its tip, native's CodeCard's)
function action(name, label, tip, onClick) {
  const b = el("button", `qs-card-action qs-card-${name}`);
  b.type = "button";
  b.title = tip;
  b.setAttribute("aria-label", label);
  b.innerHTML = icon(name, "");
  if (onClick) b.addEventListener("click", onClick);
  return b;
}

/**
 * @param o.title     the card's name, in its bar
 * @param o.code      the program
 * @param o.blurb     a line under it, beside the scope ("" for none)
 * @param o.key       what the card is known by (a deck adopts a playing card by it across re-renders; storage)
 * @param o.actions   of "edit", "reset", "copy", "insert", "drag": the bar's buttons — edit toggles the editor (off to
 *                    begin with: the code is a block to read), reset shows once the code is changed
 * @param o.open      (code, job) => void: the bar's "Open in Sonic Pi" action, the code as it is now
 * @param o.hooks     { copy(code), insert(code), dragInsert(button, what) } as the actions need
 * @param o.remember  a storage prefix: an edit is kept under it until Reset (null: not kept)
 * @param o.root      the document or shadow root the card lives in (CodeMirror's styles go there)
 * @param o.wide      spans the grid
 * @param o.playable  false for a fragment that cannot run on its own: no play control
 * Every card has Maximise in its bar: the card out to fill its pane (the window, on a phone or a page that scrolls
 * as a whole), and back to its place — `maximise(on)`, `maximised`, and `onMaximise(on)` for a card with more to show
 * when it has the room (the synth's every dial).
 * @param o.sizes     true for a card on a page: never taller than the screen, its code scrolling inside it, and a long
 *                    one shrunk to a few lines until its bar's button grows it (card-html.js; kept by the card's key)
 */
let titles = 0;   // each card's title an id of its own, for the card's name

// A card's live loops' scopes, as the editor has them (loopscope.js): each loop's own sound, read from the scope slot
// its scope_out FX writes to, drawn on its live_loop line in the card's code — the still block's, or the editor's
// while it is edited. The card tells it three things: a record of its run came (the slots are in them: a loop's fx
// starting, and freed), its code was drawn again (paint), and it stopped (clear). The preferences' Show and Scroll
// Loop Scopes rule (hooks.loopScopes).
function cardLoopScopes(body, hooks) {
  const loops = new Map();         // the loop's fx node → { name, slot }
  const states = new Map();        // slot → LoopScopeState
  let raf = 0, code = null;        // code: what shows, { block } or { view }
  const prefs = () => hooks.loopScopes?.() ?? { show: true, scroll: false };
  function paint(now = code) {
    code = now;
    const list = prefs().show ? [...loops.values()] : [];
    if (code?.view) code.view.dispatch({ effects: setLoopScopes.of(list) });
    if (code?.block?.isConnected) {
      for (const c of code.block.querySelectorAll(".sp-loop-scope")) c.remove();
      const rows = [...code.block.querySelectorAll(".cm-line")];
      for (const { name, slot } of list) {
        const re = new RegExp("^\\s*live_loop\\s+:" + name.replace(/[^\w]/g, "\\$&") + "\\b");
        rows.find((r) => re.test(r.textContent))?.appendChild(loopScopeCanvas(name, slot));
      }
    }
    if (list.length && !raf) raf = requestAnimationFrame(draw);
  }
  function draw() {
    const canvases = body.querySelectorAll(".sp-loop-scope");
    if (!canvases.length) { raf = 0; states.clear(); return; }
    raf = requestAnimationFrame(draw);
    const scroll = !!prefs().scroll;
    for (const c of canvases) {
      const slot = Number(c.dataset.slot);
      let st = states.get(slot);
      if (!st) states.set(slot, (st = new LoopScopeState()));
      const frame = hooks.scopeFrame?.(slot, scroll ? SCROLL_WINDOW : SWEEP_WINDOW + SWEEP_SEARCH) ?? null;
      if (st.feed(frame, scroll) || !c.dataset.painted) { drawLoopScope(c, st, { scroll }); c.dataset.painted ||= "1"; }   // said once: a write is a change to the page, even of the same value
    }
  }
  return {
    paint,
    record(r) {
      if (r.kind === "synth" && r.synth === "sonic-pi-fx_scope_out" && r.node != null && r.args?.scope_num != null && loopName(r.name) != null) {
        loops.set(r.node, { name: loopName(r.name), slot: r.args.scope_num });
        paint();
      } else if (r.kind === "fx_free" && loops.delete(r.node)) paint();
    },
    clear() { if (!loops.size) return; loops.clear(); paint(); },
    detach() { loops.clear(); cancelAnimationFrame(raf); raf = 0; },
  };
}

export function createCard(o) {
  const { title, blurb = "", key = title, actions = [], open = null, hooks = {}, remember = null, root = document, wide = false, playable = true, tips = {}, sizes = false } = o;   // tips: a button's words on hover in place of the card's own (an instrument's Reset)
  // a card with more to it (the synth, docs.js createInstrument): `panel` between the bar and the code, `extra` in the
  // bar after the title, the code `still` (made, not typed: no editor), `level` its heading's, Play `onPress`
  const { panel = null, extra = null, still = false, level = 2, onPress = false } = o;
  const original = o.code.replace(/\s+$/, "");   // a trailing newline: the block ignores it, the editor would draw it as an empty line
  const storeKey = remember ? remember + key : null;
  const saved = storeKey ? store.get(storeKey) : null;
  let text = saved ?? original;

  const art = el("section", `qs-card${wide || original.split("\n").length > 40 ? " qs-wide" : ""}`);
  art.dataset.key = key;
  art.dataset.title = title;
  // a group named by its title: a screen reader entering it says which card its Play, Edit, … are for (a group, not
  // a region: a docs page has hundreds, and landmarks are for finding your way about the page)
  const titleId = `qs-title-${++titles}`;
  art.setAttribute("role", "group");
  art.setAttribute("aria-labelledby", titleId);

  // ── the bar: the title, then the actions in native's order — reset (when edited), copy, insert, the drag handle ──
  const head = el("header", "qs-card-head");
  const h = el(`h${level}`, "qs-card-title", title);   // a level under its section's heading (a card that is its page's own subject: the h1)
  h.id = titleId;
  head.appendChild(h);
  const buttons = {};
  if (actions.includes("edit")) {
    buttons.edit = action("edit", "Edit", "Change this card's code. Play it to hear your change.", () => setEditing(!editing));
    buttons.edit.setAttribute("aria-pressed", "false");
  }
  if (actions.includes("reset")) buttons.reset = action("reset", "Reset", tips.reset ?? "Put this card's code back as it was written.", () => { setCode(original); store.set(storeKey, null); api.onReset?.(); });
  if (actions.includes("copy")) {
    buttons.copy = action("copy", "Copy", "Copy this card's code to the clipboard.", async () => {
      try { await (hooks.copy ? hooks.copy(code()) : navigator.clipboard.writeText(code())); } catch {}
      buttons.copy.classList.add("done");
      buttons.copy.querySelector("svg").innerHTML = paths("check");
      setTimeout(() => { buttons.copy.classList.remove("done"); buttons.copy.querySelector("svg").innerHTML = paths("copy"); }, 1200);
    });
  }
  if (actions.includes("insert")) {
    buttons.insert = action("insert", "Insert into the editor", "Add this card to your code at the cursor.", () => hooks.insert?.(code()));
    hooks.dragInsert?.(buttons.insert, () => ({ title, code: code().replace(/\n?$/, "\n") }));
  }
  if (actions.includes("drag")) {
    buttons.drag = action("drag", "Drag into the editor", "Drag me into your editor.");
    buttons.drag.draggable = true;
    // The card is carried by name as well as by its text (drop-preview.js carry): an editor it passes over shows it
    // where it would land, which the drag's own data, hidden from the page until the drop, could not tell it. Anywhere
    // else it is dropped (another app, a text field) it is its code as text.
    buttons.drag.addEventListener("dragstart", (e) => {
      const text = code().replace(/\n?$/, "\n");
      e.dataTransfer.setData("text/plain", text);
      e.dataTransfer.effectAllowed = "copy";
      carry({ title, code: text });
    });
    buttons.drag.addEventListener("dragend", carryNothing);
  }
  if (open) buttons.open = action("open", "Open in Sonic Pi", "Open this card's code in the editor.", (ev) => { ev.stopPropagation(); open(code(), api.job); });
  buttons.maximize = action("maximize", MAX_LABELS.max, MAX_TIPS.max, () => maximise(!max));
  buttons.maximize.setAttribute("aria-pressed", "false");
  if (extra) head.append(...[extra].flat());
  head.append(...["edit", "reset", "copy", "insert", "drag", "open", "maximize"].map((k) => buttons[k]).filter(Boolean));
  // on a page: kept to the screen, and a long one shrunk to a few lines until asked to grow (card-html.js)
  // on a page: kept to the screen, and a long one shrunk to a few lines, with a grip on the seam under its code
  // (card-html.js): pressed, the code opens to all of it and closes again; dragged, it is as tall as it is left.
  // How long the code is is asked again whenever it is replaced (a card of several programs)
  let sizeStrip = null, fitSize = () => {};
  if (sizes) {
    art.classList.add("qs-sizes");
    const sizeKey = `sp-card-size/${key}`;
    const b = (sizeStrip = el("button", "qs-card-size"));
    b.type = "button";
    b.innerHTML = icon("chevron-down", "");   // turned over by the stylesheet while the code is open
    const LEAST = 4 * 20;   // a dragged card keeps a few lines
    // the code's height: none of its own shrunk (the stylesheet's few lines), all of its code grown, or what a drag left
    const stand = (shrunk, height = null) => {
      art.classList.toggle("qs-shrunk", shrunk);
      body.style.maxHeight = shrunk ? "" : `${height ?? body.scrollHeight}px`;
      art.classList.toggle("qs-more", shrunk || (height != null && height < body.scrollHeight - 1));   // more code than shows: the footer's shadow says so
      b.setAttribute("aria-expanded", String(!shrunk));
      b.title = shrunk ? SIZE_LABELS.grow : SIZE_LABELS.shrink;
      b.setAttribute("aria-label", b.title);
    };
    fitSize = (code) => {
      const kept = store.get(sizeKey), dragged = /^h:(\d+)$/.exec(kept ?? "");
      const size = sizeOf(code, dragged ? "grown" : kept);
      art.classList.toggle("qs-long", size.long);
      b.hidden = !size.long;
      if (!size.long) { art.classList.remove("qs-shrunk", "qs-more"); body.style.maxHeight = ""; return; }
      stand(size.shrunk, dragged ? Number(dragged[1]) : null);
    };
    // a press toggles; a drag of more than a few px sizes the code to the pointer, between a few lines and all of it
    b.addEventListener("pointerdown", (down) => {
      if (down.button !== 0) return;
      const y0 = down.clientY, h0 = body.clientHeight;
      let dragged = false;
      b.setPointerCapture?.(down.pointerId);
      const move = (e) => {
        if (!dragged && Math.abs(e.clientY - y0) < 4) return;
        dragged = true;
        art.classList.add("qs-sizing");   // no easing while the pointer has it
        stand(false, Math.max(LEAST, Math.min(body.scrollHeight, h0 + e.clientY - y0)));
      };
      const up = () => {
        b.removeEventListener("pointermove", move); b.removeEventListener("pointerup", up); b.removeEventListener("pointercancel", up);
        art.classList.remove("qs-sizing");
        if (dragged) { store.set(sizeKey, `h:${Math.round(body.clientHeight)}`); b.dataset.dragged = "1"; }
      };
      b.addEventListener("pointermove", move); b.addEventListener("pointerup", up); b.addEventListener("pointercancel", up);
    });
    b.addEventListener("click", (ev) => {
      ev.stopPropagation();
      if (b.dataset.dragged) return void delete b.dataset.dragged;   // the click that ends a drag is not a press
      const shrunk = !art.classList.contains("qs-shrunk");
      stand(shrunk);
      store.set(sizeKey, shrunk ? null : "grown");
      if (shrunk) body.scrollTop = 0;   // shrunk again: from its first line
    });
  }

  // ── the body: a highlighted block, until it is clicked into; then the editor, with the caret there ──
  const body = el("div", "qs-card-body");
  // the code, reachable from the keyboard (a long line scrolls: arrows scroll it) and named for a screen reader
  body.tabIndex = 0;
  body.setAttribute("role", "group");
  body.setAttribute("aria-label", `${title}, code`);
  const scopes = cardLoopScopes(body, hooks);
  let view = null;
  // Play, from its button or its key: the code being edited is aligned first when the editor's is on Run
  // (hooks.autoIndent: Preferences, Auto-indent on run), then the flash and the run
  const played = () => { if (view && editing && hooks.autoIndent?.()) reindentBuffer(view); kick(); api.onRun?.(); };
  const editor = () => {
    if (view) return view;
    view = new EditorView({
      state: EditorState.create({
        doc: text,
        extensions: [
          history(), indentUnit.of("  "), highlighting, loopScopeField,   // the platform's own caret: it is right under a pane's zoom, where a drawn one can go astray
          hanging,
          // the editor's own indenting (../editor.js): Enter starts the new line at its block's depth, Tab puts the line there
          keymap.of([{ key: "Mod-Enter", run: () => (played(), true) }, { key: "Mod-.", run: () => (api.onStop?.(), true) }, { key: "Enter", run: newlineAndIndent }, { key: "Tab", run: indentLinesToDepth }, { key: "Shift-Tab", run: indentLess }, ...defaultKeymap, ...historyKeymap]),
          EditorView.updateListener.of((u) => { if (u.docChanged) changed(); }),
        ],
      }),
      parent: body,
      root,   // the shadow root the card lives in (the page may not be attached yet): CodeMirror's styles must land there, not in the document
    });
    return view;
  };
  // the block: the code highlighted in the editor's own shape (highlight.js renderLines); shown while not editing
  let block = null, editing = false;
  const showBlock = () => {
    const now = view ? view.state.doc.toString() : text;   // as edited, if it has been
    block = renderLines(now);
    block.classList.add("qs-static", ...editorClasses(root));
    hangLines(block);
    if (view) view.dom.remove();   // off the page while the block shows (CodeMirror's own display: flex !important beats hidden); the view lives on
    body.appendChild(block);
    scopes.paint({ block });
  };
  const setEditing = (on) => {
    if (on === editing) return;
    editing = on;
    art.classList.toggle("editing", on);
    buttons.edit?.classList.toggle("on", on);
    buttons.edit?.setAttribute("aria-pressed", String(on));
    if (on) { block?.remove(); block = null; const v = editor(); if (!v.dom.isConnected) body.appendChild(v.dom); scopes.paint({ view: v }); v.focus(); }
    else showBlock();
  };
  if (buttons.edit || still) showBlock(); else scopes.paint({ view: editor() });   // no edit toggle: the editor from the start (a still card: the block only)
  const code = () => (view ? view.state.doc.toString() : text);
  const setCode = (t) => { text = t; fitSize(t); if (view) view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: t } }); if (!editing && (buttons.edit || still)) { block?.remove(); showBlock(); } else if (!view) editor(); };
  let saveTimer = 0;
  function changed() {
    const edited = code() !== original;
    art.classList.toggle("edited", edited);
    if (!storeKey) return;
    clearTimeout(saveTimer);
    saveTimer = setTimeout(() => store.set(storeKey, edited ? code() : null), 300);
  }
  if (saved != null && saved !== original) art.classList.add("edited");

  // the lines a sound came from flash, as the editor's do (../flash.js, ../flash-fade.js): a wash laid behind each
  // line's code, over the block or the editor alike, fading over Flash fade from its latest flash (hooks.flashFade) on
  // the editor's curve, or held FLASH_HOLD_MS with Reduce animations on (a fade of 0). Animated (Web Animations),
  // never added, taken out or restyled as it plays: a playing card changes nothing in the page, where a page-wide
  // watcher (an ad blocker's) would hear every note (../shadow.js). One a line, laid ready with the code; a line an
  // edit adds gets its own the first time it flashes.
  const washes = [];
  const layWashes = (n) => {
    while (washes.length < n) { const w = el("div", "qs-line-flash"); w.setAttribute("aria-hidden", "true"); body.appendChild(w); washes.push(w); }
  };
  layWashes(code().split("\n").length);
  // a line's row, in the editor while the card is being edited and in the block otherwise
  const rowAt = (line) => {
    if (view && editing) {
      if (line < 1 || line > view.state.doc.lines) return null;
      const at = view.domAtPos(view.state.doc.line(line).from).node;
      return (at.nodeType === 1 ? at : at.parentElement)?.closest(".cm-line") ?? null;
    }
    return block?.isConnected ? block.querySelectorAll(".cm-line")[line - 1] ?? null : null;
  };
  // a Range's place in the body, in the body's own pixels and scrolled with it: where it is on screen, over the
  // body's scale there (a pane's or a page's zoom). Summed offsets would do the same in one engine and not in
  // another: how offsetTop meets CSS zoom differs between Safari's versions, and in one of them the wash would land
  // half a line off.
  const placeOf = (range) => {
    const b = body.getBoundingClientRect(), r = range.getBoundingClientRect();
    const sx = body.offsetWidth ? b.width / body.offsetWidth : 1, sy = body.offsetHeight ? b.height / body.offsetHeight : 1;
    return {
      left: `${(r.left - b.left) / sx - body.clientLeft + body.scrollLeft}px`, width: `${r.width / sx}px`,
      top: `${(r.top - b.top) / sy - body.clientTop + body.scrollTop}px`, height: `${r.height / sy}px`,
    };
  };
  // A wrapped line's code (card.css .flip), as the shape to cut its wash to: each row from its first character to its
  // last, a row reaching down to the next, so the wash is on the code and not on the room a hanging row leaves beside
  // it. A clip-path in pixels from the wash's corner (placeOf's box); "none" for a line on one row. The rows are
  // read a text node at a time: the range's rects give one box for an element wholly inside it, and an option kept
  // with its value (.sp-keep, an inline-block) that is wider than the card wraps inside that one box.
  const rowsOf = (line, range) => {
    const rows = [], text = (rowProbe ??= document.createRange()), walk = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
    let inside = false;
    for (let n = walk.nextNode(); n; n = walk.nextNode()) {
      inside ||= n === range.startContainer;
      if (!inside) continue;
      text.setStart(n, n === range.startContainer ? range.startOffset : 0);
      text.setEnd(n, n === range.endContainer ? range.endOffset : n.data.length);
      for (const r of text.getClientRects()) {
        if (!r.width) continue;
        const row = rows.find((o) => r.top < o.bottom - 1 && r.bottom > o.top + 1);   // level with a row found: part of it
        if (row) { row.left = Math.min(row.left, r.left); row.right = Math.max(row.right, r.right); row.top = Math.min(row.top, r.top); row.bottom = Math.max(row.bottom, r.bottom); }
        else rows.push({ left: r.left, right: r.right, top: r.top, bottom: r.bottom });
      }
      if (n === range.endContainer) break;
    }
    if (rows.length < 2) return "none";
    rows.sort((a, b) => a.top - b.top);
    rows.forEach((row, i) => { if (rows[i + 1]) row.bottom = rows[i + 1].top; });
    const b = body.getBoundingClientRect(), box = range.getBoundingClientRect();
    const sx = body.offsetWidth ? b.width / body.offsetWidth : 1, sy = body.offsetHeight ? b.height / body.offsetHeight : 1;
    const at = (x, y) => `${+((x - box.left) / sx).toFixed(2)}px ${+((y - box.top) / sy).toFixed(2)}px`;
    const down = rows.flatMap((r) => [at(r.right, r.top), at(r.right, r.bottom)]);
    const up = rows.reverse().flatMap((r) => [at(r.left, r.bottom), at(r.left, r.top)]);
    return `polygon(${[...down, ...up].join(", ")})`;
  };
  // A lit line's code in its lit colours, as the editor's (style.css ::highlight(sp-lit)): a highlight, painted over
  // the text and never put into it, so the page still does not change. Each lit line's range is in it until its
  // wash has faded.
  const litRanges = new Map();   // line -> its range in litText
  const litFor = (line, range, ms) => {
    if (!litText) return;
    const was = litRanges.get(line);
    if (was) { litText.delete(was.range); clearTimeout(was.timer); }
    const lit = { range: new StaticRange(range), timer: 0 };
    litText.add(lit.range);
    lit.timer = setTimeout(() => { litText.delete(lit.range); if (litRanges.get(line) === lit) litRanges.delete(line); }, ms);
    litRanges.set(line, lit);
  };
  function flash(line) {
    const row = rowAt(line), code = row && codeRange(row);
    if (!code) return;
    const at = { ...placeOf(code), clipPath: rowsOf(row, code) };
    layWashes(line);
    const wash = washes[line - 1], lit = getComputedStyle(body).getPropertyValue("--flashWash");
    for (const a of wash.getAnimations()) a.cancel();   // lit again: from its brightest
    const fadeMs = hooks.flashFade?.() ?? 0;
    if (fadeMs > 0) wash.animate([{ ...at, backgroundColor: lit }, { ...at, backgroundColor: "transparent" }], { duration: fadeMs, easing: FLASH_EASING });   // the editor's curve
    else wash.animate([{ ...at, backgroundColor: lit }, { ...at, backgroundColor: lit }], { duration: FLASH_HOLD_MS });
    litFor(line, code, fadeMs > 0 ? fadeMs : FLASH_HOLD_MS);
  }

  // Play flashes the card's code, as Run does the editor's (../run-kick.js): laid in the body as Play is pressed, and
  // left there, faded out, until the next
  let kicked = [];
  function kick() {
    const n = code().split("\n").length, boxes = [];
    for (let i = 1; i <= n; i++) {
      const row = rowAt(i), range = row && codeRange(row);
      if (!range) { boxes.push(null); continue; }
      const at = placeOf(range);
      boxes.push({ left: parseFloat(at.left), top: parseFloat(at.top), width: parseFloat(at.width), height: parseFloat(at.height) });
    }
    kicked = cardKick(body, boxes, view && editing ? view.dom : block, hooks.runFlash?.() ?? null, kicked);
  }

  // the element a list last gave, lit where the list is written (../look-spans.js) until it gives another, as the
  // editor's is (editor.js lookField). One light for each thread reading a list (lookLight); held by an animation, as a
  // wash is, so a playing card still changes nothing in the page: one as long as the light lasts (lookHold), so a
  // list read no more goes out. All out when the card stops.
  const lights = new Map();   // a light's key (lookLight) -> its light
  function look(places) {
    const text = code();
    const s = lookSpan(text, places);
    if (!s) return;
    const start = text.lastIndexOf("\n", s.from - 1) + 1, row = rowAt(text.slice(0, start).split("\n").length);
    const range = row && textRange(row, [s.from - start, s.to - start]);
    if (!range) return;
    const key = lookLight(s.list, places);
    let light = lights.get(key);
    if (!light) { light = { box: el("div", "qs-look"), read: undefined }; light.box.setAttribute("aria-hidden", "true"); body.appendChild(light.box); lights.set(key, light); }
    for (const a of light.box.getAnimations()) a.cancel();
    light.read = lookHold(light.read, performance.now());
    const at = { ...placeOf(range), opacity: 1 };
    light.box.animate([at, at], { duration: light.read.hold });   // out by itself when the list is read no more
  }
  function unlook() {
    for (const light of lights.values()) light.box.remove();
    lights.clear();
  }

  // ── the footer: the blurb, the way out, the error strip; the transport — the scope round Play, and Stop beside it ──
  const foot = el("footer", "qs-card-foot");
  const p = el("p", "qs-blurb");
  const words = el("span", "qs-blurb-words");   // the description, which a card of several programs changes (setBlurb)
  if (blurb) words.textContent = `${blurb} `;
  const state = el("span", "qs-state");
  p.append(words, state);
  // the blurb, and beneath it the strip of the card's own sounds scrolling by (./strip.js), beside the transport
  const main = el("div", "qs-foot-main");
  const out = el("div", "qs-out");   // what the program puts, the last few lines, as the app's log shows them
  out.setAttribute("role", "log"); out.setAttribute("aria-live", "polite");
  main.append(p, out);
  const OUT_LINES = 3;
  const puts = (text) => {
    for (const line of String(text ?? "").split("\n")) { out.appendChild(el("div", "qs-out-line", line)); }
    while (out.children.length > OUT_LINES) out.firstChild.remove();
  };
  const tp = createTransport({ onRun: () => played(), onStop: () => api.onStop?.(), onPress });
  const transport = tp.el;
  foot.append(main, transport);
  if (!playable) { transport.hidden = true; art.classList.add("qs-still"); }   // a fragment, not a program: no transport
  art.append(head, ...(panel ? [panel] : []), body, ...(sizeStrip ? [sizeStrip] : []), foot);
  fitSize(text);

  // the live part, made the first time the card plays: the strip's canvas (the rings' are the transport's)
  let strip = null;
  const live = () => {
    if (strip) return;
    const stripCanvas = el("canvas", "qs-strip");
    stripCanvas.setAttribute("aria-hidden", "true");
    main.appendChild(stripCanvas);
    strip = createEventStrip(stripCanvas, { now: () => hooks.now?.() ?? null, defaults: (synth) => hooks.synthDefaults?.(synth) ?? null });
  };

  // ── Maximise: the card out to fill its pane, and back to its place ──
  // In a pane (the nearest box the card scrolls in: the quickstart pane, the docs pane's page) it fills that box where
  // it is, the pane's scroll held under it: still under the app's own layers, its menus and tips. With no such box (a
  // page that scrolls as a whole), and on a phone, it fills the window, from the top layer as a popover does: a page's
  // bars have layers of their own that no z-index of the card's would be over. Escape, or the button again, puts it back.
  const small = matchMedia("(max-width: 760px)");
  const scaleOf = (e) => (e.offsetWidth ? e.getBoundingClientRect().width / e.offsetWidth : 1) || 1;   // a pane's or a page's zoom
  const MAX_VARS = ["--max-x", "--max-y", "--max-w", "--max-h", "--max-foot"];
  let max = null;   // while maximised: { fit(), undo(), lifted }
  const paneOf = () => {
    for (let n = art.parentNode; n; n = n.parentNode ?? n.host) {
      if (n.nodeType !== 1 || n === document.body || n === document.documentElement) continue;
      const o = getComputedStyle(n).overflowY;
      if (o === "auto" || o === "scroll") return n;
    }
    return null;
  };
  function fillPane(pane) {
    const was = { overflow: pane.style.overflow, position: pane.style.position, top: pane.scrollTop };
    if (getComputedStyle(pane).position === "static") pane.style.position = "relative";
    pane.style.overflow = "hidden";
    // placed by where it lands: whichever box it is placed in (the pane, or a positioned box between), and wherever the
    // pane is scrolled to, the card moves by what it is out by, in its own pixels
    const fit = () => {
      if (!art.isConnected) return maximise(false);
      const p = pane.getBoundingClientRect();
      if (!p.width || !p.height) return;   // the pane is put away: fitted again when it is back (the observer)
      const ps = scaleOf(pane), z = scaleOf(art), at = art.getBoundingClientRect();
      // under a bar the page keeps over the pane's top (the site's strip), which the pane tells of as its
      // scroll-padding-top: the card starts below it
      const bar = (parseFloat(getComputedStyle(pane).scrollPaddingTop) || 0) * ps;
      const now = (v) => parseFloat(art.style.getPropertyValue(v)) || 0;
      art.style.setProperty("--max-x", `${now("--max-x") + (p.left + pane.clientLeft * ps - at.left) / z}px`);
      art.style.setProperty("--max-y", `${now("--max-y") + (p.top + pane.clientTop * ps + bar - at.top) / z}px`);
      art.style.setProperty("--max-w", `${(pane.clientWidth * ps) / z}px`);
      art.style.setProperty("--max-h", `${(pane.clientHeight * ps - bar) / z}px`);
    };
    const sized = new ResizeObserver(fit);
    sized.observe(pane);
    pane.addEventListener("scroll", fit);   // scrolled by something other than a hand (a focus, a link): the card stays over it
    window.addEventListener("resize", fit);
    return { fit, lifted: false, undo() {
      sized.disconnect();
      pane.removeEventListener("scroll", fit);
      window.removeEventListener("resize", fit);
      pane.style.overflow = was.overflow;
      pane.style.position = was.position;
      pane.scrollTop = was.top;
    } };
  }
  function fillScreen() {
    // a browser without popovers: out to the end of its root, over what is there
    let home = null;
    if (art.showPopover) { art.popover = "manual"; art.showPopover(); }
    else { home = document.createComment("card"); art.before(home); (root === document ? document.body : root).appendChild(art); }
    // the height of what shows (Safari's toolbar floats over the layout viewport's foot, and moves): the visual viewport's
    const vv = window.visualViewport;
    const fit = () => {
      if (!art.isConnected) return maximise(false);
      const z = scaleOf(art), y = vv?.offsetTop ?? 0, h = vv?.height ?? window.innerHeight;
      art.style.setProperty("--max-y", `${y / z}px`);
      art.style.setProperty("--max-h", `${h / z}px`);
      art.style.setProperty("--max-foot", `${Math.max(0, window.innerHeight - y - h) / z}px`);
    };
    vv?.addEventListener("resize", fit);
    vv?.addEventListener("scroll", fit);
    window.addEventListener("resize", fit);
    document.documentElement.classList.add("qs-max-open");   // the page behind holds still, its bars away (style.css)
    return { fit, lifted: !!home, undo() {
      vv?.removeEventListener("resize", fit);
      vv?.removeEventListener("scroll", fit);
      window.removeEventListener("resize", fit);
      document.documentElement.classList.remove("qs-max-open");
      if (home) home.replaceWith(art);
      else { if (art.isConnected && art.matches(":popover-open")) art.hidePopover(); art.removeAttribute("popover"); }
    } };
  }
  const unmax = () => maximise(false);   // the screen became a phone's, or stopped being one: back to its place, to be asked again
  function maximise(on) {
    on = !!on;
    if (on === !!max) return;
    if (on) {
      const pane = small.matches ? null : paneOf();
      art.classList.add("qs-max");
      art.classList.toggle("qs-max-screen", !pane);
      max = pane ? fillPane(pane) : fillScreen();
      max.fit();
      small.addEventListener("change", unmax);
      window.addEventListener("keydown", escape, true);
    } else {
      small.removeEventListener("change", unmax);
      window.removeEventListener("keydown", escape, true);
      const { undo } = max;
      max = null;
      art.classList.remove("qs-max", "qs-max-screen");
      for (const v of MAX_VARS) art.style.removeProperty(v);
      undo();
    }
    const b = buttons.maximize, says = on ? "min" : "max";
    b.setAttribute("aria-pressed", String(on));
    b.setAttribute("aria-label", MAX_LABELS[says]);
    b.title = MAX_TIPS[says];
    b.querySelector("svg").innerHTML = paths(on ? "minimize" : "maximize");
    api.onMaximise?.(on);
    max?.fit();
    if (!art.isConnected) return;
    if (on) b.focus({ preventScroll: true }); else art.scrollIntoView({ block: "nearest" });
  }
  // Escape, from in the card or, while it is the window, from anywhere: heard first, on the window, before a page's own
  // Escape (the app closes a site page with it)
  const escape = (e) => {
    if (e.key !== "Escape" || !(art.classList.contains("qs-max-screen") || e.composedPath().includes(art))) return;
    e.stopPropagation();
    maximise(false);
    buttons.maximize.focus({ preventScroll: true });
  };

  const api = {
    el: art, key, title,
    maximise, onMaximise: null,
    get maximised() { return !!max; },
    get lifted() { return !!max?.lifted; },   // maximised, and moved out of its page to be (a browser without popovers): its page's listeners no longer hear it
    get rings() { return tp.rings; },
    onRun: null, onStop: null, onReset: null,   // the deck's (./deck.js)
    job: null,                                  // the run playing this card, while one is
    code, setCode, flash, look,
    get edited() { return code() !== original; },
    /** Playing or not: the border, the rings (readFrame gives the card's scope stream), Stop live; Play stays Play — pressed again, the code runs again. */
    setPlaying(on, readFrame = null) {
      art.classList.toggle("playing", on);
      tp.setPlaying(on, readFrame);
      if (on) { live(); strip.start(); } else { strip?.stop(hooks.now?.() ?? null); scopes.clear(); unlook(); }   // stopped: its loops' scopes go with it
    },
    /** A record of the card's run: its strip draws the sound; what the program puts shows under the blurb. */
    record(r) { live(); strip.record(r); scopes.record(r); if (r.kind === "output") puts(r.text); },
    /** A new run from rest: the output lines go. */
    clearOutput() { out.textContent = ""; },
    setBooting(on) { art.classList.toggle("booting", on); tp.setBusy(on); },
    /** An error in the program, or null for none: the strip in the footer. */
    /** The description in the footer: plain words, replaced whole. */
    setBlurb(text) { words.textContent = text ? `${text} ` : ""; },
    setError(message) { art.classList.toggle("errored", !!message); state.textContent = message ?? ""; },
    focus() { setEditing(true); },
    get editing() { return editing; },
    setEditing,
    /** Off the page: the rings and the strip stop drawing. */
    detach() { maximise(false); tp.detach(); strip?.clear(); scopes.detach(); },
  };
  return api;
}
