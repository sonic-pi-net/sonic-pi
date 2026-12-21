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
import { tr } from "../i18n.js";
import { EditorView, keymap, Decoration } from "@codemirror/view";
import { EditorState, Prec } from "@codemirror/state";
import { defaultKeymap, history, historyKeymap, indentLess } from "@codemirror/commands";
import { indentUnit } from "@codemirror/language";
import { highlighting } from "../highlight.js";
import { renderLines } from "../highlight.js";
import { loopScopeField, setLoopScopes, loopScopeCanvas, newlineAndIndent, indentLinesToDepth, reindentBuffer, caretLine } from "../editor.js";
import { LoopScopeState, drawLoopScope, SCROLL_WINDOW, SWEEP_WINDOW, SWEEP_SEARCH, LOOP_SCOPE_TINT } from "../loopscope.js";
import { css, colour, blend, cssColour } from "../theme.js";
import { createEventStrip } from "./strip.js";
import { loopName } from "../loop-name.js";
import { hangColumn, keepSpans } from "../hang.js";
import { FLASH_HOLD_MS, codeSpan } from "../flash.js";
import { cardKick } from "../run-kick.js";
import { flashCore, litShapes, runOutlines, blockEndLine, statementEnd, blockGuides, guideBox, litRow, LINE_REF } from "../flash-fade.js";
import { createLitLines } from "../lit-lines.js";
import { createDueQueue } from "../due-queue.js";
import { visiblePage } from "../visible.js";
import { lookSpan, lookHold, lookLight } from "../look-spans.js";
import { LOOK_TRAIL, lookLevel, lookFadeIn, lookFadeOut, newLookPatch, fillLookPatch, placeLookPatch } from "../look-fade.js";
import { carry, carryNothing } from "../drop-preview.js";
import { TRANSPORT, TRANSPORT_STOP, SIZE_LABELS, MAX_LABELS, sizeOf } from "./card-html.js";

const MAX_TIPS = { max: tr("Fill the pane with this card."), min: tr("Put this card back in its place.") };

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

import { icon, inner } from "../icons.js";   // the cards' action glyphs, from the one registry

// native's transportRing: the disc, and the glyph cut out of it
export { TRANSPORT, TRANSPORT_STOP } from "./card-html.js";   // the one Play and Stop, the build's cards' too

// native's CardScope (widgets/cardscope.h), to the same proportions, on a scope slot of the card's own as
// native's is; gain is its setDrive's default
const RING = { radius: 0.42, step: 0.12, swing: 0.04, stroke: 0.028, idle: 0.22, gain: 1, points: 256 };   // step: a second ring's way in (native: 0.42 and 0.3)

// A row's code as a range of its text: its first character to its last (../flash.js codeSpan). One Range, set to
// each row asked about: a live Range is kept up to date by the browser on every change to the page, so one made
// for every flash and left to the collector taxed every change until it went (editor.js codeRange).
let probe = null, rowProbe = null;   // rowProbe: the same for textRows, set to each text node of a row in turn
// every card's lit lines' code (createCard's clockDraw): StaticRanges, which cost nothing once made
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

/** The letters `span` of a row's `text` a row at a time as they are drawn, for a long line wraps: [{ text, rect }],
 *  each its letters on one row, the space the row breaks at left off, rect their box on the screen. As the editor's
 *  list element patches (editor.js lookLayer): one box round letters on two rows covered both rows end to end. */
function rowPieces(row, span, text) {
  const whole = textRange(row, span);
  if (!whole) return [];
  const rects = [...whole.getClientRects()].filter((r) => r.width);
  if (rects.every((r) => Math.abs(r.top - rects[0].top) <= 1)) return [{ text: text.slice(...span), rect: whole.getBoundingClientRect() }];
  const out = [], piece = (from, to) => {
    while (from < to && text[from] === " ") from++;
    while (to > from && text[to - 1] === " ") to--;
    const r = from < to && textRange(row, [from, to]);
    if (r) out.push({ text: text.slice(from, to), rect: r.getBoundingClientRect() });
  };
  let from = span[0], top = null;
  for (let i = span[0]; i < span[1]; i++) {
    if (text[i] === " ") continue;   // a space at a break may be drawn at either row's end
    const t = textRange(row, [i, i + 1]).getBoundingClientRect().top;
    if (top != null && Math.abs(t - top) > 1) { piece(from, i); from = i; }
    top = t;
  }
  piece(from, span[1]);
  return out;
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
  run.title = tr("Play this card");   // native's CodeCard
  run.innerHTML = `${TRANSPORT}<span class="sr-only"></span>`;
  run.lastChild.textContent = tr("Play");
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
  halt.title = tr("Stop this card.");
  halt.innerHTML = `${TRANSPORT_STOP}<span class="sr-only"></span>`;
  halt.lastChild.textContent = tr("Stop");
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
      if (st.feed(frame, scroll) || !c.dataset.painted) { drawLoopScope(c, st, { scroll, tint: LOOP_SCOPE_TINT }); c.dataset.painted ||= "1"; }   // said once: a write is a change to the page, even of the same value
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
    buttons.edit = action("edit", tr("Edit"), tr("Change this card's code. Play it to hear your change."), () => setEditing(!editing));
    buttons.edit.setAttribute("aria-pressed", "false");
  }
  if (actions.includes("reset")) buttons.reset = action("reset", tr("Reset"), tips.reset ?? tr("Put this card's code back as it was written."), () => { setCode(original); store.set(storeKey, null); api.onReset?.(); });
  if (actions.includes("copy")) {
    buttons.copy = action("copy", tr("Copy"), tr("Copy this card's code to the clipboard."), async () => {
      try { await (hooks.copy ? hooks.copy(code()) : navigator.clipboard.writeText(code())); } catch {}
      buttons.copy.classList.add("done");
      buttons.copy.querySelector("svg").innerHTML = inner("check");
      setTimeout(() => { buttons.copy.classList.remove("done"); buttons.copy.querySelector("svg").innerHTML = inner("copy"); }, 1200);
    });
  }
  if (actions.includes("insert")) {
    buttons.insert = action("insert", tr("Insert into the editor"), tr("Add this card to your code at the cursor."), () => hooks.insert?.(code()));
    hooks.dragInsert?.(buttons.insert, () => ({ title, code: code().replace(/\n?$/, "\n") }));
  }
  if (actions.includes("drag")) {
    buttons.drag = action("drag", tr("Drag into the editor"), tr("Drag me into your editor."));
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
  if (open) buttons.open = action("open", tr("Open in Sonic Pi"), tr("Open this card's code in the editor."), (ev) => { ev.stopPropagation(); open(code(), api.job); });
  buttons.maximize = action("maximize", MAX_LABELS.max, MAX_TIPS.max, () => turn(!(turning ?? !!max)));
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
      b.setAttribute("aria-expanded", String(!shrunk));
      b.title = shrunk ? SIZE_LABELS.grow : SIZE_LABELS.shrink;
      b.setAttribute("aria-label", b.title);
    };
    fitSize = (code) => {
      const kept = store.get(sizeKey), dragged = /^h:(\d+)$/.exec(kept ?? "");
      const size = sizeOf(code, dragged ? "grown" : kept);
      art.classList.toggle("qs-long", size.long);
      b.hidden = !size.long;
      if (!size.long) { art.classList.remove("qs-shrunk"); body.style.maxHeight = ""; return; }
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
  body.setAttribute("aria-label", tr("%1, code", title));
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
          caretLine,   // the caret's line's band, as the editor's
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
    queueMicrotask(() => redraw());   // its lit lines, on the block's lines, and its guides gone
  };
  const setEditing = (on) => {
    if (on === editing) return;
    editing = on;
    unlook();   // the lights' patches stood where the elements were in the code shown before: the next lights them where they are
    art.classList.toggle("editing", on);
    buttons.edit?.classList.toggle("on", on);
    buttons.edit?.setAttribute("aria-pressed", String(on));
    if (on) { block?.remove(); block = null; const v = editor(); if (!v.dom.isConnected) body.appendChild(v.dom); scopes.paint({ view: v }); v.focus(); queueMicrotask(() => redraw()); }
    else showBlock();
  };
  if (buttons.edit || still) showBlock(); else scopes.paint({ view: editor() });   // no edit toggle: the editor from the start (a still card: the block only)
  const code = () => (view ? view.state.doc.toString() : text);
  const setCode = (t) => { text = t; fitSize(t); if (view) view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: t } }); if (!editing && (buttons.edit || still)) { block?.remove(); showBlock(); } else if (!view) editor(); };
  let saveTimer = 0;
  function changed() {
    unlook();   // the lights' patches are where the elements were
    unlight();  // and the lit lines' shapes where the lines were
    queueMicrotask(() => redraw());   // the guides and the lit lines, on the lines as they are now
    const edited = code() !== original;
    art.classList.toggle("edited", edited);
    if (!storeKey) return;
    clearTimeout(saveTimer);
    saveTimer = setTimeout(() => store.set(storeKey, edited ? code() : null), 300);
  }
  if (saved != null && saved !== original) art.classList.add("edited");

  // The lines a sound came from light as the editor's do, by the editor's own code (../flash-fade.js flashCore,
  // litShapes): a shape round each lit line's code, in either Flash style (hooks.flashStyle; main.js), Clockwork's
  // with its edge's dashes ticking on each hit, a live loop's and a with_fx's round their block, and what is still
  // going kept lit between its hits (setHeld). A shape's element is made the first time its shape is lit and then
  // left in the body, unseen, for the next time: lit, rested and ticked by animations alone, so once each shape has
  // been lit a playing card changes nothing in the page, where a page-wide watcher (an ad blocker's) would hear every
  // note (../shadow.js). All gone when the card stops or its code is edited (unlight).
  // a line's row, in the editor while the card is being edited and in the block otherwise
  const rowAt = (line) => {
    if (view && editing) {
      if (line < 1 || line > view.state.doc.lines) return null;
      const at = view.domAtPos(view.state.doc.line(line).from).node;
      return (at.nodeType === 1 ? at : at.parentElement)?.closest(".cm-line") ?? null;
    }
    return block?.isConnected ? block.querySelectorAll(".cm-line")[line - 1] ?? null : null;
  };
  // A rect's place in the body, in the body's own pixels and scrolled with it: where it is on screen, over the body's
  // scale there (a pane's or a page's zoom). Summed offsets would do the same in one engine and not in another: how
  // offsetTop meets CSS zoom differs between Safari's versions, and in one of them a shape would land half a line off.
  const inBody = () => {
    const b = body.getBoundingClientRect();
    const sx = body.offsetWidth ? b.width / body.offsetWidth : 1, sy = body.offsetHeight ? b.height / body.offsetHeight : 1;
    const x = (v) => (v - b.left) / sx - body.clientLeft + body.scrollLeft, y = (v) => (v - b.top) / sy - body.clientTop + body.scrollTop;
    return { x, y, box: (r) => ({ left: x(r.left), top: y(r.top), width: r.width / sx, height: r.height / sy }) };
  };
  // A range of a row's text, as the rows it is on, first to last: each from its first character to its last that is
  // not a space (a wrapped row ends with the space it wrapped at, which would stand its shape off further than an
  // unwrapped line's). Read a word at a time: the range's rects give one box for an element wholly inside it, and an
  // option kept with its value (.sp-keep, an inline-block) that is wider than the card wraps inside that one box.
  const textRows = (line, range) => {
    const rows = [], text = (rowProbe ??= document.createRange()), walk = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
    let inside = false;
    for (let n = walk.nextNode(); n; n = walk.nextNode()) {
      inside ||= n === range.startContainer;
      if (!inside) continue;
      const from = n === range.startContainer ? range.startOffset : 0, to = n === range.endContainer ? range.endOffset : n.data.length;
      for (const word of n.data.slice(from, to).matchAll(/\S+/g)) {
        text.setStart(n, from + word.index);
        text.setEnd(n, from + word.index + word[0].length);
        for (const r of text.getClientRects()) {
          if (!r.width) continue;
          const row = rows.find((o) => r.top < o.bottom - 1 && r.bottom > o.top + 1);   // level with a row found: part of it
          if (row) { row.left = Math.min(row.left, r.left); row.right = Math.max(row.right, r.right); row.top = Math.min(row.top, r.top); row.bottom = Math.max(row.bottom, r.bottom); }
          else rows.push({ left: r.left, right: r.right, top: r.top, bottom: r.bottom });
        }
      }
      if (n === range.endContainer) break;
    }
    return rows.sort((a, b) => a.top - b.top);
  };
  // the code's lines, as the shared code reads a document's
  const docOf = () => { const lines = code().split("\n"); return { lines: lines.length, line: (n) => ({ text: lines[n - 1] ?? "" }) }; };
  // the lines' height over the editor's (../flash-fade.js LINE_REF): a card's shapes are the editor's, scaled
  const lineScale = (row) => (parseFloat(getComputedStyle(row).lineHeight) || LINE_REF) / LINE_REF;

  const clockWaits = createDueQueue();
  const clockLines = createLitLines({
    hold: () => hooks.flashFade?.() || FLASH_HOLD_MS,
    after: (ms, fn) => clockWaits.after(ms, fn),
    apply: (adds, drops) => { for (const a of adds) clockLit.add(a.line); for (const d of drops) clockLit.delete(d.line); clockDraw(); },
  });
  const clock = flashCore({ still: () => false, fadeMs: () => hooks.flashFade?.() || FLASH_HOLD_MS, litLines: clockLines });   // Reduce animations: a card is sent no flash at all (main.js flashLine)
  const clockLit = new Set();      // the lines lit now
  const clockEls = new Map();      // a shape's line, kind and path -> its element
  let clockDrawn = new Set();      // the elements of the shapes lit now
  const litRanges = new Map();     // a lit line -> its code's range in litText: its letters in their lit colours
  let standard = false;            // the Standard style's look on the body (style.css .flash-standard)
  // line n's code's rows, and the line's own top and bottom, in the body's pixels
  const clockRows = (n, at) => {
    const row = rowAt(n), range = row && codeRange(row);
    if (!range) return null;
    const line = at.box(row.getBoundingClientRect());
    const boxes = textRows(row, range).map((o) => ({ left: at.x(o.left), top: at.y(o.top), width: at.x(o.right) - at.x(o.left), height: at.y(o.bottom) - at.y(o.top) }));
    return { boxes, top: line.top, bottom: line.top + line.height };
  };
  // line n's row as the lit shapes measure it, a lit statement's blank line bridged (../flash-fade.js litRow)
  const clockLitRows = (doc, at, k) => (n) => litRow(n, {
    rowsOf: (m) => clockRows(m, at), lit: clockLit, k, last: doc.lines,
    lineBox: (m) => { const row = rowAt(m), line = row ? at.box(row.getBoundingClientRect()) : { top: 0, height: 0 }; return { top: line.top, bottom: line.top + line.height }; },
  });
  // the line of the `end` closing the block opened on line n, if it is lit by the block as well; else 0
  const clockEnd = (doc, n) => { const m = blockEndLine(doc, n); return m && clockLit.has(m) && clock.byOf(m) === clock.byOf(n) ? m : 0; };
  // the lit lines, in order
  const clockList = (doc) => [...clockLit].filter((n) => n >= 1 && n <= doc.lines).sort((a, b) => a - b);
  // the lit lines drawn as they are now: their shapes, and their letters in their lit colours (style.css
  // ::highlight(sp-lit)), a highlight painted over the text and never put into it
  function clockDraw() {
    const doc = docOf(), now = new Set(), at = inBody(), first = rowAt(1);
    const shapes = first ? litShapes({
      lines: clockList(doc), byOf: clock.byOf, rowsOf: clockLitRows(doc, at, lineScale(first)), endOf: (n) => clockEnd(doc, n), lastOf: (n) => statementEnd(doc, n), k: lineScale(first), apart: clock.apart,
    }) : [];
    for (const s of shapes) {
      const key = `${s.line} ${s.kind} ${s.k} ${s.o.d}`;
      let shape = clockEls.get(key);
      if (!shape) { shape = clock.shapeEl(hooks.flashRings?.() ? s : { ...s, glow: false }); body.appendChild(shape); clockEls.set(key, shape); }   // its glow only with Flash glow on code on, as the editor's
      now.add(shape);
      if (clockDrawn.has(shape)) continue;
      clock.show(s.line, shape);
      for (const n of s.also) { if (!clock.shown.has(n)) clock.shown.set(n, new Set()); clock.shown.get(n).add(shape); }
    }
    for (const shape of clockDrawn) if (!now.has(shape)) clock.drop(shape);
    clockDrawn = now;
    if (!clockLit.size) { clock.hits.clear(); clock.ticked.clear(); }   // all gone out
    if (!litText) return;
    for (const [n, range] of litRanges) if (!clockLit.has(n)) { litText.delete(range); litRanges.delete(n); }
    for (const n of clockLit) {
      const row = rowAt(n), range = row && codeRange(row), was = litRanges.get(n);
      if (was && range && was.startContainer === range.startContainer && was.startOffset === range.startOffset && was.endContainer === range.endContainer && was.endOffset === range.endOffset) continue;
      if (was) { litText.delete(was); litRanges.delete(n); }
      if (range) { const lit = new StaticRange(range); litText.add(lit); litRanges.set(n, lit); }
    }
  }
  function unlight() {
    for (const shape of clockEls.values()) { clock.drop(shape); shape.remove(); }   // every animation it was given cancelled first (../flash-fade.js play)
    clockEls.clear();
    clockDrawn = new Set();
    clockLit.clear();
    clockLines.clear();
    clock.reset();
    for (const range of litRanges.values()) litText?.delete(range);
    litRanges.clear();
  }
  /** The lines that sounded at one moment, line -> what lit it: lit together, and fading as one. `joined`: those in
   *  one statement with the line before (flash-fade.js hit). */
  function flashLines(lines, joined = new Set()) {
    const s = (hooks.flashStyle?.() ?? "clockwork") === "standard";
    if (s !== standard) body.classList.toggle("flash-standard", (standard = s));   // said once, as the style changes
    for (const n of lines.keys()) clockLines.flash(n);
    if (clock.hit(lines, performance.now(), joined)) clockDraw();   // lines that sounded apart: a shape each
  }
  /** The lines to keep lit between their flashes, line -> what lit it, all of them each time (the deck's setHeld). */
  function setHeld(lines) { clock.keep(lines, docOf()); }

  // The blocks' guides, as the editor's (../flash-fade.js blockGuides): each block's line from its do to its end, the
  // line its lit shape draws, an element of its own behind the code and under the lit shapes. Only while its code is
  // being edited (its editor on the page): beside code shown to be read and played they were lines that said nothing
  // (Sam, 13 Dec 2026). Worked out again only when the code is drawn again or the body changes size (its long lines
  // may wrap differently), never as the card plays; hidden with the preference off (style.css .no-guides).
  const guides = [];
  function drawGuides() {
    const at = inBody(), first = editing && view?.dom.isConnected ? rowAt(1) : null;
    const boxes = first ? blockGuides({ doc: docOf(), rowsOf: (n) => clockRows(n, at), k: lineScale(first) }).map(guideBox) : [];
    while (guides.length > boxes.length) guides.pop().remove();
    while (guides.length < boxes.length) { const g = el("div", "sp-block-guide"); g.setAttribute("aria-hidden", "true"); body.insertBefore(g, body.firstChild); guides.push(g); }   // first: under the shapes
    boxes.forEach((b, i) => {
      const g = guides[i], where = `${b.left} ${b.top} ${b.width} ${b.height}`;
      if (g.sp_at !== where) { Object.assign(g.style, { left: `${b.left}px`, top: `${b.top}px`, width: `${b.width}px`, height: `${b.height}px` }); g.sp_at = where; }   // written only as it moves
    });
  }
  // the code drawn again (the block, the editor, a new size): its guides, and its lit lines' shapes where they are now
  const redraw = () => { if (!body.clientWidth) return; drawGuides(); if (clockLit.size) clockDraw(); };
  if (typeof ResizeObserver === "function") new ResizeObserver(redraw).observe(body);
  document.fonts?.ready.then(redraw);   // the code's font in: its characters' width

  // Play flashes the card's code, as Run does the editor's (../run-kick.js), in the shapes its lines are lit in now
  // (../flash-fade.js runOutlines): laid in the body as Play is pressed, and left there, faded out, until the next.
  // In the Clockwork style the lit shapes' edges flash with it, as the editor's do (../flash-fade.js runEdge).
  let kicked = [];
  function kick() {
    const doc = docOf(), lines = [], at = inBody(), first = rowAt(1);
    for (let n = 1; n <= doc.lines; n++) lines.push(n);
    const k = first ? lineScale(first) : 1;
    const outlines = runOutlines({ lines, lit: clockList(doc), byOf: clock.byOf, rowsOf: clockLitRows(doc, at, k), endOf: (n) => clockEnd(doc, n), lastOf: (n) => statementEnd(doc, n), k, apart: clock.apart });
    const look = hooks.runFlash?.() ?? null;
    kicked = cardKick(body, outlines, view && editing ? view.dom : block, look, kicked);
    if (look && (hooks.flashStyle?.() ?? "clockwork") === "clockwork") clock.runEdge(getComputedStyle(body).getPropertyValue(look.plain ? "--WindowForeground" : "--HighlightedBackground").trim());   // as the editor's (editor.js flash)
  }

  // the element a list last gave, lit where the list is written (../look-spans.js) until it gives another, as the
  // editor's is (editor.js lookLayer), by the same patch and fades (../look-fade.js): it comes up over a moment, and
  // the element its list leaves fades out over the List element trail (hooks.lookTrail). One light for each thread
  // reading a list (lookLight). A patch is made the first time its element is lit and then left in place, unseen, so a
  // card going round a list still changes nothing in the page, its lights being animations of those patches' opacity
  // and no more. A light lasts as long as its list is read (lookHold) and goes out by itself. All gone when the card
  // stops, or its code is edited.
  const lights = new Map();    // a light's key (lookLight) -> { patch: the one it is on, at: since when, read }
  const patches = new Map();   // an element's place and text -> { els: a patch a row it is drawn on, where, fades }
  const fadePatch = (patch, fade) => { patch.fades.forEach((f) => f.cancel()); patch.fades = patch.els.map(fade); };
  function look(places) {
    const text = code();
    const s = lookSpan(text, places);
    if (!s) return;
    const start = text.lastIndexOf("\n", s.from - 1) + 1, row = rowAt(text.slice(0, start).split("\n").length);
    const range = row && textRange(row, [s.from - start, s.to - start]);
    if (!range) return;
    const letters = text.slice(s.from, s.to), id = `${s.from} ${s.to} ${letters}`, now = performance.now();
    let patch = patches.get(id);
    if (!patch) {
      // in the font of the element's own letters (the body's is not the code's), in the colour they are written in;
      // inverted (Invert list elements, hooks.lookInvert) it shows them in the card's ground on that colour
      const written = getComputedStyle(range.startContainer.parentElement);
      patch = { els: [], where: "", fades: [], track: parseFloat(written.letterSpacing) || 0, font: written.font, ink: written.color };
      patches.set(id, patch);
    }
    // where the element is now (the card may have been resized, zoomed or maximised since), a patch a row where it
    // wraps, each over its row's letters: written only if it has moved
    const at = inBody(), pieces = rowPieces(row, [s.from - start, s.to - start], text.slice(start, text.indexOf("\n", start) + 1 || undefined));
    const boxes = pieces.map((p) => ({ ...at.box(p.rect), track: patch.track })), where = boxes.map((b) => `${b.left} ${b.top} ${b.width} ${b.height}`).join(" ");
    if (patch.where !== where) {
      while (patch.els.length > pieces.length) patch.els.pop().remove();
      while (patch.els.length < pieces.length) {
        const el = newLookPatch();
        el.style.font = patch.font;
        if (hooks.lookInvert?.()) el.classList.add("sp-look-invert");
        body.appendChild(el);
        patch.els.push(el);
      }
      pieces.forEach((p, i) => placeLookPatch(fillLookPatch(patch.els[i], p.text, patch.ink), boxes[i]));
      patch.where = where;
    }
    const key = lookLight(s.list, places), trail = hooks.lookTrail?.() ?? LOOK_TRAIL.ms;
    let light = lights.get(key);
    if (!light) lights.set(key, (light = { patch: null, at: now, read: undefined }));
    if (light.patch !== patch) {
      if (light.patch) { const level = lookLevel(light.at, now); fadePatch(light.patch, (el) => lookFadeOut(el, level, now, trail)); }
      light.patch = patch;
      light.at = now;
    }
    light.read = lookHold(light.read, now);
    fadePatch(patch, (el) => lookFadeIn(el, light.at, now - light.at + light.read.hold, trail));   // out by itself when the list is read no more
  }
  function unlook() {
    for (const patch of patches.values()) patch.els.forEach((el) => el.remove());
    patches.clear();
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
    // the height of what shows (Safari's toolbar floats over the layout viewport's foot, and moves)
    const vv = window.visualViewport;
    const fit = () => {
      if (!art.isConnected) return maximise(false);
      const z = scaleOf(art), { top: y, height: h } = visiblePage();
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
    b.querySelector("svg").innerHTML = inner(on ? "minimize" : "maximize");
    api.onMaximise?.(on);
    max?.fit();
    if (!art.isConnected) return;
    if (on) b.focus({ preventScroll: true }); else art.scrollIntoView({ block: "nearest" });
  }
  // From the button or Escape, the card grows from its place to its new box and back (card.css, qs-max): a view
  // transition, which makes the change a frame later, once it has a picture of the card as it was. Instant with
  // reduced motion and where the browser has none, and whenever the card goes back for another reason (put away, the
  // screen becoming a phone's).
  const calm = () => document.body.classList.contains("reduce-motion") || matchMedia("(prefers-reduced-motion: reduce)").matches;
  let moving = null, turning = null;   // the transition under way, and where it is taking the card until it has
  function turn(on) {
    if (!document.startViewTransition || calm()) return maximise(on);
    moving?.skipTransition();   // a press during one: that change is made at once, this one is animated
    art.style.viewTransitionName = "qs-max";
    document.documentElement.classList.add("qs-max-moving");
    turning = on;
    const t = (moving = document.startViewTransition(() => { turning = null; maximise(on); }));
    t.ready.catch(() => {});   // skipped (the page hidden, another transition): the change is still made
    t.finished.finally(() => {
      if (moving !== t) return;
      moving = null;
      art.style.viewTransitionName = "";
      document.documentElement.classList.remove("qs-max-moving");
    });
  }
  // Escape, from in the card or, while it is the window, from anywhere: heard first, on the window, before a page's own
  // Escape (the app closes a site page with it)
  const escape = (e) => {
    if (e.key !== "Escape" || !(art.classList.contains("qs-max-screen") || e.composedPath().includes(art))) return;
    e.stopPropagation();
    turn(false);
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
    code, setCode, flashLines, setHeld, look,
    get edited() { return code() !== original; },
    /** Playing or not: the border, the rings (readFrame gives the card's scope stream), Stop live; Play stays Play — pressed again, the code runs again. */
    setPlaying(on, readFrame = null) {
      art.classList.toggle("playing", on);
      tp.setPlaying(on, readFrame);
      if (on) { live(); strip.start(); } else { strip?.stop(hooks.now?.() ?? null); scopes.clear(); unlook(); unlight(); }   // stopped: its loops' scopes go with it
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
