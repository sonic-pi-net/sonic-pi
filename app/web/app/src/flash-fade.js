// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// A line's flash fading after its sound (editor.js flashLine; main.js flashPrefs): its wash behind the code and its
// dot in the gutter, at their brightest as the line sounds and fading together over Flash fade, a hit on a line still
// fading starting it again. Each is an element whose opacity the browser fades (Web Animations), started at its
// line's latest hit, so a wash and its dot never part, and the lines that sounded at one moment fade as one.
// Nothing here runs as a flash fades. The browser fades an element's opacity on its own (its compositor), without
// painting the code again. Stepped by hand on each frame, as CSS highlights in 16 steps, each step had the browser
// paint the lit lines' text again: five times the raster work of the flash before it, and a playing piece stuttered
// on a Mac's screen (2026-12-08).
// CodeMirror hears of a flash only when its line lights and when it goes out (editor.js flashField, lit-lines.js),
// so an element is made as its line lights and taken away as it goes out, and a hit on a lit line only starts its
// fades again.
// The wash: in a layer behind the code (CodeMirror's, as the selection is), from the code's first character to its
// last, as tall as its text. The caret's line's band lies over the layers (editor.js's theme), so a wash shows
// through it, muted.
// The dot: the line's number again, lit in the colour of what lit its line, in a gutter of no width after the line
// numbers, over the number; on the caret's line, the band after its block filled (style.css .sp-flash-dot-mark). The line numbers still mark the line (sp-flash-dot) for what reads it.
// Each wash and dot says its line (data-line) and what lit it (data-by).
// With Reduce animations on, a lit line is at its brightest for as long as it is lit (native's hold).
import { GutterMarker, RectangleMarker, gutter, layer } from "@codemirror/view";
import { EditorSelection, MapMode, RangeSet, StateEffect } from "@codemirror/state";
import { FLASH_EASING, codeSpan } from "./flash.js";
import { shapeOutlines } from "./kick-shape.js";

// A lit shape stands PAD_X px off its code at each side, and Run's flash and the selection are drawn in the lit
// shapes themselves (runOutlines), so they are one outline. Above and below it fills its line less GAP / 2 at each:
// two shapes on neighbouring lines are always GAP apart and never overlap. Its corners are cut CUT px. These, its
// edge's width and its dashes are a line of LINE_REF px's, the editor's at its default size; on another line all of
// them are scaled by its height over LINE_REF (k), so a card's shapes, on smaller code, have the editor's proportions
// and do not crowd their code (Sam, 12 Dec 2026).
export const LINE_REF = 36;
export const PAD_X = 11;   // px, on a line of LINE_REF (selection-shapes.js draws in from it)
const GAP = 6, CUT = 7;

// A held line (hold, below: what it started is still going) fades to REST and stays there, not out.
const REST = 0.5;
// A hit comes up, it does not snap on: from where the line rests to its brightest over ATTACK_MS, eased, then the
// fade. An instant jump to full, on every hit of a line already lit, was harsh to watch (Sam, 12 Dec 2026).
const ATTACK_MS = 110;
// A hit is also said by its shape's edge: the edge is dashes (style.css .sp-flash-body, DASH_PERIOD px a dash and
// its gap), and each hit moves them one step round the perimeter, as a clock's hand moves on a tick: DASH_STEP px in
// DASH_MS at an even speed, then still until the next. They stay where a tick leaves them. On a line that is held
// lit this is all a hit does: its brightness stays where it rests, so a loop going round ticks its edge on and does
// not blink. (Dashes that ran on and eased to a stop after each hit were queasy to watch: Sam, 12 Dec 2026.)
// A tick is a moment's, not a line's or a drawing's: a shape round several lines moves one step when any of them
// sound together, not one each, and a shape drawn again (a line beside it lit or went out, so its outline changed)
// has its dashes where they were, moving only if its tick is still under way. Counted per line that sounded, and
// again at each drawing, the dashes of three samples in a loop lurched out of time with the loop's own (12 Dec 2026).
const DASH_PERIOD = 20, DASH_STEP = 5, DASH_MS = 80;   // on a line of LINE_REF: scaled by k (dashes, below)
const RUN_EDGE_MS = 600;
// a block's: a live loop's ("block"), a with_fx's ("fx") or an in_thread's ("thread"), which differ in how they are
// drawn only (style.css). A live loop's edge is dashes, ticked on each round; a with_fx's and an in_thread's, open for
// as long as their block lasts with no rounds to tick, a solid line.
const isBlock = (by) => by === "block" || by === "fx" || by === "thread";
const isSolid = (by) => by === "fx" || by === "thread";
const fade = (to, ms) => [{ opacity: to, easing: "cubic-bezier(0.3, 0, 0.3, 1)" }, { opacity: 1, offset: Math.min(0.4, ATTACK_MS / ms), easing: FLASH_EASING }, { opacity: to }];

// A line that goes on with the one before (that one ends in a comma, a backslash or an open bracket: a call's options
// over several lines) is part of the statement that one starts: a block's do may be on its last line.
const CONTINUED = /[,\\([{]\s*$/;
/** The last line of the statement line n is part of: n, or the last of the lines that go on from it. */
export function statementEnd(doc, n) {
  let i = n;
  for (let k = 0; k < 200 && i < doc.lines && CONTINUED.test(doc.line(i).text); k++) i++;
  return i;
}

/** The line a block opened on `n` ends on: the next line at its indent, when that starts with `end`. The do may be on
 *  the last line of the statement `n` starts (a call's options over several lines). 0 if `n` opens no block, or its
 *  end is not found. */
export function blockEndLine(doc, n) {
  const indent = /^\s*/.exec(doc.line(n).text)[0], last = statementEnd(doc, n);
  if (!/\bdo\b(\s*\|[^|]*\|)?\s*(#.*)?$/.test(doc.line(last).text)) return 0;
  for (let m = last + 1; m <= doc.lines; m++) {
    const t = doc.line(m).text;
    if (!t.trim()) continue;
    const ind = /^\s*/.exec(t)[0];
    if (ind.length < indent.length) return 0;
    if (ind === indent) return /^\s*end\b/.test(t) ? m : 0;
  }
  return 0;
}
// A hit's glow: round the shape, its own outline (so every edge is parallel to the shape's and every cut at 45
// degrees) drawn GLOW_WIDTHS wide, one band over another, each faint: together a light that is strongest at the
// shape's edge and falls away from it, with no line or hard edge of its own. It comes up and goes over GLOW_MS, all
// the bands as one. Opacity alone.
const GLOW_WIDTHS = [5, 10, 16, 22], GLOW_MS = 900;
const RINGS = GLOW_WIDTHS.map(() => 0);   // each band on the shape's own outline
const RING_LIT = [{ opacity: 0, easing: "ease-out" }, { opacity: 0.09, offset: 0.3, easing: "ease-in-out" }, { opacity: 0 }];

/**
 * What lights, rests and ticks a lit line's elements, whoever draws them: the editor's layers (flashFade, below) and
 * a card's shapes (ui/card.js). Animations only: an element's style is never written as it plays, so a card, which
 * is in the page and not in a shadow root, changes nothing there (shadow.js).
 * @param still   still(): Reduce animations is on
 * @param fadeMs  fadeMs(): Flash fade, in ms
 * @param litLines  the lit lines' tracker (lit-lines.js), which keep() holds lines in
 */
export function flashCore({ still, fadeMs, litLines }) {
  const hits = new Map();    // line -> { at: when it last sounded, by: what lit it ("sound", "block", "midi", ...) }
  const shown = new Map();   // line -> Set of its washes and its dot, as drawn
  const held = new Map();    // line -> what lit it: the lines kept lit between their flashes (hold)
  // n: lines n - 1 and n have sounded at different moments, so are never one shape (litShapes). Marked as the moments
  // come (hit), and kept until the code changes: three drum lines played on different steps, drawn as one shape
  // while all three were lit, made it jump to a new outline in a rhythm of its own on every step (Sam, 12 Dec 2026)
  const apart = new Set();
  const ticked = new Map();  // a shape's first line -> its dashes' last tick, { from, to, at }: px round the shape, and the moment it was for. Kept by line, so a shape drawn again has its dashes where they were
  // a shape's dashes moved one step on for the moment `at`: once, whichever of its lines sounded then, however often it is asked
  const tick = (line, at) => {
    const t = ticked.get(line);
    if (t && at <= t.at) return;
    const from = t ? t.to % DASH_PERIOD : 0;
    ticked.set(line, { from, to: from + DASH_STEP, at });
  };
  // its edge where its last tick left it, or on its way there if that tick is still under way
  const dashes = (el) => {
    const t = ticked.get(Number(el.dataset.line));
    if (!t) return;
    const k = el.sp_k ?? 1;
    el.sp_tick?.cancel();
    // both ways: at its start for a hit still to come, and left where it ends, which is where it rests
    el.sp_tick = el.sp_edge.animate([{ strokeDashoffset: `${-t.from * k}px` }, { strokeDashoffset: `${-t.to * k}px` }], { duration: DASH_MS, easing: "linear", fill: "both" });
    el.sp_tick.startTime = t.at;
  };
  const byOf = (n) => hits.get(n)?.by ?? held.get(n) ?? "sound";
  // an element's last hit: a shape's, the latest of its lines' (a run of lines is lit by whichever of them sounded)
  const lastHit = (el, n = Number(el.dataset.line)) => (el.sp_lines ?? [n]).map((m) => hits.get(m)).reduce((a, b) => (b && (!a || b.at > a.at) ? b : a), undefined);
  // an element rests lit while any line it is the shape of is held (a Shape's lines; a dot's one)
  const resting = (el) => (el.sp_lines ?? [Number(el.dataset.line)]).some((n) => held.has(n));
  // an element left at a level: an animation that has ended there, not its style written
  const level = (el, v) => { el.animate([{ opacity: v }, { opacity: v }], { duration: 1, fill: "forwards" }); };
  const rest = (el) => { for (const a of el.getAnimations()) a.cancel(); level(el, still() ? 1 : REST); };

  /** A wash or a dot lit from `at`: fading on Flash fade's curve, or held (Reduce animations). Each hit starts a fade
   *  of its own, the one before cancelled. Moving a running fade's start instead left a line hit again while lit dark
   *  on a Mac's screen, though not in a headless browser (2026-12-08). Started at `at`, on the document's timeline
   *  (performance.now()'s): a line's wash and dot at the same moment, whenever each was made. */
  const light = (el, at) => {
    for (const a of el.getAnimations()) a.cancel();
    if (still()) return level(el, 1);
    const to = resting(el) ? REST : 0;   // at rest it is out (style.css), or held at REST
    const ms = fadeMs();
    // a held shape stays as bright as it rests, its edge's dashes saying the hit. A with_fx's edge is a solid line
    // (style.css), with no dashes to move: it comes up and falls back to its rest, or one inside a live loop, started
    // again on every round, showed nothing at all as the loop went round
    if (!to || !el.sp_edge || isSolid(el.dataset.by)) el.animate(fade(to, ms), { duration: ms, fill: to ? "both" : "backwards" }).startTime = at;
    else level(el, to);
    if (el.sp_edge) { tick(Number(el.dataset.line), at); dashes(el); }
    (el.sp_rings ?? []).forEach((ring) => {   // a shape's (shapeEl, below)
      for (const a of ring.getAnimations()) a.cancel();
      ring.animate(RING_LIT, { duration: GLOW_MS }).startTime = at;
    });
  };
  const show = (n, el) => {
    const hit = lastHit(el, n);
    if (!shown.has(n)) shown.set(n, new Set());
    shown.get(n).add(el);
    if (el.dataset.line !== String(n)) el.dataset.line = n;   // said only as they change: an element shown again says nothing new
    if (el.dataset.by !== byOf(n)) el.dataset.by = byOf(n);
    if (el.sp_edge) dashes(el);   // where its line's dashes were left
    if (!hit && resting(el)) rest(el);   // lit by being held, not by a hit (an edit put its line out and it is held still): no flash
    else light(el, hit?.at ?? performance.now());
    return el;
  };

  const NS = "http://www.w3.org/2000/svg";
  return {
    hits, shown, held, ticked, byOf, show,
    /** A shape's element (litShapes's): an <svg> over its box, with the ground behind it, so what is behind the code
     *  there does not show through, then its faint fill and its edge (style.css .sp-flash-wash). Not yet lit: show. */
    shapeEl({ o, line, kind, rings, also, k = 1 }) {
      const pad = 1, left = o.left - pad, top = o.top - pad, width = o.right - o.left + 2 * pad, height = o.bottom - o.top + 2 * pad;
      const svg = document.createElementNS(NS, "svg");
      svg.setAttribute("class", `sp-flash-wash${kind ? ` sp-flash-${kind}` : ""}`);
      svg.setAttribute("aria-hidden", "true");
      svg.sp_lines = [line, ...also];
      svg.sp_k = k;
      svg.style.setProperty("--k", k);   // its edge's width and dashes (style.css .sp-flash-body)
      svg.setAttribute("viewBox", `${left} ${top} ${width} ${height}`);
      Object.assign(svg.style, { left: `${left}px`, top: `${top}px`, width: `${width}px`, height: `${height}px` });
      const path = (name, d = o.d) => { const p = document.createElementNS(NS, "path"); p.setAttribute("class", name); p.setAttribute("d", d); svg.append(p); return p; };
      svg.sp_rings = rings.map((d, i) => { const p = path("sp-flash-ring", d); p.style.strokeWidth = `${GLOW_WIDTHS[i] * k}px`; return p; });   // under the shape: its glow
      path("sp-flash-ground");
      svg.sp_edge = path("sp-flash-body");
      return svg;
    },
    /** An element no longer drawn, though still in the page (a card's, kept for when its shape is lit again): out,
     *  and no longer its lines'. */
    drop(el) {
      for (const a of el.getAnimations()) a.cancel();
      for (const n of el.sp_lines ?? [Number(el.dataset.line)]) shown.get(n)?.delete(el);
    },
    /** Nothing lit, held or ticked: its code has changed, or stopped. */
    reset() { hits.clear(); shown.clear(); held.clear(); ticked.clear(); apart.clear(); },
    apart,
    /** The code edited: the marks of which lines have sounded apart (hit) go with their lines. `map(n)`: line n's
     *  number now, or 0 if it was taken out. */
    moved(map) {
      const was = [...apart];
      apart.clear();
      for (const n of was) { const m = map(n); if (m) apart.add(m); }
    },
    /** The lines to keep lit between their flashes: what each started is still going (main.js paintHeld,
     *  alive-lines.js). `lines`: all of them, each time, line -> what lit it, in `doc` (its lines' text: doc.line(n).text);
     *  a block's end line comes with its header, from the runtime's flash record. Lines newly held light, without a
     *  flash, with `options` (the editor's wash and dot); lines no longer held fade out. */
    keep(lines, doc, options = {}) {
      const now = new Map();
      for (const [n, by] of lines) if (n >= 1 && n <= doc.lines && !now.has(n)) now.set(n, by);
      if (now.size === held.size && [...now].every(([n, by]) => held.get(n) === by)) return;
      const was = new Map(held);
      this.hold(now);
      for (const n of was.keys()) if (!now.has(n)) litLines.release(n);
      for (const n of now.keys()) if (!was.has(n)) litLines.hold(n, options);
    },
    /** Run: every lit shape's edge goes to the text's colour, dashed, and eases back to its own, so the loops, the fx
     *  and the sounding lines all say the one thing, that the whole code was run (Sam, 12 Dec 2026). `ink`: the
     *  colour, as the theme has it now. An animation of each edge, so a card changes nothing in the page. */
    runEdge(ink, at = performance.now()) {
      for (const els of shown.values()) for (const el of els) {
        if (!el.sp_edge || !el.isConnected || el.sp_ran === at) continue;
        el.sp_ran = at;   // a shape of several lines once
        // a solid edge (a with_fx's, an in_thread's) stays solid: dashed, it read as a sound's for the moment
        const k = el.sp_k ?? 1, on = isSolid(el.dataset.by) ? { stroke: ink } : { stroke: ink, strokeDasharray: `${14 * k}px ${6 * k}px` };
        el.sp_run?.cancel();
        el.sp_run = el.sp_edge.animate([{ ...on, offset: 0 }, { ...on, offset: 0.55, easing: "ease-out" }, {}], { duration: RUN_EDGE_MS });
        el.sp_run.startTime = at;
      }
    },
    /** The lines kept lit between their flashes, line -> what lit it (editor.js setHeld): each rests at REST where it
     *  would have gone out, and one no longer held fades out from there. A fade under way is started again from its
     *  hit, so that it ends where the line now rests. */
    hold(next) {
      const changed = [];
      for (const n of held.keys()) if (!next.has(n)) changed.push(n);
      for (const n of next.keys()) if (!held.has(n)) changed.push(n);
      held.clear();
      for (const [n, by] of next) held.set(n, by);
      // each element once: a shape of several lines is shown for each of them, and seen again for its next line it
      // took the fade out it had just been given for a fade under way, and lit up to full from its hit (13 Dec 2026)
      const els = new Set();
      for (const n of changed) for (const el of shown.get(n) ?? []) els.add(el);
      for (const el of els) {
        if (!el.isConnected || still()) continue;   // Reduce animations: lit in full for as long as its line is
        const fading = el.getAnimations().some((a) => a.playState === "running");
        if (fading) light(el, lastHit(el)?.at ?? performance.now());
        else if (resting(el)) rest(el);
        else { for (const a of el.getAnimations()) a.cancel(); el.animate([{ opacity: REST }, { opacity: 0 }], { duration: fadeMs(), easing: FLASH_EASING }); }
      }
    },
    /** The lines that sounded at one moment, `at` (performance.now()), line -> what lit it: lit again. True if this is
     *  the first moment a line has sounded without its neighbour (apart): the shapes are to be worked out again. */
    hit(lines, at) {
      let parted = false;
      const part = (n) => { if (!apart.has(n)) { apart.add(n); parted = true; } };
      for (const n of lines.keys()) { if (!lines.has(n - 1)) part(n); if (!lines.has(n + 1)) part(n + 1); }
      for (const [n, by] of lines) {
        hits.set(n, { at, by });
        const els = shown.get(n);
        for (const el of els ?? []) {
          if (!el.isConnected) { els.delete(el); continue; }   // a wash CodeMirror has taken away
          if (el.dataset.by !== by) el.dataset.by = by;
          light(el, at);
        }
      }
      return parted;
    },
  };
}

/** A line's code's boxes as a lit shape stands them, on a line of k: on whole pixels, the first reaching up and the
 *  last down to GAP / 2 inside the line's own top and bottom. `row`: the line as litShapes' rowsOf gives it, null
 *  (or no boxes) for a line of no code, which gives null; its `inset`, [left, right] px on a line of LINE_REF if it
 *  has one, draws its sides in by so much, where it stops inside its line's code (selection-shapes.js). */
export function litBoxes(row, k = 1) {
  if (!row?.boxes.length) return null;
  const boxes = row.boxes.map((o) => { const left = Math.round(o.left), top = Math.round(o.top); return { left, top, width: Math.round(o.left + o.width) - left, height: Math.round(o.top + o.height) - top }; });
  const top = Math.round(row.top + (GAP * k) / 2), bottom = Math.round(row.bottom - (GAP * k) / 2), a = boxes[0], z = boxes[boxes.length - 1];
  a.height += a.top - top; a.top = top;
  z.height = bottom - z.top;
  if (row.inset) { const [l, r] = row.inset.map((v) => Math.round(v * k)); a.inL = l; z.inR = r; }   // its outline's sides, not its box (kick-shape.js)
  return boxes;
}

/** The editor's line n as the lit shapes measure it (litShapes rowsOf): its code's boxes, one a row for a wrapped
 *  line, and the line's own top and bottom, in its layers' pixels; null for a line of no code. `range`, [from, to] in
 *  the document, measures that part of the line in place of its code (selection-shapes.js); null if it is empty. */
export function editorRow(view, n, range = null) {
  const line = view.state.doc.line(n), span = range ? [range[0] - line.from, range[1] - line.from] : codeSpan(line.text);
  if (!span || span[1] <= span[0]) return null;
  const boxes = RectangleMarker.forRange(view, "", EditorSelection.range(line.from + span[0], line.from + span[1]));
  const block = view.lineBlockAt(line.from), pad = view.documentPadding.top;   // a line block's top is from the document's top, which is the content's padding below the layer's
  return { boxes, top: block.top + pad, bottom: block.top + pad + block.height };
}

/** A block's line down its left from its do to its end, on a line of k: the line a lit block draws (litShapes) and
 *  the block's guide where it is not lit (blockGuides), worked out here alone so the two are always the same line.
 *  `rows` the do's boxes (litBoxes), every row of its call; `endBoxes` the end's. It leaves the do where its bottom
 *  left corner's cut meets its bottom edge, below the rows from the first that reach as far left as it (a call's
 *  lines step in under its options), and lands on the end's top edge. { x, top, bottom, o1, o2: the do's and the
 *  end's outlines }, or null where either is not one shape. */
function blockBar(rows, endBoxes, k) {
  const padX = PAD_X * k, r = CUT * k;
  const dos = endBoxes?.length === 1 ? shapeOutlines(rows, { r, padX, padY: 0 }) : [];
  if (dos.length !== 1) return null;
  const [o1] = dos, [o2] = shapeOutlines(endBoxes, { r, padX, padY: 0 }), side = rows[0].left - padX;
  let j = 0;
  while (j + 1 < rows.length && rows[j + 1].left - padX <= side + r) j++;
  const top = j + 1 < rows.length ? (rows[j].top + rows[j].height + rows[j + 1].top) / 2 : o1.bottom;   // the rows' edge, as kick-shape.js meets them
  return { x: side + Math.min(r, (top - o1.top) / 2), top, bottom: o2.top, o1, o2 };   // x: where the cut meets the bottom edge (kick-shape.js r)
}

/**
 * The lit lines' shapes, as outlines: which lines are one shape, and each shape's path. Pure of where they are drawn.
 * @param lines   the lit lines to draw, in order
 * @param byOf    byOf(n): what lit line n
 * @param rowsOf  rowsOf(n): line n as it is drawn, { boxes: its code's, one a row (a wrapped line has several), top,
 *                bottom: the line's own }, or null for a line of no code
 * @param endOf   endOf(n): the line a block opened on n ends on, if that is lit with it; else 0
 * @param lastOf  lastOf(n): the last line of the statement n starts, its do's (statementEnd); n, if not given
 * @param k       the lines' height over LINE_REF: the shapes' measures are scaled by it
 * @param apart   n: lines n - 1 and n have sounded at different moments (flashCore apart), so are not one shape
 * @returns [{ o: the outline (kick-shape.js), line, kind: "block" or "", rings: its glow's paths, also: its other lines, k }]
 */
export function litShapes({ lines, byOf, rowsOf, endOf, lastOf = (n) => n, k = 1, apart = new Set() }) {
  const out = [], joined = new Set(), lit = new Set(lines);   // joined: the lines a block above has taken in (its call's, its end)
  const padX = PAD_X * k, r = CUT * k;
  const boxesOf = (n) => litBoxes(rowsOf(n), k);
  // the boxes' outlines as shapes, each with its rings: the same boxes outlined further out
  const shapes = (boxes, n, kind, also = []) => {
    const further = RINGS.map((g) => shapeOutlines(boxes, { r, padX: padX + g * k, padY: g * k }));
    shapeOutlines(boxes, { r, padX, padY: 0 }).forEach((o, i, all) => out.push({ o, line: n, kind, rings: further.map((os) => (os.length === all.length ? os[i].d : "")).filter(Boolean), also, k }));
  };
  // Lit lines one after another, lit by the same kind of thing and only ever sounded together (a chord written a
  // note a line), are one shape, as Run's border is one round the lines it ran. Lines that have sounded at different
  // moments are a shape each, each lit as it sounds. A block's do and end stay their own shape.
  let run = null;   // { boxes, first, last, by }
  const flush = () => { if (run) shapes(run.boxes, run.first, "", run.also); run = null; };
  for (const n of lines) {
    if (joined.has(n)) continue;
    const boxes = boxesOf(n);
    if (!boxes) continue;
    // A block's do and its end, lit at the same moment, are one shape: the do's outline, the end's, and one line
    // between them down the block's left (blockBar), as a block is drawn in Scratch, the do's cut turning into it.
    // The end is the next line at the do's indent that starts with `end`; the shape is the do line's, so it fades
    // with it. The do may be more than a row: its line wrapped, or a call whose options go on over more lines, its do
    // on the last, all of them lit with it and in its shape. Joined only from a do on one row, a do wrapped onto more
    // on a phone had no line down (Sam, 13 Dec 2026).
    const by = byOf(n), end = isBlock(by) ? endOf(n) : 0, last = end ? lastOf(n) : n;
    let rows = boxes;
    for (let m = n + 1; m <= last && rows; m++) rows = lit.has(m) && byOf(m) === by ? [...rows, ...(boxesOf(m) ?? [])] : null;
    const bar = end && rows ? blockBar(rows, boxesOf(end), k) : null;
    if (bar) {
      const { o1, o2, x, top: y } = bar;
      const o = { d: `${o1.d}M${x} ${y}L${x} ${o2.top}${o2.d}`, left: Math.min(o1.left, o2.left), top: o1.top, right: Math.max(o1.right, o2.right), bottom: o2.bottom };
      const also = Array.from({ length: last - n }, (_, i) => n + 1 + i);
      flush();
      out.push({ o, line: n, kind: "block", rings: [], also, k });
      for (const m of [...also, end]) joined.add(m);
    } else {
      if (run && run.last === n - 1 && run.by === by && !apart.has(n)) { run.boxes.push(...boxes); run.also.push(n); run.last = n; }
      else { flush(); run = { boxes, first: n, last: n, by, also: [] }; }
    }
  }
  flush();
  return out;
}

const RUN = "run";   // what a line not lit is lit by, to runOutlines: all the same, so a run of them is one shape

/** Run's flash and the selection (run-kick.js, selection-shapes.js), in the shapes the code is lit in now: each lit
 *  line in the shape litShapes gives it, the same outline, so their edges are the lit shapes' edges and nothing of
 *  theirs shows a few px off under them (Sam, 12 Dec 2026: "geometrically equivalent"); each run of lines not lit,
 *  one shape round them, as all the code is when nothing is lit. litShapes's arguments, with `lines` all the lines
 *  lit up and `lit` those of them in their lit shapes; `endOf` and `apart` are asked only of those. Returns the
 *  outlines. */
export function runOutlines({ lines, lit, byOf, rowsOf, endOf, lastOf, k = 1, apart = new Set() }) {
  const on = new Set(lit);
  return litShapes({
    lines, byOf: (n) => (on.has(n) ? byOf(n) : RUN), rowsOf, endOf: (n) => { const m = on.has(n) ? endOf(n) : 0; return on.has(m) ? m : 0; }, lastOf, k,
    apart: { has: (n) => on.has(n) && apart.has(n) },
  }).map((s) => s.o);
}

/**
 * The blocks' guides: each block's line from its do to its end, the line its lit shape draws (blockBar), so a block
 * lit lays its line over its guide exactly and the two never look a little different (Sam, 13 Dec 2026). One a
 * block, from its first line: a call's later lines, its do on the last, are its first line's block.
 * @param doc     the code, as blockEndLine reads it
 * @param from    the first line drawn: the blocks that end before it are left out
 * @param to      the last line drawn: the blocks that start after it are left out
 * @param rowsOf  litShapes's rowsOf, for the blocks' first lines, their calls' lines and their ends
 * @param k       the lines' height over LINE_REF
 * @returns [{ line, end, x, top, bottom, k }]: the line's middle, and where it starts and stops
 */
export function blockGuides({ doc, from = 1, to = doc.lines, rowsOf, k = 1 }) {
  const out = [];
  for (let n = 1; n <= to; n++) {
    if (n > 1 && CONTINUED.test(doc.line(n - 1).text)) continue;
    const end = blockEndLine(doc, n);
    if (!end || end < from) continue;
    const rows = [];
    for (let m = n, last = statementEnd(doc, n); m <= last; m++) rows.push(...(litBoxes(rowsOf(m), k) ?? []));
    const bar = rows.length ? blockBar(rows, litBoxes(rowsOf(end), k), k) : null;
    if (bar) out.push({ line: n, end, x: bar.x, top: bar.top, bottom: bar.bottom, k });
  }
  return out;
}
/** A guide's box (blockGuides): as wide as a lit block's line is drawn (style.css .sp-flash-body, 2px on a line of
 *  LINE_REF), its middle on the line's. */
export const guideBox = (g) => ({ left: g.x - g.k, top: g.top, width: 2 * g.k, height: g.bottom - g.top });

/**
 * The fade, in the editor.
 * @param lit     lit(state): the lit lines, line -> { wash, dot } (editor.js flashField)
 * @param still   still(): Reduce animations is on
 * @param fadeMs  fadeMs(): Flash fade, in ms
 * @returns {{ washes, dots, hit, regroup, keep, runEdge, outlines, shapesChanged }} washes and dots, the extensions
 *   (dots just before the line numbers); hit(lines, at), lines that sounded at `at` (performance.now()), line -> what
 *   lit it: their fades started again, and true if the shapes are to be drawn again, by a transaction with regroup's
 *   effect
 */
export function flashFade({ lit, still, fadeMs, litLines }) {
  const core = flashCore({ still, fadeMs, litLines });
  const regroup = StateEffect.define();   // the lines that are one shape have changed (core.hit): the shapes drawn again
  const { hits, shown, held, ticked, byOf, show } = core;
  // the line of the `end` that closes the block opened on line n, if it is lit by the block as well; else 0
  const blockEnd = (doc, n, lines) => { const m = blockEndLine(doc, n); return m && lines.get(m)?.wash && byOf(m) === byOf(n) ? m : 0; };
  // the lines drawn lit (washes, below), in order
  const litList = (doc, lines) => [...lines].filter(([n, f]) => f.wash && n >= 1 && n <= doc.lines).map(([n]) => n).sort((a, b) => a - b);
  // A lit line's shape, or a block's (markers, below): one outline of kick-shape.js's, as Run's border is drawn, in an
  // <svg> over its box: the editor's own ground, so what is behind the code there (the caret's line's beam) does not
  // show through it, then its faint fill and its edge (style.css .sp-flash-wash). `kind`: "block" for a block's do,
  // bar and end. Its element is kept only for the same line, kind and outline.
  class Shape {
    // rings: the outline further out, as path data. also: the other lines it is the shape of (a run of lit lines), each
    // of whose hits lights it as its own line's do
    // A shape on the caret's line, or crossing it (a block's bar, a run of lines), is drawn whole: the line's own band
    // lies over it there (editor.js's theme, .cm-activeLine), so it shows through muted where the caret is working.
    // s: the shape, as litShapes gives it
    constructor(s) { this.s = s; this.line = s.line; this.also = s.also; }
    same(other) { return other instanceof Shape && other.line === this.line && other.s.kind === this.s.kind && other.s.o.d === this.s.o.d && other.s.k === this.s.k; }
    shownFor(el) { for (const n of this.also) { if (!shown.has(n)) shown.set(n, new Set()); shown.get(n).add(el); } return el; }
    eq(other) { return this.same(other); }
    draw() { return this.shownFor(show(this.line, core.shapeEl(this.s))); }
    // kept: lit now if it is not among the line's shown (the line went out and was hit again before this draw: the
    // layer's update, below)
    update(el, prev) {
      if (!this.same(prev)) return false;
      if (!shown.get(this.line)?.has(el)) show(this.line, el);
      this.shownFor(el);
      return true;
    }
  }
  const washes = layer({
    above: false,
    class: "sp-flash-washes",
    update(u) {
      if (u.docChanged && core.apart.size) {   // which lines sounded apart, carried to where the lines are now
        const was = u.startState.doc;
        core.moved((n) => {
          if (n < 1 || n > was.lines) return 0;
          const at = u.changes.mapPos(was.line(n).from, 1, MapMode.TrackDel);
          return at == null ? 0 : u.state.doc.lineAt(at).number;
        });
      }
      const lines = lit(u.state);
      if (u.transactions.some((tr) => tr.effects.some((e) => e.is(regroup)))) return true;
      if (lines === lit(u.startState)) return false;   // nothing lit or gone out: the shapes stand as they are
      // A line gone out keeps the elements that are still on the page: they are not taken away until the layer is
      // next drawn, and a line hit again before then gets these same elements back (update, below), with no draw to
      // put them in `shown` again. Forgetting them here left that hit, and every one after it while the line stayed
      // lit, dark: a loop whose round is as long as Flash fade went out on some rounds and not others (2026-12-12).
      for (const [n, els] of shown) {
        if (lines.has(n)) continue;
        for (const el of els) if (!el.isConnected) els.delete(el);
        if (!els.size) shown.delete(n);
      }
      if (!lines.size || u.docChanged) { hits.clear(); ticked.clear(); }   // all gone out, or put out by an edit (flashField)
      if (u.docChanged) held.clear();                  // its lines have moved: the editor says them again (setHeld)
      return true;
    },
    markers(view) {
      const doc = view.state.doc, lines = lit(view.state);
      return litShapes({
        lines: litList(doc, lines), byOf, rowsOf: (n) => editorRow(view, n), endOf: (n) => blockEnd(doc, n, lines), lastOf: (n) => statementEnd(doc, n), k: view.defaultLineHeight / LINE_REF, apart: core.apart,
      }).map((s) => new Shape(s));
    },
  });

  // a line's dot: a marker of its own, so a gutter element CodeMirror passes on to another line takes that line's dot
  class Dot extends GutterMarker {
    constructor(line) { super(); this.line = line; }
    eq(other) { return other.line === this.line; }
    toDOM() { const el = document.createElement("i"); el.className = "sp-flash-dot-mark"; el.textContent = String(this.line); el.setAttribute("aria-hidden", "true"); return show(this.line, el); }   // the line's number, lit (style.css)
    destroy(el) { shown.get(this.line)?.delete(el); }
  }
  let dotsFor = null, dotSet = RangeSet.empty;   // made again only when the lit lines change
  const dots = gutter({
    class: "sp-flash-dots",
    markers(view) {
      const lines = lit(view.state);
      if (lines !== dotsFor) {
        const doc = view.state.doc, marks = [];
        for (const [n, f] of [...lines].sort((a, b) => a[0] - b[0])) if (f.dot && n >= 1 && n <= doc.lines) marks.push(new Dot(n).range(doc.line(n).from));
        dotsFor = lines;
        dotSet = RangeSet.of(marks);
      }
      return dotSet;
    },
  });

  return {
    washes, dots, hit: core.hit, regroup, keep: (lines, doc, options) => core.keep(lines, doc, options), runEdge: (ink) => core.runEdge(ink),
    /** Outlines over the editor's lines, the lit ones in their lit shapes (runOutlines): Run's flash's (run-kick.js),
     *  over the lines in view, and the selection's (selection-shapes.js). `lines`, those lit up; `rowsOf`, how each is
     *  measured (editorRow); `whole`, those that may take their lit shape, if not all of them. */
    outlines(view, { lines = null, rowsOf = (n) => editorRow(view, n), whole = null } = {}) {
      const doc = view.state.doc, now = lit(view.state), all = lines ?? [];
      if (!lines) for (let n = doc.lineAt(view.viewport.from).number, last = doc.lineAt(view.viewport.to).number; n <= last; n++) all.push(n);
      return runOutlines({
        lines: all, lit: litList(doc, now).filter((n) => !whole || whole.has(n)), byOf, rowsOf, endOf: (n) => blockEnd(doc, n, now), lastOf: (n) => statementEnd(doc, n),
        k: view.defaultLineHeight / LINE_REF, apart: core.apart,
      });
    },
    /** The lit shapes may have changed in update `u`: lines lit or gone out, or regrouped (washes' update). */
    shapesChanged: (u) => lit(u.state) !== lit(u.startState) || u.transactions.some((tr) => tr.effects.some((e) => e.is(regroup))),
  };
}