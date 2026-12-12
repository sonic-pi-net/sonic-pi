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
import { EditorSelection, RangeSet } from "@codemirror/state";
import { FLASH_EASING, codeSpan } from "./flash.js";
import { shapeOutlines } from "./kick-shape.js";

// A lit shape stands PAD_X px off its code at each side, more than Run's border does (kick-shape.js), for a lit shape
// stays, where Run's border comes and goes. Above and below it fills its line less GAP / 2 at each, whatever the
// font and the line spacing are: two shapes on neighbouring lines are always GAP apart and never overlap.
const PAD_X = 11, GAP = 6;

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
const DASH_PERIOD = 20, DASH_STEP = 5, DASH_MS = 80;
const fade = (to, ms) => [{ opacity: to, easing: "cubic-bezier(0.3, 0, 0.3, 1)" }, { opacity: 1, offset: Math.min(0.4, ATTACK_MS / ms), easing: FLASH_EASING }, { opacity: to }];

/** The line a block opened on `n` ends on: the next line at its indent, when that starts with `end`. 0 if `n` opens
 *  no block, or its end is not found. */
export function blockEndLine(doc, n) {
  const text = doc.line(n).text, indent = /^\s*/.exec(text)[0];
  if (!/\bdo\b(\s*\|[^|]*\|)?\s*(#.*)?$/.test(text)) return 0;
  for (let m = n + 1; m <= doc.lines; m++) {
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
 * The fade.
 * @param lit     lit(state): the lit lines, line -> { wash, dot } (editor.js flashField)
 * @param still   still(): Reduce animations is on
 * @param fadeMs  fadeMs(): Flash fade, in ms
 * @returns {{ washes, dots, hit, hold }} washes and dots, the extensions (dots just before the line numbers); hit(lines, at),
 *   lines that sounded at `at` (performance.now()), line -> what lit it: their fades started again
 */
export function flashFade({ lit, still, fadeMs }) {
  const hits = new Map();    // line -> { at: when it last sounded, by: what lit it ("sound", "block", "midi", ...) }
  const shown = new Map();   // line -> Set of its washes and its dot, as drawn
  const held = new Map();    // line -> what lit it: the lines kept lit between their flashes (hold)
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
    for (const a of el.sp_edge.getAnimations()) a.cancel();
    el.sp_edge.style.strokeDashoffset = `${-(t.to % DASH_PERIOD)}px`;   // the same place a whole period on: where it rests
    if (performance.now() < t.at + DASH_MS) el.sp_edge.animate([{ strokeDashoffset: `${-t.from}px` }, { strokeDashoffset: `${-t.to}px` }], { duration: DASH_MS, easing: "linear", fill: "backwards" }).startTime = t.at;   // backwards: lit already for a hit later in the frame
  };
  const byOf = (n) => hits.get(n)?.by ?? held.get(n) ?? "sound";
  // an element rests lit while any line it is the shape of is held (a Shape's lines; a dot's one)
  const resting = (el) => (el.sp_lines ?? [Number(el.dataset.line)]).some((n) => held.has(n));
  const rest = (el) => { for (const a of el.getAnimations()) a.cancel(); el.style.opacity = still() ? "1" : String(REST); };

  /** A wash or a dot lit from `at`: fading on Flash fade's curve, or held (Reduce animations). Each hit starts a fade
   *  of its own, the one before cancelled. Moving a running fade's start instead left a line hit again while lit dark
   *  on a Mac's screen, though not in a headless browser (2026-12-08). Started at `at`, on the document's timeline
   *  (performance.now()'s): a line's wash and dot at the same moment, whenever each was made. */
  const light = (el, at) => {
    for (const a of el.getAnimations()) a.cancel();
    if (still()) { if (el.style.opacity !== "1") el.style.opacity = "1"; return; }
    const to = resting(el) ? REST : 0;
    if (to) el.style.opacity = String(to); else if (el.style.opacity) el.style.removeProperty("opacity");   // at rest it is out (style.css), or held at REST
    const ms = fadeMs();
    if (!to || !el.sp_edge) el.animate(fade(to, ms), { duration: ms, fill: "backwards" }).startTime = at;   // a held shape stays as bright as it rests: its edge says the hit
    if (el.sp_edge) { tick(Number(el.dataset.line), at); dashes(el); }
    (el.sp_rings ?? []).forEach((ring) => {   // a shape's (Shape, below)
      for (const a of ring.getAnimations()) a.cancel();
      ring.animate(RING_LIT, { duration: GLOW_MS }).startTime = at;
    });
  };
  const show = (n, el) => {
    // its last hit: a shape's, the latest of its lines' (a run of lines is lit by whichever of them sounded)
    const hit = (el.sp_lines ?? [n]).map((m) => hits.get(m)).reduce((a, b) => (b && (!a || b.at > a.at) ? b : a), undefined);
    if (!shown.has(n)) shown.set(n, new Set());
    shown.get(n).add(el);
    el.dataset.line = n;
    el.dataset.by = byOf(n);
    if (el.sp_edge) dashes(el);   // where its line's dashes were left
    if (!hit && resting(el)) rest(el);   // lit by being held, not by a hit (an edit put its line out and it is held still): no flash
    else light(el, hit?.at ?? performance.now());
    return el;
  };

  // the line of the `end` that closes the block opened on line n, if it is lit by the block as well; else 0
  // a block's: a live loop's ("block") or a with_fx's ("fx"), which differ in how they are drawn only (style.css)
  const isBlock = (by) => by === "block" || by === "fx";
  const blockEnd = (doc, n, lines) => { const m = blockEndLine(doc, n); return m && lines.get(m)?.wash && byOf(m) === byOf(n) ? m : 0; };
  // A lit line's shape, or a block's (markers, below): one outline of kick-shape.js's, as Run's border is drawn, in an
  // <svg> over its box: the editor's own ground, so what is behind the code there (the caret's line's beam) does not
  // show through it, then its faint fill and its edge (style.css .sp-flash-wash). `kind`: "block" for a block's do,
  // bar and end. Its element is kept only for the same line, kind and outline.
  const NS = "http://www.w3.org/2000/svg";
  class Shape {
    // rings: the outline further out, as path data. also: the other lines it is the shape of (a run of lit lines), each
    // of whose hits lights it as its own line's do
    // A shape on the caret's line, or crossing it (a block's bar, a run of lines), is drawn whole: the line's own band
    // lies over it there (editor.js's theme, .cm-activeLine), so it shows through muted where the caret is working.
    constructor(outline, line, kind = "", rings = [], also = []) { this.o = outline; this.line = line; this.kind = kind; this.rings = rings; this.also = also; }
    same(other) { return other instanceof Shape && other.line === this.line && other.kind === this.kind && other.o.d === this.o.d; }
    shownFor(el) { for (const n of this.also) { if (!shown.has(n)) shown.set(n, new Set()); shown.get(n).add(el); } return el; }
    eq(other) { return this.same(other); }
    draw() {
      const { o } = this, pad = 1, left = o.left - pad, top = o.top - pad, width = o.right - o.left + 2 * pad, height = o.bottom - o.top + 2 * pad;
      const svg = document.createElementNS(NS, "svg");
      svg.setAttribute("class", `sp-flash-wash${this.kind ? ` sp-flash-${this.kind}` : ""}`);
      svg.setAttribute("aria-hidden", "true");
      svg.sp_lines = [this.line, ...this.also];
      svg.setAttribute("viewBox", `${left} ${top} ${width} ${height}`);
      Object.assign(svg.style, { left: `${left}px`, top: `${top}px`, width: `${width}px`, height: `${height}px` });
      const path = (name, d = o.d) => { const p = document.createElementNS(NS, "path"); p.setAttribute("class", name); p.setAttribute("d", d); svg.append(p); return p; };
      svg.sp_rings = this.rings.map((d, i) => { const p = path("sp-flash-ring", d); p.style.strokeWidth = `${GLOW_WIDTHS[i]}px`; return p; });   // under the shape: its glow
      path("sp-flash-ground");
      svg.sp_edge = path("sp-flash-body");
      return this.shownFor(show(this.line, svg));
    }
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
      const lines = lit(u.state);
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
      const doc = view.state.doc, out = [], joined = new Set();   // joined: the ends a do above has been joined to
      const pad = view.documentPadding.top;   // a line block's top is from the document's top, which is the content's padding below the layer's
      // the boxes' outlines as shapes, each with its rings: the same boxes outlined further out
      const shapes = (boxes, n, kind, also = []) => {
        const further = RINGS.map((g) => shapeOutlines(boxes, { padX: PAD_X + g, padY: g }));
        shapeOutlines(boxes, { padX: PAD_X, padY: 0 }).forEach((o, i, all) => out.push(new Shape(o, n, kind, further.map((os) => (os.length === all.length ? os[i].d : "")).filter(Boolean), also)));
      };
      // a line's code's boxes (one a row, for a wrapped line) on whole pixels, the first reaching up and the last
      // down to GAP / 2 inside the line's own top and bottom
      const rowsOf = (line, span) => {
        const boxes = RectangleMarker.forRange(view, "", EditorSelection.range(line.from + span[0], line.from + span[1])).map((o) => { const left = Math.round(o.left), top = Math.round(o.top); return { left, top, width: Math.round(o.left + o.width) - left, height: Math.round(o.top + o.height) - top }; });
        if (!boxes.length) return boxes;
        const block = view.lineBlockAt(line.from), top = Math.round(block.top + pad) + GAP / 2, bottom = Math.round(block.top + pad + block.height) - GAP / 2;
        const a = boxes[0], z = boxes[boxes.length - 1];
        a.height += a.top - top; a.top = top;
        z.height = bottom - z.top;
        return boxes;
      };
      // Lit lines one after another, lit by the same kind of thing, are one shape, as Run's border is one round the
      // lines it ran: with nothing between them to wait at they sounded together, and a box each, overlapping, was a
      // muddle. A block's do and end stay their own shape.
      let run = null;   // { boxes, first, last, by }
      const flush = () => { if (run) shapes(run.boxes, run.first, "", run.also); run = null; };
      for (const [n, f] of [...lit(view.state)].sort((a, b) => a[0] - b[0])) {
        if (!f.wash || n < 1 || n > doc.lines) continue;
        const line = doc.line(n), span = codeSpan(line.text);
        if (!span) continue;
        const boxes = rowsOf(line, span);
        // A block's do and its end, lit at the same moment, are one shape: the do's outline, the end's, and one line
        // between them down the block's left, as a block is drawn in Scratch. The line leaves the do where its bottom
        // left corner's cut meets its bottom edge, so the cut turns into it, and lands on the end's top edge. The end
        // is the next line at the do's indent that starts with `end`; the shape is the do line's, so it fades with it.
        const end = isBlock(byOf(n)) && boxes.length === 1 ? blockEnd(doc, n, lit(view.state)) : 0;
        const endBoxes = end ? rowsOf(doc.line(end), codeSpan(doc.line(end).text)) : [];
        if (endBoxes.length === 1) {
          const [o1] = shapeOutlines(boxes, { padX: PAD_X, padY: 0 }), [o2] = shapeOutlines(endBoxes, { padX: PAD_X, padY: 0 });
          const x = o1.left + Math.min(7, (o1.bottom - o1.top) / 2);   // 7: the cut's size (kick-shape.js r)
          const o = { d: `${o1.d}M${x} ${o1.bottom}L${x} ${o2.top}${o2.d}`, left: Math.min(o1.left, o2.left), top: o1.top, right: Math.max(o1.right, o2.right), bottom: o2.bottom };
          flush();
          out.push(new Shape(o, n, "block"));
          joined.add(end);
        } else if (!joined.has(n)) {
          const by = byOf(n);
          if (run && run.last === n - 1 && run.by === by) { run.boxes.push(...boxes); run.also.push(n); run.last = n; }
          else { flush(); run = { boxes, first: n, last: n, by, also: [] }; }
        }
      }
      flush();
      return out;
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
    washes,
    dots,
    /** The lines kept lit between their flashes, line -> what lit it (editor.js setHeld): each rests at REST where it
     *  would have gone out, and one no longer held fades out from there. A fade under way is started again from its
     *  hit, so that it ends where the line now rests. */
    hold(next) {
      const changed = [];
      for (const n of held.keys()) if (!next.has(n)) changed.push(n);
      for (const n of next.keys()) if (!held.has(n)) changed.push(n);
      held.clear();
      for (const [n, by] of next) held.set(n, by);
      for (const n of changed) {
        for (const el of shown.get(n) ?? []) {
          if (!el.isConnected || still()) continue;   // Reduce animations: lit in full for as long as its line is
          const fading = el.getAnimations().some((a) => a.playState === "running");
          if (fading) light(el, hits.get(n)?.at ?? performance.now());
          else if (resting(el)) rest(el);
          else { el.style.removeProperty("opacity"); el.animate([{ opacity: REST }, { opacity: 0 }], { duration: fadeMs(), easing: FLASH_EASING }); }
        }
      }
    },
    hit(lines, at) {
      for (const [n, by] of lines) {
        hits.set(n, { at, by });
        const els = shown.get(n);
        for (const el of els ?? []) {
          if (!el.isConnected) { els.delete(el); continue; }   // a wash CodeMirror has taken away
          if (el.dataset.by !== by) el.dataset.by = by;
          light(el, at);
        }
      }
    },
  };
}
