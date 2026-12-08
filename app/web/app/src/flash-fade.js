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
// last, as tall as its text. The caret's line is coloured beneath the layers, not over them (editor.js's theme), so a
// wash shows on it.
// The dot: in a gutter of no width before the line numbers, in the gap before the number, and in the colour of what
// lit its line (style.css .sp-flash-dot-mark). The line numbers still mark the line (sp-flash-dot) for what reads it.
// Each wash and dot says its line (data-line) and what lit it (data-by).
// With Reduce animations on, a lit line is at its brightest for as long as it is lit (native's hold).
import { GutterMarker, RectangleMarker, gutter, layer } from "@codemirror/view";
import { EditorSelection, RangeSet } from "@codemirror/state";
import { FLASH_EASING, codeSpan } from "./flash.js";

const FADE = [{ opacity: 1 }, { opacity: 0 }];

/**
 * The fade.
 * @param lit     lit(state): the lit lines, line -> { wash, dot } (editor.js flashField)
 * @param still   still(): Reduce animations is on
 * @param fadeMs  fadeMs(): Flash fade, in ms
 * @returns {{ washes, dots, hit }} washes and dots, the extensions (dots just before the line numbers); hit(lines, at),
 *   lines that sounded at `at` (performance.now()), line -> what lit it: their fades started again
 */
export function flashFade({ lit, still, fadeMs }) {
  const hits = new Map();    // line -> { at: when it last sounded, by: what lit it ("sound", "block", "midi", ...) }
  const shown = new Map();   // line -> Set of its washes and its dot, as drawn

  /** A wash or a dot lit from `at`: fading on Flash fade's curve, or held (Reduce animations). Each hit starts a fade
   *  of its own, the one before cancelled. Moving a running fade's start instead left a line hit again while lit dark
   *  on a Mac's screen, though not in a headless browser (2026-12-08). Started at `at`, on the document's timeline
   *  (performance.now()'s): a line's wash and dot at the same moment, whenever each was made. */
  const light = (el, at) => {
    for (const a of el.getAnimations()) a.cancel();
    if (still()) { if (el.style.opacity !== "1") el.style.opacity = "1"; return; }
    if (el.style.opacity) el.style.removeProperty("opacity");   // at rest it is out (style.css)
    el.animate(FADE, { duration: fadeMs(), easing: FLASH_EASING, fill: "backwards" }).startTime = at;   // backwards: lit already for a hit later in the frame
  };
  const show = (n, el) => {
    const hit = hits.get(n);
    if (!shown.has(n)) shown.set(n, new Set());
    shown.get(n).add(el);
    el.dataset.line = n;
    el.dataset.by = hit?.by ?? "sound";
    light(el, hit?.at ?? performance.now());
    return el;
  };

  // a line's wash: its code's box (RectangleMarker.forRange), its element kept only for its own line
  class Wash extends RectangleMarker {
    constructor(box, line) { super("sp-flash-wash", box.left, box.top, box.width, box.height); this.line = line; }
    eq(other) { return other.line === this.line && super.eq(other); }
    draw() { return show(this.line, super.draw()); }
    update(el, prev) { return prev.line === this.line && super.update(el, prev); }
  }
  const washes = layer({
    above: false,
    class: "sp-flash-washes",
    update(u) {
      const lines = lit(u.state);
      if (lines === lit(u.startState)) return false;
      for (const n of shown.keys()) if (!lines.has(n)) shown.delete(n);
      if (!lines.size || u.docChanged) hits.clear();   // all gone out, or put out by an edit (flashField)
      return true;
    },
    markers(view) {
      const doc = view.state.doc, out = [];
      for (const [n, f] of [...lit(view.state)].sort((a, b) => a[0] - b[0])) {
        if (!f.wash || n < 1 || n > doc.lines) continue;
        const line = doc.line(n), span = codeSpan(line.text);
        if (!span) continue;
        for (const box of RectangleMarker.forRange(view, "", EditorSelection.range(line.from + span[0], line.from + span[1]))) out.push(new Wash(box, n));
      }
      return out;
    },
  });

  // a line's dot: a marker of its own, so a gutter element CodeMirror passes on to another line takes that line's dot
  class Dot extends GutterMarker {
    constructor(line) { super(); this.line = line; }
    eq(other) { return other.line === this.line; }
    toDOM() { const el = document.createElement("i"); el.className = "sp-flash-dot-mark"; return show(this.line, el); }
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
