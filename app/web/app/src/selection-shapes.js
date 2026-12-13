// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The editor's selection, drawn as Run's flash is (run-kick.js), in the shapes the code is lit in (flash-fade.js
// runOutlines): a line whose code is all selected takes its lit shape if it is lit, the same outline, so the two
// are one (Sam, 12 Dec 2026: "need to do the same for selection"), and joins the lines next to it that are not lit
// into one shape round them, stepping in and out with them, its corners cut. A line selected only in part is drawn
// round what of its code is selected: a side that stops inside the code stands IN_PAD px off the letters, not a lit
// shape's 11, so that it does not reach over letters not selected; a side at the code's start or end stands where a
// lit shape's does. A line of no code between lines of code (blank, or only spaces) joins them, as wide as both reach
// (bridgeRow), so the selection is one shape where Run's flash is parted (Sam, 13 Dec 2026: "not sure i like how the
// whole thing is broken to chunks on selection"); elsewhere, only whitespace selected on a line is drawn as it is,
// close at both sides, and a blank line has no shape.
// Filled with the selection's wash and edged in its colour (style.css .sp-selection-shape). Not CodeMirror's own
// rectangles, which across lines fill the editor's whole width (Sam, 12 Dec 2026: "select all just puts a huge pink
// box on the screen"); those are not shown (style.css .cm-selectionLayer), while CodeMirror still draws the caret and
// keeps the browser's own selection hidden (drawSelection).
import { EditorView, layer } from "@codemirror/view";
import { editorRow, PAD_X, LINE_REF } from "./flash-fade.js";
import { codeSpan } from "./flash.js";

const IN_PAD = 3;   // px off the letters, on a line of LINE_REF, of a side that stops inside a line's code
const IN = PAD_X - IN_PAD;   // how far such a side is drawn in from where a lit shape's stands
const NS = "http://www.w3.org/2000/svg";

// one shape's <svg>, over its box with room for its edge
class Shape {
  constructor(o) { this.o = o; }
  eq(other) { return other.o.d === this.o.d; }
  draw() {
    const { d, left, top, right, bottom } = this.o, pad = 2;
    const svg = document.createElementNS(NS, "svg"), path = document.createElementNS(NS, "path");
    svg.setAttribute("class", "sp-selection-shape");
    svg.setAttribute("aria-hidden", "true");
    svg.setAttribute("viewBox", `${left - pad} ${top - pad} ${right - left + 2 * pad} ${bottom - top + 2 * pad}`);
    Object.assign(svg.style, { left: `${left - pad}px`, top: `${top - pad}px`, width: `${right - left + 2 * pad}px`, height: `${bottom - top + 2 * pad}px` });
    path.setAttribute("d", d);
    svg.append(path);
    return svg;
  }
  update() { return false; }
}

const selected = (state) => state.selection.ranges.some((r) => !r.empty);

/** A line of no code inside the selection, between `a` and `b`, the rows of the lines of code above and below it
 *  (editorRow's, with their insets): a box as wide as both of them reach, from `top` to `bottom`, so the three are one
 *  shape; null where they do not overlap. Measured as litBoxes measures, on whole pixels and its insets scaled by
 *  `k`, the lines' height over LINE_REF, so its sides are its neighbours' to the pixel. */
export function bridgeRow(a, b, top, bottom, k) {
  const za = a.boxes[a.boxes.length - 1], fb = b.boxes[0], [aL, aR] = a.inset ?? [0, 0], [bL, bR] = b.inset ?? [0, 0];
  const px = (v) => Math.round(v * k);
  const left = Math.max(Math.round(za.left) + (a.boxes.length === 1 ? px(aL) : 0), Math.round(fb.left) + px(bL));
  const right = Math.min(Math.round(za.left + za.width) - px(aR), Math.round(fb.left + fb.width) - (b.boxes.length === 1 ? px(bR) : 0));
  return right - left < 1 ? null : { boxes: [{ left, top, width: right - left, height: bottom - top }], top, bottom };
}

/**
 * The selection as shapes: a layer under the code, and the caret's line's band stepping aside while there is a
 * selection (style.css .sp-selecting): drawn over every layer under the code, it hid the selection on that line.
 * @param outlines  outlines(view, { lines, rowsOf, whole }): the shapes round those lines (flash-fade.js outlines)
 * @param changed   changed(update): the lit shapes may have changed (flash-fade.js shapesChanged)
 */
export function selectionShapes({ outlines, changed }) {
  const shapes = layer({
    above: false,
    class: "sp-selection-shapes",
    update: (u) => u.selectionSet || u.docChanged || u.viewportChanged || u.geometryChanged || (selected(u.state) && changed(u)),
    markers(view) {
      const doc = view.state.doc, out = [];
      for (const r of view.state.selection.ranges) {
        const from = Math.max(r.from, view.viewport.from), to = Math.min(r.to, view.viewport.to);
        if (to <= from) continue;
        const lines = [], rows = new Map(), whole = new Set(), bare = new Map();   // bare: the lines of no code, n -> what of each is selected
        for (let n = doc.lineAt(from).number, last = doc.lineAt(to).number; n <= last; n++) {
          lines.push(n);
          const line = doc.line(n), s = Math.max(from, line.from), e = Math.min(to, line.to), span = codeSpan(line.text);
          if (!span) { bare.set(n, [s, e]); continue; }
          const a = line.from + span[0], b = line.from + span[1];
          if (s <= a && e >= b) { whole.add(n); rows.set(n, editorRow(view, n)); continue; }   // all its code
          const part = s < b && e > a;   // some of its code, or only whitespace
          const x = part ? Math.max(s, a) : s, y = part ? Math.min(e, b) : e;
          const row = editorRow(view, n, [x, y]);
          rows.set(n, row && { ...row, inset: [part && x === a ? 0 : IN, part && y === b ? 0 : IN] });
        }
        // a line of no code between two lines of code joins them; one that is not is drawn as what of it is selected
        const k = view.defaultLineHeight / LINE_REF, code = lines.filter((n) => !bare.has(n));
        for (const [n, [s, e]] of bare) {
          const above = rows.get(code.findLast((m) => m < n)), below = rows.get(code.find((m) => m > n));
          const block = view.lineBlockAt(doc.line(n).from), top = block.top + view.documentPadding.top;   // as editorRow measures
          const bridge = above && below ? bridgeRow(above, below, top, top + block.height, k) : null, own = bridge ? null : editorRow(view, n, [s, e]);
          rows.set(n, bridge ?? (own && { ...own, inset: [IN, IN] }));
        }
        for (const o of outlines(view, { lines, rowsOf: (n) => rows.get(n), whole })) out.push(new Shape(o));
      }
      return out;
    },
  });
  const selecting = EditorView.editorAttributes.compute(["selection"], (state) => (selected(state) ? { class: "sp-selecting" } : {}));
  return [shapes, selecting];
}
