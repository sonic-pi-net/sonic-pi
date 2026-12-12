// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The editor's selection, drawn as Run's flash is (run-kick.js), in the shapes the code is lit in (flash-fade.js
// runOutlines): a line whose code is all selected takes its lit shape if it is lit, the same outline, so the two
// are one (Sam, 12 Dec 2026: "need to do the same for selection"), and joins the lines next to it that are not lit
// into one shape round them, stepping in and out with them, its corners cut. A line selected only in part is drawn
// round what of its code is selected: a side that stops inside the code stands IN_PAD px off the letters, not a lit
// shape's 11, so that it does not reach over letters not selected; a side at the code's start or end stands where a
// lit shape's does. Only whitespace selected on a line is drawn as it is, close at both sides; a line with nothing
// selected but its line break (a blank line) has no shape, and parts the selection's shape as it parts Run's.
// Filled with the selection's wash and edged in its colour (style.css .sp-selection-shape). Not CodeMirror's own
// rectangles, which across lines fill the editor's whole width (Sam, 12 Dec 2026: "select all just puts a huge pink
// box on the screen"); those are not shown (style.css .cm-selectionLayer), while CodeMirror still draws the caret and
// keeps the browser's own selection hidden (drawSelection).
import { EditorView, layer } from "@codemirror/view";
import { editorRow, PAD_X } from "./flash-fade.js";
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
        const lines = [], rows = new Map(), whole = new Set();
        for (let n = doc.lineAt(from).number, last = doc.lineAt(to).number; n <= last; n++) {
          lines.push(n);
          const line = doc.line(n), s = Math.max(from, line.from), e = Math.min(to, line.to), span = codeSpan(line.text);
          const a = span && line.from + span[0], b = span && line.from + span[1];
          if (span && s <= a && e >= b) { whole.add(n); rows.set(n, editorRow(view, n)); continue; }   // all its code
          const part = span && s < b && e > a;   // some of its code, or only whitespace
          const x = part ? Math.max(s, a) : s, y = part ? Math.min(e, b) : e;
          const row = editorRow(view, n, [x, y]);
          rows.set(n, row && { ...row, inset: [part && x === a ? 0 : IN, part && y === b ? 0 : IN] });
        }
        for (const o of outlines(view, { lines, rowsOf: (n) => rows.get(n), whole })) out.push(new Shape(o));
      }
      return out;
    },
  });
  const selecting = EditorView.editorAttributes.compute(["selection"], (state) => (selected(state) ? { class: "sp-selecting" } : {}));
  return [shapes, selecting];
}
