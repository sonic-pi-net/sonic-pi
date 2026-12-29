// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The editor's selection: one shape round all of it, stepping in and out with its lines, its corners cut. Its edges are
// the edges of the shapes its lines are lit in (flash-fade.js litBoxes), lit or not: a line playing inside it is a box
// drawn over it, whose sides, and whose top and foot where it reaches past its neighbours, are the selection's own.
// (It took each lit line's shape as a shape of its own, which left it in pieces as code played: Sam, 23 Dec 2026.) A
// line selected only in part is drawn round what of its code is selected: a side that stops inside the code stands
// IN_PAD px off the letters, not a lit shape's 11, so that it does not reach over letters not selected; a side at the
// code's start or end stands where a lit shape's does. A line of no code between lines of code (blank, or only spaces)
// joins them, as wide as both reach (bridgeRow); elsewhere, only whitespace selected on a line is drawn as it is, close
// at both sides, and a blank line has no shape.
// Filled with the selection's wash and edged in its colour (style.css .sp-selection-shape). Not CodeMirror's own
// rectangles, which across lines fill the editor's whole width (Sam, 12 Dec 2026: "select all just puts a huge pink
// box on the screen"); those are not shown (style.css .cm-selectionLayer), while CodeMirror still draws the caret and
// keeps the browser's own selection hidden (drawSelection).
import { EditorView, layer } from "@codemirror/view";
import { editorRow, editorLineBox, bridgeRow, litBoxes, litRow, PAD_X, CUT, LINE_REF } from "./flash-fade.js";
import { shapeOutlines } from "./kick-shape.js";
import { codeSpan } from "./flash.js";

const IN_PAD = 3;   // px off the letters, on a line of LINE_REF, of a side that stops inside a line's code
const IN = PAD_X - IN_PAD;   // how far such a side is drawn in from where a lit shape's stands
const NS = "http://www.w3.org/2000/svg";

// one shape's <svg>, over its box with room for its edge
class Shape {
  constructor(o, cls) { this.o = o; this.cls = cls; }
  eq(other) { return other.o.d === this.o.d && other.cls === this.cls; }
  draw() {
    const { d, left, top, right, bottom } = this.o, pad = 2;
    const svg = document.createElementNS(NS, "svg"), path = document.createElementNS(NS, "path");
    svg.setAttribute("class", this.cls);
    svg.setAttribute("aria-hidden", "true");
    svg.setAttribute("viewBox", `${left - pad} ${top - pad} ${right - left + 2 * pad} ${bottom - top + 2 * pad}`);
    Object.assign(svg.style, { left: `${left - pad}px`, top: `${top - pad}px`, width: `${right - left + 2 * pad}px`, height: `${bottom - top + 2 * pad}px` });
    path.setAttribute("d", d);
    svg.append(path);
    return svg;
  }
  update() { return false; }
}

/** The shapes round `lines`, one after another: `rowsOf(n)` line n's row (flash-fade.js editorRow), null for one that
 *  ends a shape; `k` the lines' height over LINE_REF. */
export const selectionOutlines = (lines, rowsOf, k) => shapeOutlines(lines.flatMap((n) => litBoxes(rowsOf(n), k) ?? [null]), { r: CUT * k, padX: PAD_X * k, padY: 0 });

/** The shapes round all the code of `lines`, one after another, as they are with all of it selected, a line of no code
 *  between lines of code joining them: Run's flash (run-kick.js). It takes nothing from which lines are lit: they light
 *  while it lasts, and it was parted round each as it did. `rowsOf(n)`: line n's row, null for no code; `lineBox(n)`: its
 *  own { top, bottom }; `k` as above. */
export function codeOutlines(lines, { rowsOf, lineBox, k }) {
  const rows = new Map(lines.map((n) => [n, rowsOf(n)])), all = new Set(lines), last = lines[lines.length - 1] ?? 0;
  return selectionOutlines(lines, (n) => litRow(n, { rowsOf: (m) => rows.get(m), lit: all, lineBox, k, last }), k);
}

/** The editor's, over its lines in view. */
export function editorOutlines(view) {
  const doc = view.state.doc, lines = [];
  for (let n = doc.lineAt(view.viewport.from).number, last = doc.lineAt(view.viewport.to).number; n <= last; n++) lines.push(n);
  return codeOutlines(lines, { rowsOf: (n) => editorRow(view, n), lineBox: (n) => editorLineBox(view, n), k: view.defaultLineHeight / LINE_REF });
}

const selected = (state) => state.selection.ranges.some((r) => !r.empty);

/**
 * The selection as shapes: { fill, edge }, two layers under the code, its fill to go under the lit shapes and its edge
 * over them, whole however much of the code is lit; and, with the fill, the caret's line's band stepping aside while there is a
 * selection (style.css .sp-selecting): drawn over every layer under the code, it hid the selection on that line.
 */
export function selectionShapes() {
  const shapes = (cls) => layer({
    above: false,
    class: `${cls}s`,
    update: (u) => u.selectionSet || u.docChanged || u.viewportChanged || u.geometryChanged,
    markers(view) {
      const doc = view.state.doc, out = [];
      for (const r of view.state.selection.ranges) {
        const from = Math.max(r.from, view.viewport.from), to = Math.min(r.to, view.viewport.to);
        if (to <= from) continue;
        const lines = [], rows = new Map(), bare = new Map();   // bare: the lines of no code, n -> what of each is selected
        for (let n = doc.lineAt(from).number, last = doc.lineAt(to).number; n <= last; n++) {
          lines.push(n);
          const line = doc.line(n), s = Math.max(from, line.from), e = Math.min(to, line.to), span = codeSpan(line.text);
          if (!span) { bare.set(n, [s, e]); continue; }
          const a = line.from + span[0], b = line.from + span[1];
          if (s <= a && e >= b) { rows.set(n, editorRow(view, n)); continue; }   // all its code
          const part = s < b && e > a;   // some of its code, or only whitespace
          const x = part ? Math.max(s, a) : s, y = part ? Math.min(e, b) : e;
          const row = editorRow(view, n, [x, y]);
          rows.set(n, row && { ...row, inset: [part && x === a ? 0 : IN, part && y === b ? 0 : IN] });
        }
        // a line of no code between two lines of code joins them; one that is not is drawn as what of it is selected
        const k = view.defaultLineHeight / LINE_REF, code = lines.filter((n) => !bare.has(n));
        for (const [n, [s, e]] of bare) {
          const up = code.findLast((m) => m < n), down = code.find((m) => m > n), above = rows.get(up), below = rows.get(down);
          const { top, bottom } = editorLineBox(view, n);
          const bridge = above && below ? bridgeRow(above, below, top, bottom, k) : null, own = bridge ? null : editorRow(view, n, [s, e]);
          rows.set(n, bridge ?? (own && { ...own, inset: [IN, IN] }));
        }
        for (const o of selectionOutlines(lines, (n) => rows.get(n), k)) out.push(new Shape(o, cls));
      }
      return out;
    },
  });
  const selecting = EditorView.editorAttributes.compute(["selection"], (state) => (selected(state) ? { class: "sp-selecting" } : {}));
  return { fill: [shapes("sp-selection-shape"), selecting], edge: shapes("sp-selection-edge") };
}
