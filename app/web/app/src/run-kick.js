// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Run's flash on the code it ran: the editor's Run (editor.js flash) and a card's Play (ui/card.js). One shape round
// each run of lines (kick-shape.js), filled with the accent at twice Flash brightness (theme.js --kickWash) and outlined
// 3 px in the accent, glowing; the code's letters in colours that read on it (theme.js paintLit, style.css sp-ink).
// All of it held a moment and fading together over KICK_MS. The outline and its glow are each a preference (main.js
// Flash: Flash border on run, Flash glow on run): without the outline the shape is filled alone.
// The shape is an <svg> whose opacity the browser fades (Web Animations, as flash-fade.js's washes): nothing runs per
// frame, and the code's text is not painted again as it fades. The letters change colour twice, on and back, by a CSS
// animation of two steps.
// Under Reduce animations there is none (main.js run, and a card's look of null).
import { RectangleMarker, layer } from "@codemirror/view";
import { EditorSelection } from "@codemirror/state";
import { codeSpan } from "./flash.js";
import { shapeOutlines } from "./kick-shape.js";

export const KICK_MS = 600;   // the flash's length; style.css's sp-ink, the letters', is as long
const FADE = [{ opacity: 1 }, { opacity: 1, offset: 0.3 }, { opacity: 0 }];   // held a moment, then fading
const NS = "http://www.w3.org/2000/svg";

// A flash's look, as the preferences have it: { border, glow, plain }. border: the shape outlined; glow: the outline
// glowing; plain: the Clockwork style's, a fill in the text's own colour with no edge, the letters left as they are.

/**
 * The flash for lines' code, to lay behind it, fading from `at` (performance.now()): an <svg>, or null for no code.
 * @param boxes  each line's code, in order, {left, top, width, height}, null for a line with no code (kick-shape.js)
 * @param look   the flash's look (above)
 */
export function kickLights(boxes, at, look) {
  const outlines = shapeOutlines(boxes);
  if (!outlines.length) return null;
  // one <svg> over the shapes' box, with room for the outline, a path a shape
  const pad = 2, left = Math.min(...outlines.map((o) => o.left)) - pad, top = Math.min(...outlines.map((o) => o.top)) - pad;
  const width = Math.max(...outlines.map((o) => o.right)) - left + pad, height = Math.max(...outlines.map((o) => o.bottom)) - top + pad;
  const svg = document.createElementNS(NS, "svg");
  svg.setAttribute("class", ["sp-kick-shape", look.plain && "sp-kick-plain", !look.plain && look.border && "sp-kick-border", !look.plain && look.border && look.glow && "sp-kick-glow"].filter(Boolean).join(" "));
  svg.setAttribute("aria-hidden", "true");
  svg.setAttribute("viewBox", `${left} ${top} ${width} ${height}`);
  Object.assign(svg.style, { left: `${left}px`, top: `${top}px`, width: `${width}px`, height: `${height}px` });
  for (const o of outlines) {
    const path = document.createElementNS(NS, "path");
    path.setAttribute("d", o.d);
    svg.append(path);
  }
  svg.animate(FADE, { duration: KICK_MS, easing: "ease-out", fill: "both" }).startTime = at;
  return svg;
}

/**
 * The editor's flash: a layer behind the code (CodeMirror's, as the selection is), drawn while the kick lasts.
 * @param active  active(state): the kick's id while it lasts, 0 for none (editor.js kickField)
 * @param look    look(): the flash's look (above)
 * @returns {{ extension, start, ms }} extension, the layer; start(), a Run's flash begun (before the kick's id is
 *   dispatched); ms(), how long it lasts
 */
export function runKick({ active, look }) {
  let at = 0;
  // all a kick's lights, as one marker: drawn when the kick's id comes, and again only if the lines move under it,
  // the new ones carrying on from the same start
  class Lights {
    constructor(boxes, id) { this.boxes = boxes; this.id = id; this.key = JSON.stringify(boxes); }
    eq(o) { return o.id === this.id && o.key === this.key; }
    draw() {
      const g = document.createElement("div");
      g.className = "sp-kick-lights";
      const lit = kickLights(this.boxes, at, look());
      if (lit) g.append(lit);
      return g;
    }
    update() { return false; }
  }
  const extension = layer({
    above: false,
    class: "sp-kick-layer",
    update: (u) => active(u.state) !== active(u.startState) || (!!active(u.state) && (u.viewportChanged || u.geometryChanged)),
    markers(view) {
      const id = active(view.state);
      if (!id) return [];
      // each line drawn: its code's boxes (a wrapped line's, one a row), null for a line with no code
      const doc = view.state.doc, boxes = [];
      const first = doc.lineAt(view.viewport.from).number, last = doc.lineAt(view.viewport.to).number;
      for (let n = first; n <= last; n++) {
        const line = doc.line(n), span = codeSpan(line.text);
        if (!span) { boxes.push(null); continue; }
        for (const b of RectangleMarker.forRange(view, "", EditorSelection.range(line.from + span[0], line.from + span[1]))) {
          boxes.push({ left: b.left, top: b.top, width: b.width, height: b.height });
        }
      }
      return [new Lights(boxes, id)];
    },
  });
  return { extension, start() { at = performance.now(); }, ms: () => KICK_MS };
}

/**
 * A card's flash, laid in its body behind the code. A card changes nothing in the page as it plays (../shadow.js):
 * the flash is laid as Play is pressed and left, faded out, until the next.
 * @param body    the card's body, which its code scrolls in
 * @param boxes   each line's code, in the body's own pixels (null for a line with no code)
 * @param code    the code's element (.cm-editor), whose letters are inked
 * @param look    the flash's look (above), null under Reduce animations: no flash
 * @param before  the last flash's elements, taken away
 * @returns the flash's elements, for `before` next time
 */
export function cardKick(body, boxes, code, look, before = []) {
  for (const el of before) el.remove();
  if (!look) return [];
  const lit = kickLights(boxes, performance.now(), look);
  if (!lit) return [];
  body.append(lit);
  code.classList.remove("sp-kick-ink");
  if (look.plain) return [lit];   // the letters are recoloured to read on the accent's wash: there is none
  void code.offsetWidth;   // the letters' animation starts again
  code.classList.add("sp-kick-ink");
  return [lit];
}
