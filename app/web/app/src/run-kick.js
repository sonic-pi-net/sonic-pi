// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Run's flash on the code it ran: the editor's Run (editor.js flash) and a card's Play (ui/card.js). Each lit line in
// its lit shape and each run of lines not lit in one shape round them (flash-fade.js runOutlines), so its edges are
// the lit shapes' edges, filled with the accent at twice Flash brightness (theme.js --kickWash) and outlined
// 3 px in the accent, glowing; the code's letters in colours that read on it (theme.js paintLit, style.css sp-ink).
// All of it held a moment and fading together over KICK_MS. The outline and its glow are each a preference (main.js
// Flash: Flash border on run, Flash glow on run): without the outline the shape is filled alone.
// The shape is an <svg> whose opacity the browser fades (Web Animations, as flash-fade.js's washes): nothing runs per
// frame, and the code's text is not painted again as it fades. The letters change colour twice, on and back, by a CSS
// animation of two steps.
// Under Reduce animations there is none (main.js run, and a card's look of null).
import { layer } from "@codemirror/view";

export const KICK_MS = 600;   // the flash's length; style.css's sp-ink, the letters', is as long
const FADE = [{ opacity: 1 }, { opacity: 1, offset: 0.3 }, { opacity: 0 }];   // held a moment, then fading
const NS = "http://www.w3.org/2000/svg";

// A flash's look, as the preferences have it, in either Flash style: { border, glow, plain }. border: the shape
// outlined; glow: the outline glowing; plain: Bright flash on run, off: a fill in the text's own colour with no edge,
// the letters left as they are.

/**
 * The flash for lines' code, to lay behind it, fading from `at` (performance.now()): an <svg>, or null for no code.
 * @param outlines  its shapes (flash-fade.js runOutlines)
 * @param look      the flash's look (above)
 */
export function kickLights(outlines, at, look) {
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
 * @param active    active(state): the kick's id while it lasts, 0 for none (editor.js kickField)
 * @param look      look(): the flash's look (above)
 * @param outlines  outlines(view): its shapes over the lines in view (flash-fade.js outlines)
 * @param changed   changed(update): its shapes may have changed (flash-fade.js shapesChanged)
 * @returns {{ extension, start, ms }} extension, the layer; start(), a Run's flash begun (before the kick's id is
 *   dispatched); ms(), how long it lasts
 */
export function runKick({ active, look, outlines, changed }) {
  let at = 0;
  // all a kick's lights, as one marker: drawn when the kick's id comes, and again only if its shapes change under it
  // (the lines move, or the lit shapes it is drawn in change), the new ones carrying on from the same start
  class Lights {
    constructor(outlines, id) { this.outlines = outlines; this.id = id; this.key = outlines.map((o) => o.d).join("|"); }
    eq(o) { return o.id === this.id && o.key === this.key; }
    draw() {
      const g = document.createElement("div");
      g.className = "sp-kick-lights";
      const lit = kickLights(this.outlines, at, look());
      if (lit) g.append(lit);
      return g;
    }
    update() { return false; }
  }
  const extension = layer({
    above: false,
    class: "sp-kick-layer",
    update: (u) => active(u.state) !== active(u.startState) || (!!active(u.state) && (u.viewportChanged || u.geometryChanged || changed(u))),
    markers(view) {
      const id = active(view.state);
      return id ? [new Lights(outlines(view), id)] : [];
    },
  });
  return { extension, start() { at = performance.now(); }, ms: () => KICK_MS };
}

/**
 * A card's flash, laid in its body behind the code. A card changes nothing in the page as it plays (../shadow.js):
 * the flash is laid as Play is pressed and left, faded out, until the next.
 * @param body    the card's body, which its code scrolls in
 * @param outlines  its shapes, in the body's own pixels (flash-fade.js runOutlines)
 * @param code    the code's element (.cm-editor), whose letters are inked
 * @param look    the flash's look (above), null under Reduce animations: no flash
 * @param before  the last flash's elements, taken away
 * @returns the flash's elements, for `before` next time
 */
export function cardKick(body, outlines, code, look, before = []) {
  for (const el of before) el.remove();
  if (!look) return [];
  const lit = kickLights(outlines, performance.now(), look);
  if (!lit) return [];
  body.append(lit);
  code.classList.remove("sp-kick-ink");
  if (look.plain) return [lit];   // the letters are recoloured to read on the accent's wash: there is none
  void code.offsetWidth;   // the letters' animation starts again
  code.classList.add("sp-kick-ink");
  return [lit];
}
