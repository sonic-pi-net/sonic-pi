// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The line round a box with two cut corners (site.css .wc-edge): the cards' (way-cards.js) and the diagram's frames'.

const NS = "http://www.w3.org/2000/svg";
export const CARD_CUT = 14;   // px: a card's two cut corners (site.css .wc-face --cut)

/** The line round `box`, its corners cut `c` px each, drawn in it, and again at each new size: one path, so its dashes run
 *  on round the corners. A box that has one already keeps it: the home page's cards have theirs before the app's script has
 *  come (first-paint.js). */
export function cutEdge(box, c) {
  if (box.sp_cut) return;
  box.sp_cut = true;
  const svg = document.createElementNS(NS, "svg");
  svg.setAttribute("class", "wc-edge");
  svg.setAttribute("aria-hidden", "true");
  box.append(svg);
  const draw = () => {
    const { width: w, height: h } = box.getBoundingClientRect();   // to the fraction of a pixel: a thin edge shows it
    if (!w || !h) return;   // its page is not the one on show
    svg.setAttribute("viewBox", `0 0 ${w} ${h}`);
    const e = document.createElementNS(NS, "path");
    e.setAttribute("d", `M0 0H${w - c}L${w} ${c}V${h}H${c}L0 ${h - c}Z`);
    svg.replaceChildren(e);
  };
  new ResizeObserver(draw).observe(box);
  draw();
}
