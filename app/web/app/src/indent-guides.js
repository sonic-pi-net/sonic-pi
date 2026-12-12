// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Indentation guides, as native's QScintilla draws them: one at each indent level inside a block (never at column 0),
// and a blank line takes the deeper of its neighbours'. The editor's (editor.js indentGuides) and a card's
// (ui/card.js) are worked out here and drawn by each, behind the code and under the lit shapes: each guide stands
// where a lit block's bar from its do to its end runs (flash-fade.js barInset), so that bar is the guide lit and
// covers it.
import { barInset } from "./flash-fade.js";

const leadingSpaces = (text) => /^ */.exec(text)[0].length;

/** How many guides line n has. `doc`: lines; doc.line(n).text. */
export function guideLevels(doc, n) {
  let indent = leadingSpaces(doc.line(n).text);
  if (doc.line(n).text.trim() === "") {
    const near = (step) => {
      for (let i = n + step, k = 0; i >= 1 && i <= doc.lines && k < 200; i += step, k++) {
        const text = doc.line(i).text;
        if (text.trim() !== "") return leadingSpaces(text);
      }
      return 0;
    };
    indent = Math.max(near(-1), near(1));
  }
  return Math.max(0, Math.floor((indent - 1) / 2));
}

/**
 * The guides, one for each unbroken stretch of a level's guide.
 * @param rows  the lines drawn, in order: { n, top, bottom }, a line's top and bottom; a gap in n (lines folded, or
 *              not drawn) breaks every guide
 * @param doc   the lines' text, as guideLevels reads it
 * @param x0    where column 0 is; ch, a character's width; k, the lines' scale (flash-fade.js LINE_REF)
 * @returns [{ left, top, height }]
 */
export function guideRuns(rows, doc, { x0, ch, k = 1 }) {
  const out = [], open = [];   // open[i]: the top of level i's guide as it runs, or null
  const close = (i, bottom) => { if (open[i] != null) out.push({ left: Math.round(x0 + 2 * (i + 1) * ch - barInset(k) - 0.5), top: open[i], height: bottom - open[i] }); open[i] = null; };
  let last = 0, bottom = 0;
  for (const { n, top, bottom: end } of rows) {
    const levels = Math.min(guideLevels(doc, n), 24);
    if (n !== last + 1) for (let i = 0; i < open.length; i++) close(i, bottom);   // lines between not drawn
    for (let i = levels; i < open.length; i++) close(i, top);
    for (let i = 0; i < levels; i++) open[i] ??= top;
    bottom = end;
    last = n;
  }
  for (let i = 0; i < open.length; i++) close(i, bottom);
  return out;
}
