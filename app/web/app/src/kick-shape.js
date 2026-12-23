// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The border Run draws round the code it ran (run-kick.js): one shape round each run of lines with code, as a path
// for an <svg>. Lines laid one under another make one shape that steps in and out where their ends differ, and each
// corner that a cut down to the right fits (a top right, a bottom left, and the steps that turn the same way) is cut
// off straight at 45 degrees, as the app's cut corners are, less where a step is short, so a short step is one slant
// and not a notch. The other corners are square.

// boxes: each line's code, in order, {left, top, width, height} (null for a line with no code, which ends a shape; a
// line clear of the one above it starts another). Where two lines' ends differ they meet on the edge of the one that
// reaches further, so every edge of a shape is an edge of a line's own, and two shapes round the same lines (a lit
// statement's and the selection's) have the same edges. `r`
// is how much of each edge a corner's cut takes, and `padX`, `padY` stand the shape off the code; a box's `inL` and
// `inR`, if it has them, draw its left and right sides in by so much from padX, while which lines are one shape is
// still said by the boxes themselves (selection-shapes.js: a side that stops inside a line's code). Returns each
// shape's path (`d`), the corners it turns at (`corners`, cut or square, in the path's order) and its box.
export const PAD_X = 7, PAD_Y = 4;   // px: how far a shape stands off the code, each side and above and below
export function shapeOutlines(boxes, { r = 7, padX = PAD_X, padY = PAD_Y } = {}) {
  const groups = [];
  let g = [];
  for (const b of boxes) {
    const last = g[g.length - 1];
    if (!b || (last && (b.left > last.left + last.width || b.left + b.width < last.left))) { if (g.length) groups.push(g); g = []; }
    if (b) g.push(b);
  }
  if (g.length) groups.push(g);
  return groups.map((rows) => {
    const x0 = rows.map((b) => b.left - padX + (b.inL ?? 0)), x1 = rows.map((b) => b.left + b.width + padX - (b.inR ?? 0));
    // where line i meets the next, on a side that steps out there (the next reaches further) or in
    const meet = (i, out) => (out ? rows[i + 1].top : rows[i].top + rows[i].height);
    const top = rows[0].top - padY, bottom = rows[rows.length - 1].top + rows[rows.length - 1].height + padY;
    const pts = [[x0[0], top], [x1[0], top]];
    for (let i = 0; i < rows.length - 1; i++) { const y = meet(i, x1[i + 1] > x1[i]); pts.push([x1[i], y], [x1[i + 1], y]); }
    pts.push([x1[x1.length - 1], bottom], [x0[x0.length - 1], bottom]);
    for (let i = rows.length - 2; i >= 0; i--) { const y = meet(i, x0[i + 1] < x0[i]); pts.push([x0[i + 1], y], [x0[i], y]); }
    // no point twice, and none in the middle of a straight edge
    const clean = pts.filter((p, i) => { const q = pts[(i + pts.length - 1) % pts.length]; return Math.abs(p[0] - q[0]) > 0.5 || Math.abs(p[1] - q[1]) > 0.5; });
    const corners = clean.filter((p, i) => {
      const a = clean[(i + clean.length - 1) % clean.length], c = clean[(i + 1) % clean.length];
      return !((Math.abs(a[0] - p[0]) < 0.5 && Math.abs(p[0] - c[0]) < 0.5) || (Math.abs(a[1] - p[1]) < 0.5 && Math.abs(p[1] - c[1]) < 0.5));
    });
    const n = corners.length, f = (v) => Math.round(v * 10) / 10;
    const cut = corners.map((p, i) => {
      const a = corners[(i + n - 1) % n], c = corners[(i + 1) % n];
      const lin = Math.hypot(p[0] - a[0], p[1] - a[1]), lout = Math.hypot(c[0] - p[0], c[1] - p[1]);
      const k = Math.min(r, lin / 2, lout / 2);
      return { p, a: [p[0] - ((p[0] - a[0]) / lin) * k, p[1] - ((p[1] - a[1]) / lin) * k], b: [p[0] + ((c[0] - p[0]) / lout) * k, p[1] + ((c[1] - p[1]) / lout) * k] };
    });
    // one direction of slant only, the app's (down to the right, as a top right or bottom left corner is cut): a
    // corner whose cut would lean the other way is left square
    const turn = ({ p, a, b }) => ((b[0] - a[0]) * (b[1] - a[1]) > 0 ? [a, b] : [p]);
    const first = turn(cut[0]);
    let d = `M${f(first[first.length - 1][0])} ${f(first[first.length - 1][1])}`;
    for (let i = 1; i <= n; i++) for (const q of turn(cut[i % n])) d += `L${f(q[0])} ${f(q[1])}`;
    const xs = corners.map((p) => p[0]), ys = corners.map((p) => p[1]);
    return { d: d + "Z", corners: [...corners.slice(1), corners[0]], left: Math.min(...xs), top: Math.min(...ys), right: Math.max(...xs), bottom: Math.max(...ys) };
  });
}
