// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The border Run draws round the code it ran (run-kick.js): one shape round each run of lines with code, as a path
// for an <svg>. Lines laid one under another make one shape that steps in and out where their ends differ, and each
// corner is rounded, less where a step is short, so a short step is an S and not a notch.

// boxes: each line's code, in order, {left, top, width, height} (null for a line with no code, which ends a shape; a
// line clear of the one above it starts another). Two lines meet half way across the gap between their boxes. `r`
// rounds the corners, and `padX`, `padY` stand the shape off the code. Returns each shape's path (`d`) and its box.
export function shapeOutlines(boxes, { r = 7, padX = 4, padY = 1 } = {}) {
  const groups = [];
  let g = [];
  for (const b of boxes) {
    const last = g[g.length - 1];
    if (!b || (last && (b.left > last.left + last.width || b.left + b.width < last.left))) { if (g.length) groups.push(g); g = []; }
    if (b) g.push(b);
  }
  if (g.length) groups.push(g);
  return groups.map((rows) => {
    const x0 = rows.map((b) => b.left - padX), x1 = rows.map((b) => b.left + b.width + padX);
    const edge = rows.slice(0, -1).map((b, i) => (b.top + b.height + rows[i + 1].top) / 2);
    const top = rows[0].top - padY, bottom = rows[rows.length - 1].top + rows[rows.length - 1].height + padY;
    const pts = [[x0[0], top], [x1[0], top]];
    for (let i = 0; i < edge.length; i++) pts.push([x1[i], edge[i]], [x1[i + 1], edge[i]]);
    pts.push([x1[x1.length - 1], bottom], [x0[x0.length - 1], bottom]);
    for (let i = edge.length - 1; i >= 0; i--) pts.push([x0[i + 1], edge[i]], [x0[i], edge[i]]);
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
    let d = `M${f(cut[0].b[0])} ${f(cut[0].b[1])}`;
    for (let i = 1; i <= n; i++) { const { p, a, b } = cut[i % n]; d += `L${f(a[0])} ${f(a[1])}Q${f(p[0])} ${f(p[1])} ${f(b[0])} ${f(b[1])}`; }
    const xs = corners.map((p) => p[0]), ys = corners.map((p) => p[1]);
    return { d: d + "Z", left: Math.min(...xs), top: Math.min(...ys), right: Math.max(...xs), bottom: Math.max(...ys) };
  });
}
