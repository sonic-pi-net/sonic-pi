// SPDX-License-Identifier: AGPL-3.0-or-later
// The instrument rack's layout: where its modules break into rows, and how many knob columns each module takes.
//
// The rack is a rectangle as wide as the card. Every module is in it — Pitch first, Out last, the synth's own between
// — and one plan places them all:
//
//   1. the rack is as short as it can be, but no small module is left on a row by itself for less than a row's
//      worth of height saved;
//   2. of the plans that short, its rows are the most even (no module left alone under a row that had room);
//   3. of those, the fewest knobs are folded onto a second line.
//
// A module has more than one shape: its knobs in one row, or two, or three, each taller and narrower than the last.
// A row is as tall as its tallest module, and a module beside a taller one takes the tallest shape that fits under
// it: a Filter of two knobs beside the Envelope stands them one over the other, and the width that saves is the
// Envelope's. The rows are then spread to the rack's width and the modules of a row share its height (style.css), so
// nothing is ragged and nothing floats.
//
// It is the job a paragraph's line breaker does, and the same answer: look at every way of breaking the modules into
// rows (a small dynamic program — a card has a handful of modules, so the naive O(n²) is instant).
//
// planRows is pure and takes measurements, so it is tested on its own (test/rack.test.mjs); packRack does the
// measuring, applies the plan and is the only part that touches the DOM.

/** A row break in the flex row: an element of no height that fills the line, so what follows starts a new one. */
const BREAK = "pg-break";

const LONE = 120;
// a plan's cost: [the rack's height, the squares of what each row leaves, the knob lines folded], compared in order
const less = (a, b) => { for (let k = 0; k < a.length; k++) if (a[k] !== b[k]) return a[k] < b[k]; return false; };

/**
 * Where to break the modules into rows, and how many knob columns each takes.
 * @param mods  [{ candidates: [{ cols, width, height }] }] — each module's shapes, widest first
 * @param width the room the rack has
 * @param gap   the gap between modules, and between rows
 * @returns [[{ index, cols }]] — the modules of each row, in order
 */
export function planRows(mods, width, gap = 8) {
  const n = mods.length;
  if (!n) return [];
  const best = new Array(n + 1).fill(null), from = new Array(n + 1).fill(0), taken = new Array(n + 1).fill(null);
  best[0] = [0, 0, 0];
  for (let j = 0; j < n; j++) {
    for (let i = j; i >= 0; i--) {
      if (!best[i]) continue;
      const row = fitRow(mods, i, j, width, gap);
      if (!row) break;                      // this row is already too wide: starting it earlier only makes it wider
      // a module alone on a row, in a rack of more than one row, counts as more height by how much of the row it
      // leaves empty (LONE for all of it): a taller rack is better than one with a small module stranded under (or
      // over) the rest, and a module that fills its row is no worse alone
      const lone = i === j && n > 1 ? Math.round(LONE * row.slack / width) : 0;
      const cost = [best[i][0] + row.height + (i ? gap : 0) + lone, best[i][1] + row.slack * row.slack, best[i][2] + row.folds];
      if (!best[j + 1] || less(cost, best[j + 1])) { best[j + 1] = cost; from[j + 1] = i; taken[j + 1] = row.pick; }
    }
  }
  if (!best[n]) return greedy(mods, width, gap);   // a module too wide for the room at any width: fill rows in order and give it one of its own
  const rows = [];
  for (let j = n; j > 0; j = from[j]) {
    const i = from[j];
    rows.unshift(taken[j].map((c, k) => ({ index: i + k, cols: mods[i + k].candidates[c].cols })));
  }
  return rows;
}

// When no plan fits — a module wider than the whole rack, whatever it folds to — the rows are filled in order, and
// a module that fits nowhere takes a row to itself rather than dragging the rest off the edge with it.
function greedy(mods, width, gap) {
  const rows = [];
  let line = [], used = 0;
  mods.forEach((m, index) => {
    const narrow = m.candidates[m.candidates.length - 1];
    const wide = m.candidates[0];
    const room = width - used - (line.length ? gap : 0);
    const cand = wide.width <= room ? wide : narrow.width <= room ? narrow : null;
    if (!cand) { if (line.length) { rows.push(line); line = []; used = 0; } rows.push([{ index, cols: narrow.cols }]); return; }
    used += cand.width + (line.length ? gap : 0);
    line.push({ index, cols: cand.cols });
  });
  if (line.length) rows.push(line);
  return rows;
}

// One row's modules at the least height they fit the width at. Each height a module of the row can be is tried,
// shortest first; at a height, each module takes its tallest shape no taller than that (its narrowest, if two are as
// tall). A module with no shape that short rules the height out.
function fitRow(mods, i, j, width, gap) {
  const row = mods.slice(i, j + 1);
  const heights = [...new Set(row.flatMap((m) => m.candidates.map((c) => c.height ?? 0)))].sort((a, b) => a - b);
  for (const height of heights) {
    const pick = [];
    for (const m of row) {
      let at = -1;
      m.candidates.forEach((c, k) => { const h = c.height ?? 0; if (h <= height && (at < 0 || h > (m.candidates[at].height ?? 0) || (h === (m.candidates[at].height ?? 0) && c.width < m.candidates[at].width))) at = k; });
      if (at < 0) break;
      pick.push(at);
    }
    if (pick.length < row.length) continue;
    const total = pick.reduce((sum, c, k) => sum + row[k].candidates[c].width, 0) + gap * (j - i);
    if (total <= width) return { pick, height, slack: width - total, folds: pick.reduce((a, b) => a + b, 0) };
  }
  return null;
}

/** The knob counts a module can lay its dials out in, widest first: one row of them, two, then three. */
export function colsFor(dials) {
  if (dials <= 1) return [Math.max(1, dials)];
  return [...new Set([dials, Math.ceil(dials / 2), Math.ceil(dials / 3)])];
}

// A module's knobs: the grid they sit in and how many cells it has. A framed group's is its row of dials; a region
// (Pitch, Out, Basic's two) is its own grid, the octave buttons one cell of it. The Envelope's dials stand under
// their stages (docs.js stageGrid) and In is a switch and a row of chips: one shape each.
function knobsOf(el) {
  const grid = el.matches(".pg-region, .pg-universal") ? (el.matches(".pg-region-in") ? null : el) : el.querySelector(".pg-dials:not(.pg-env-grid)");
  const cells = grid ? [...grid.children].filter((c) => !c.hidden && !c.matches(".pg-module-name, .pg-group-name")).length : 0;
  return { grid, cells };
}

/**
 * Measures the rack's modules, plans its rows and applies the plan: each module's knob columns set, a break before
 * every module that starts a row, and each module given its planned width as its share of its row, so a row's
 * modules spread to fill it in proportion (to at most `stretch` times their own width: a rack with far more room
 * than it needs is centred in it, not pulled apart). Returns the rows as planned, or null when there is nothing to
 * lay out.
 */
export function packRack(row, { gap = 8, width = null, stretch = 1.6 } = {}) {
  if (!row || !row.isConnected) return null;
  for (const b of [...row.children]) if (b.classList.contains(BREAK)) b.remove();
  const mods = [...row.children].filter((el) => !el.hidden && el.offsetParent !== null);
  // The room to plan into is the caller's to say: the rack shrinks to fit what is in it, so measuring the rack would
  // measure the last plan and fold the modules tighter and tighter each time it ran.
  width = width ?? row.clientWidth;
  if (!mods.length || width <= 0) return null;

  // every shape each module can take, measured: the module is kept from growing or stretching while it is measured,
  // so what is read is what it wants to be rather than the share of the row flex has given it
  const measured = mods.map((el) => {
    // --cols belongs to the grid, which carries its own: set on a framed group it would be inherited and then
    // overruled by its row of dials', and every width would come back the same
    const { grid, cells } = knobsOf(el);
    const was = grid?.style.getPropertyValue("--cols");
    el.style.flex = "0 0 auto"; el.style.maxWidth = ""; el.style.alignSelf = "flex-start";
    const candidates = (grid ? colsFor(cells) : [1]).map((cols) => {
      if (grid) grid.style.setProperty("--cols", String(cols));
      return { cols, width: el.offsetWidth, height: el.offsetHeight };
    });
    el.style.alignSelf = "";
    if (grid) { if (was) grid.style.setProperty("--cols", was); else grid.style.removeProperty("--cols"); }
    return { el, grid, candidates };
  });

  const rows = planRows(measured, width, gap);
  // what the widest row needs, for a caller with room to spare (docs.js grows the rack into it)
  rows.need = Math.max(...rows.map((line) => line.reduce((sum, { index, cols }) => sum + measured[index].candidates.find((c) => c.cols === cols).width, 0) + gap * (line.length - 1)));
  for (const [r, line] of rows.entries()) {
    for (const { index, cols } of line) {
      const { el, grid, candidates } = measured[index];
      if (grid) grid.style.setProperty("--cols", String(cols));
      const w = candidates.find((c) => c.cols === cols).width;
      el.style.flex = `${w} 1 ${w}px`;
      el.style.maxWidth = `${Math.round(w * stretch)}px`;
    }
    if (r > 0) row.insertBefore(Object.assign(document.createElement("div"), { className: BREAK }), measured[line[0].index].el);
  }
  return rows;
}
