// SPDX-License-Identifier: AGPL-3.0-or-later
// The rack's row planner (app/src/rack.js): the part that decides where a rack's modules break into rows and how
// many knob columns each takes. It is given measurements, so it is tested with them.
import { test } from "node:test";
import assert from "node:assert/strict";
import { planRows, colsFor } from "../src/rack.js";

// a module of `n` knobs: its shapes, widest first, as the dial grid gives them (68px a column and 20px of box wide,
// 84px a line of knobs and 26px of box tall)
const mod = (n) => ({ candidates: colsFor(n).map((cols) => ({ cols, width: 20 + cols * 68, height: 26 + Math.ceil(n / cols) * 84 })) });
// a module of one shape, whatever it holds (In, a row of chips)
const fixed = (width, height = 110) => ({ candidates: [{ cols: 1, width, height }] });
const widths = (rows, mods) => rows.map((line) => line.reduce((sum, { index, cols }) => sum + mods[index].candidates.find((c) => c.cols === cols).width, 0) + 8 * (line.length - 1));

test("modules that fit stay on one row", () => {
  const mods = [mod(2), mod(3), mod(2)];
  const rows = planRows(mods, 800, 8);
  assert.equal(rows.length, 1);
  assert.deepEqual(rows[0].map((m) => m.index), [0, 1, 2]);
});

test("rows are broken where they come out even, not where the last module happens to overflow", () => {
  // five modules of one shape, 156px: four fill a 700px row and strand the fifth; even rows are 3 and 2
  const mods = [fixed(156), fixed(156), fixed(156), fixed(156), fixed(156)];
  const rows = planRows(mods, 700, 8);
  assert.deepEqual(rows.map((r) => r.length), [3, 2]);
});

test("a module folds its knobs onto a second line when that is what makes the row fit", () => {
  const mods = [fixed(300), mod(4)];          // 300 + 292 + 8 > 560, so the knobs fold to 2 × 2
  const rows = planRows(mods, 560, 8);
  assert.equal(rows.length, 1);
  assert.equal(rows[0][1].cols, 2);
  assert.ok(widths(rows, mods)[0] <= 560);
});

test("the rack is as short as it can be: knobs fold when that takes less height than another row", () => {
  // two knobs each, 500px: unfolded they need two rows (110 + 8 + 110); folded they stand in one (194)
  const mods = [mod(2), mod(2), mod(2), mod(2), mod(2)];
  const rows = planRows(mods, 500, 8);
  assert.equal(rows.length, 1);
  assert.ok(rows[0].every((m) => m.cols === 1));
});

test("a module beside a taller one takes the tallest shape that fits under it", () => {
  // a 278px module two knobs tall, and one of two knobs: side by side unfolded they need 442px
  const mods = [fixed(278, 194), mod(2)];
  assert.deepEqual(planRows(mods, 500, 8)[0].map((m) => m.cols), [1, 1], "it stands its knobs under the taller module's height, though there was room not to");
  assert.deepEqual(planRows([fixed(278, 110), mod(2)], 500, 8)[0].map((m) => m.cols), [1, 2], "beside a module one knob tall it keeps them in a row");
});

test("knobs are not folded for nothing", () => {
  const mods = [mod(4), mod(3)];
  assert.deepEqual(planRows(mods, 800, 8), [[{ index: 0, cols: 4 }, { index: 1, cols: 3 }]]);
});

test("no module is left alone under a row that had room to share", () => {
  // three of 200px in 430: two and one is as short as one and two, and no more even; four in 640 come out two and two
  const four = [fixed(200), fixed(200), fixed(200), fixed(200)];
  assert.deepEqual(planRows(four, 640, 8).map((r) => r.length), [2, 2]);
});

test("no row is wider than the room it has, unless one module alone is", () => {
  for (const width of [240, 380, 500, 760, 1200]) {
    const mods = [fixed(230), mod(3), mod(5), mod(4), fixed(340)];
    const rows = planRows(mods, width, 8);
    widths(rows, mods).forEach((line, i) => assert.ok(line <= width || rows[i].length === 1, `${line} > ${width} with ${rows[i].length} modules`));
  }
});

test("a module wider than the whole rack takes a row to itself", () => {
  const mods = [fixed(200), fixed(400), fixed(200)];
  const rows = planRows(mods, 300, 8);
  assert.deepEqual(rows.map((r) => r.map((m) => m.index)), [[0], [1], [2]]);
});

test("colsFor gives a module its knobs in one row, two, then three", () => {
  assert.deepEqual(colsFor(5), [5, 3, 2]);
  assert.deepEqual(colsFor(4), [4, 2]);
  assert.deepEqual(colsFor(2), [2, 1]);
  assert.deepEqual(colsFor(1), [1]);
  assert.deepEqual(colsFor(0), [1]);
});

test("a module is not left on a row of its own to save a little height", () => {
  // the TB-303 in a card 815px wide: Pitch, Mod, a Filter of ten knobs, the Envelope, Out. The shortest rack is the
  // first four in a row (the Filter folded to three lines) and Out alone beneath; Out shares the Envelope's row
  const filter = { candidates: [{ cols: 10, width: 700, height: 110 }, { cols: 5, width: 386, height: 194 }, { cols: 4, width: 312, height: 278 }] };
  const mods = [fixed(86, 155), fixed(90, 194), filter, fixed(312, 240), fixed(86, 194)];
  assert.deepEqual(planRows(mods, 815, 8), [[{ index: 0, cols: 1 }, { index: 1, cols: 1 }, { index: 2, cols: 5 }], [{ index: 3, cols: 1 }, { index: 4, cols: 1 }]]);
});
