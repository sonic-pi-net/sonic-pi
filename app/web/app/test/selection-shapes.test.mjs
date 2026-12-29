// SPDX-License-Identifier: AGPL-3.0-or-later
// The selection is one shape (src/selection-shapes.js), its edges the lit shapes' own. A line of no code inside it
// (flash-fade.js bridgeRow), blank or only spaces, joins the lines either side of it.
import test from "node:test";
import assert from "node:assert/strict";
import { bridgeRow, litShapes } from "../src/flash-fade.js";
import { codeOutlines, selectionOutlines } from "../src/selection-shapes.js";

// a line of code as one box, 20px a line
const row = (n, left, width, inset) => ({ boxes: [{ left, top: (n - 1) * 20, width, height: 20 }], top: (n - 1) * 20, bottom: n * 20, ...(inset ? { inset } : {}) });

test("a line of no code is as wide as the lines above and below it both reach", () => {
  assert.deepEqual(bridgeRow(row(1, 40, 100), row(3, 60, 200), 20, 40, 1), { boxes: [{ left: 60, top: 20, width: 80, height: 20 }], top: 20, bottom: 40 });
  assert.deepEqual(bridgeRow(row(1, 60, 200), row(3, 40, 100), 20, 40, 1), { boxes: [{ left: 60, top: 20, width: 80, height: 20 }], top: 20, bottom: 40 });
});

test("a side drawn in, where the selection stops inside a line's code, is the side the bridge stands at", () => {
  // the line above selected from inside its code to its end: its left drawn in 8px on a line of 36, here at k = 1
  const b = bridgeRow(row(1, 40, 100, [8, 0]), row(3, 30, 200), 20, 40, 1);
  assert.deepEqual(b.boxes, [{ left: 48, top: 20, width: 92, height: 20 }]);
  // at twice the size, drawn in twice as far
  assert.equal(bridgeRow(row(1, 40, 100, [8, 0]), row(3, 30, 200), 20, 40, 2).boxes[0].left, 56);
});

test("lines that do not overlap have no bridge", () => {
  assert.equal(bridgeRow(row(1, 0, 50), row(3, 60, 100), 20, 40, 1), null);
});

test("the lines and their bridge are one shape", () => {
  const rows = new Map([[1, row(1, 40, 100)], [3, row(3, 60, 200)]]), shapes = () => selectionOutlines([1, 2, 3], (n) => rows.get(n) ?? null, 1).length;
  assert.equal(shapes(), 2, "without it, two");
  rows.set(2, bridgeRow(rows.get(1), rows.get(3), 20, 40, 1));
  assert.equal(shapes(), 1);
});

test("a line lit inside the selection leaves it one shape, whose edges are the lit line's own where it reaches past its neighbours", () => {
  // the middle line further out on both sides than the lines above and below it, lit
  const rows = new Map([[1, row(1, 60, 100)], [2, row(2, 40, 200)], [3, row(3, 60, 100)]]), rowsOf = (n) => rows.get(n);
  const [sel, ...more] = selectionOutlines([1, 2, 3], rowsOf, 1);
  assert.equal(more.length, 0);
  const [{ o: lit }] = litShapes({ lines: [2], byOf: () => "", rowsOf, endOf: () => 0 });
  for (const [x, y] of lit.corners) assert.ok(sel.corners.some((c) => c[0] === x && c[1] === y), `the lit line's corner at ${x}, ${y} is the selection's: ${JSON.stringify(sel.corners)}`);
});

// Run's flash (src/run-kick.js) is these same shapes, over all the code
const lineBox = (n) => ({ top: (n - 1) * 20, bottom: n * 20 });
const over = (rows, count) => codeOutlines(Array.from({ length: count }, (_, i) => i + 1), { rowsOf: (n) => rows.get(n) ?? null, lineBox, k: 1 });

test("Run's flash is one shape round all the code, across its blank lines, the shape it has selected", () => {
  const rows = new Map([[1, row(1, 40, 100)], [2, row(2, 40, 80)], [5, row(5, 40, 200)]]), run = over(rows, 7);   // 3 and 4 blank inside it, 6 and 7 after it
  assert.equal(run.length, 1);
  assert.equal(run[0].bottom, over(rows, 5)[0].bottom, "the blank lines after the code are not in it");
  for (const n of [3, 4]) rows.set(n, bridgeRow(row(2, 40, 80), row(5, 40, 200), lineBox(n).top, lineBox(n).bottom, 1));
  assert.equal(run[0].d, selectionOutlines([1, 2, 3, 4, 5], (n) => rows.get(n), 1)[0].d);
});

test("code of nothing but blank lines has no flash", () => assert.deepEqual(over(new Map(), 3), []));
