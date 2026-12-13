// SPDX-License-Identifier: AGPL-3.0-or-later
// A line of no code inside the selection (src/selection-shapes.js bridgeRow): blank, or only spaces, it joins the
// lines either side of it, so the selection stays one shape.
import test from "node:test";
import assert from "node:assert/strict";
import { bridgeRow } from "../src/selection-shapes.js";
import { runOutlines } from "../src/flash-fade.js";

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
  const rows = new Map([[1, row(1, 40, 100)], [3, row(3, 60, 200)]]);
  assert.equal(runOutlines({ lines: [1, 2, 3], lit: [], byOf: () => "", rowsOf: (n) => rows.get(n) ?? null, endOf: () => 0 }).length, 2, "without it, two");
  rows.set(2, bridgeRow(rows.get(1), rows.get(3), 20, 40, 1));
  assert.equal(runOutlines({ lines: [1, 2, 3], lit: [], byOf: () => "", rowsOf: (n) => rows.get(n) ?? null, endOf: () => 0 }).length, 1);
});
