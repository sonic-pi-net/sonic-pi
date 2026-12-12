// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Which lit lines are one shape (src/flash-fade.js litShapes): the editor's layer and a card draw from the same list.
import test from "node:test";
import assert from "node:assert/strict";
import { litShapes, blockEndLine } from "../src/flash-fade.js";

const CODE = ["live_loop :drums do", "  sample :bd_haus", "  sample :sn_dub", "  sleep 1", "  play 60", "end"];
const doc = { lines: CODE.length, line: (n) => ({ text: CODE[n - 1] }) };
// a line's code as one box, 20px a line and 10px a character
const rowsOf = (n) => { const text = CODE[n - 1], at = text.search(/\S/); return at < 0 ? null : { boxes: [{ left: at * 10, top: (n - 1) * 20, width: (text.length - at) * 10, height: 20 }], top: (n - 1) * 20, bottom: n * 20 }; };
const shapes = (by) => litShapes({
  lines: [...by.keys()].sort((a, b) => a - b), byOf: (n) => by.get(n), rowsOf,
  endOf: (n) => { const m = blockEndLine(doc, n); return m && by.has(m) && by.get(m) === by.get(n) ? m : 0; },
}).map((s) => ({ line: s.line, kind: s.kind, also: s.also }));

test("lines lit one after another by the same kind of thing are one shape", () => {
  assert.deepEqual(shapes(new Map([[2, "sound"], [3, "sound"]])), [{ line: 2, kind: "", also: [3] }]);
});

test("lit lines with an unlit line between them are a shape each", () => {
  assert.deepEqual(shapes(new Map([[3, "sound"], [5, "sound"]])), [{ line: 3, kind: "", also: [] }, { line: 5, kind: "", also: [] }]);
});

test("a block's do and its end are one shape, the block's, and the sounds inside it their own", () => {
  assert.deepEqual(shapes(new Map([[1, "block"], [6, "block"], [2, "sound"]])), [{ line: 1, kind: "block", also: [] }, { line: 2, kind: "", also: [] }]);
});

test("a do whose end is not lit is a line's shape, not a block's", () => {
  assert.deepEqual(shapes(new Map([[1, "block"]])), [{ line: 1, kind: "", also: [] }]);
});

test("a do and an end lit by different things are not joined", () => {
  assert.deepEqual(shapes(new Map([[1, "fx"], [6, "block"]])).map((s) => s.kind), ["", ""]);
});

test("a block's shape is one path: the do's outline, a line down the block's left, the end's outline", () => {
  const [s] = litShapes({ lines: [1, 6], byOf: () => "block", rowsOf, endOf: (n) => (n === 1 ? 6 : 0) });
  const bar = /M(-?[\d.]+) (-?[\d.]+)L\1 (-?[\d.]+)/.exec(s.o.d);   // a vertical line: the same x at both ends
  assert.ok(bar, s.o.d);
  assert.ok(Number(bar[2]) <= 20 && Number(bar[3]) >= 100, `from the do's bottom edge to the end's top: ${bar[2]} to ${bar[3]}`);
  assert.deepEqual([s.o.top, s.o.bottom], [3, 117], "its box holds both lines, less half the gap between lines at top and bottom");
});

test("on a smaller line its measures are scaled: the shape stands off its code and from the next by less", () => {
  const at = (k) => litShapes({ lines: [2], byOf: () => "sound", rowsOf, endOf: () => 0, k })[0].o;
  const full = at(1), half = at(0.5);
  assert.equal(full.left, 20 - 11);   // the code at column 2, the shape PAD_X off it
  assert.equal(half.left, 20 - 5.5);
  assert.ok(half.top < full.top && half.bottom > full.bottom, "less of the line's GAP is left at top and bottom");
});
