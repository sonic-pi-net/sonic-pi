// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The indentation guides (src/indent-guides.js), the editor's and a card's: one at each level inside a block, each
// unbroken stretch one guide, standing where a lit block's bar runs.
import test from "node:test";
import assert from "node:assert/strict";
import { guideLevels, guideRuns } from "../src/indent-guides.js";
import { barInset } from "../src/flash-fade.js";

const docOf = (code) => { const lines = code.split("\n"); return { lines: lines.length, line: (n) => ({ text: lines[n - 1] }) }; };
const CODE = "live_loop :a do\n  with_fx :echo do\n    play 60\n\n    sleep 1\n  end\nend";
const doc = docOf(CODE);
const rows = (from, to) => Array.from({ length: to - from + 1 }, (_, i) => ({ n: from + i, top: (from + i - 1) * 20, bottom: (from + i) * 20 }));

test("a line has a guide for each level inside a block, and a blank line its deeper neighbour's", () => {
  assert.deepEqual([1, 2, 3, 4, 5, 6, 7].map((n) => guideLevels(doc, n)), [0, 0, 1, 1, 1, 0, 0]);
});

test("each unbroken stretch of a level is one guide, where a lit block's bar runs", () => {
  const runs = guideRuns(rows(1, 7), doc, { x0: 100, ch: 10, k: 1 });
  assert.deepEqual(runs, [{ left: Math.round(100 + 20 - barInset(1) - 0.5), top: 40, height: 60 }]);
});

test("lines not drawn between two that are break the guide", () => {
  const drawn = rows(1, 7).filter((r) => r.n !== 4);
  assert.equal(guideRuns(drawn, doc, { x0: 0, ch: 10 }).length, 2);
});

test("on a smaller line the guide stands as much nearer its column as the bar does", () => {
  const [a] = guideRuns(rows(1, 7), doc, { x0: 0, ch: 10, k: 1 }), [b] = guideRuns(rows(1, 7), doc, { x0: 0, ch: 10, k: 0.5 });
  assert.equal(b.left - a.left, Math.round(20 - barInset(0.5) - 0.5) - Math.round(20 - barInset(1) - 0.5));
});
