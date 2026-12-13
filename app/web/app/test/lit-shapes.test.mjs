// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Which lit lines are one shape (src/flash-fade.js litShapes): the editor's layer and a card draw from the same list.
import test from "node:test";
import assert from "node:assert/strict";
import { litShapes, runOutlines, litBoxes, blockEndLine, statementEnd, flashCore, blockGuides, guideBox, litRow, bridgeRow } from "../src/flash-fade.js";

const CODE = ["live_loop :drums do", "  sample :bd_haus", "  sample :sn_dub", "  sleep 1", "  play 60", "end"];
const doc = { lines: CODE.length, line: (n) => ({ text: CODE[n - 1] }) };
// a line's code as one box, 20px a line and 10px a character
const rowsOf = (n) => { const text = CODE[n - 1], at = text.search(/\S/); return at < 0 ? null : { boxes: [{ left: at * 10, top: (n - 1) * 20, width: (text.length - at) * 10, height: 20 }], top: (n - 1) * 20, bottom: n * 20 }; };
const shapes = (by, apart) => litShapes({
  lines: [...by.keys()].sort((a, b) => a - b), byOf: (n) => by.get(n), rowsOf, apart,
  endOf: (n) => { const m = blockEndLine(doc, n); return m && by.has(m) && by.get(m) === by.get(n) ? m : 0; },
}).map((s) => ({ line: s.line, kind: s.kind, also: s.also }));

test("lines lit one after another by the same kind of thing are one shape", () => {
  assert.deepEqual(shapes(new Map([[2, "sound"], [3, "sound"]])), [{ line: 2, kind: "", also: [3] }]);
});

test("lines that have sounded at different moments are a shape each, though both are lit", () => {
  // apart: line 3 has sounded without line 2 (flashCore hit)
  assert.deepEqual(shapes(new Map([[2, "sound"], [3, "sound"]]), new Set([3])), [{ line: 2, kind: "", also: [] }, { line: 3, kind: "", also: [] }]);
});

// Three drum lines played on different steps (on: kick.look, ...): a moment is the lines one thread lit at one time
// (main.js flashLine). The kick, the snare and the hat sound together on the first step and apart after it.
test("the lines that have sounded at different moments are told apart as they sound, and those that always sound together are not", () => {
  const core = flashCore({ still: () => true, fadeMs: () => 300, litLines: null });
  const moment = (...lines) => core.hit(new Map(lines.map((n) => [n, "sound"])), 0);
  assert.equal(moment(2, 3, 4), true, "lines 2 to 4 are new: their edges are marked");
  assert.deepEqual([...core.apart].sort(), [2, 5], "lines 2 to 4 together, apart from 1 and 5");
  assert.equal(moment(2, 3, 4), false, "together again: nothing new to draw");
  assert.equal(moment(2), true);
  assert.deepEqual([...core.apart].sort(), [2, 3, 5], "the kick without the snare: apart from it");
  moment(2, 4);
  assert.deepEqual([...core.apart].sort(), [2, 3, 4, 5], "the hat without the snare: apart from it too");
  core.moved((n) => (n === 5 ? 0 : n + 1));   // a line put in above, and the one after the hat taken out
  assert.deepEqual([...core.apart].sort(), [3, 4, 5], "an edit carries the marks with their lines");
  core.reset();
  assert.equal(core.apart.size, 0);
});

// A play over two lines, run; a third line of options added to it and run again. Until the loop takes the new code,
// its play lights the two lines it had, and the third has sounded without them; then the new play lights all three,
// which its record gives as one statement (the parser's: scheduler.rb statement_lines). They split for good, as two
// shapes and then three as more lines were added (Sam, 13 Dec 2026: "it should be obvious for the tokeniser that
// these are all one unit").
test("the lines a record gives as one statement are one shape as soon as it sounds, whatever sounded before", () => {
  const core = flashCore({ still: () => true, fadeMs: () => 300, litLines: null });
  // joined: each line that is in one statement with the line before it
  const moment = (lines, joined) => core.hit(new Map(lines.map((n) => [n, "sound"])), 0, new Set(joined));
  moment([2, 3], [3]);
  assert.ok(core.apart.has(4), "the old play's two lines, without line 4");
  assert.equal(moment([2, 3, 4], [3, 4]), true, "the new play's three lines: their shapes are drawn again");
  assert.deepEqual([...core.apart].sort((a, b) => a - b), [2, 5], "no mark between a statement's lines");
  assert.deepEqual(shapes(new Map([[2, "sound"], [3, "sound"], [4, "sound"]]), core.apart), [{ line: 2, kind: "", also: [3, 4] }]);
  moment([2, 3], [3]);
  assert.ok(core.apart.has(4), "the old play once more, its round not over: line 4 apart again until the new one sounds");
  moment([2, 3, 4], [3, 4]);
  assert.ok(!core.apart.has(4));
});

test("lines that sound together but are not one statement keep their marks", () => {
  const core = flashCore({ still: () => true, fadeMs: () => 300, litLines: null });
  const moment = (lines, joined = []) => core.hit(new Map(lines.map((n) => [n, "sound"])), 0, new Set(joined));
  moment([2, 3, 4]);
  moment([2]);   // a chord written a note a line, its first note alone
  assert.equal(moment([2, 3, 4]), false, "together again: nothing new to draw");
  assert.deepEqual([...core.apart].sort((a, b) => a - b), [2, 3, 5]);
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

// a with_fx whose options go on over two more lines, its do on the last of them (as the Wobble Bass example)
const FX = ["live_loop :wobble do", "  with_fx :wobble, phase: 2,", "             cutoff_min: 50,", "             cutoff_max: 110 do", "    synth :dsaw", "    sleep 4", "  end", "end"];
const fxDoc = { lines: FX.length, line: (n) => ({ text: FX[n - 1] }) };
const fxRows = (n) => { const text = FX[n - 1], at = text.search(/\S/); return at < 0 ? null : { boxes: [{ left: at * 10, top: (n - 1) * 20, width: (text.length - at) * 10, height: 20 }], top: (n - 1) * 20, bottom: n * 20 }; };

test("a block whose do is on the last of the lines its call goes on over ends at the end at its first line's indent", () => {
  assert.equal(blockEndLine(fxDoc, 2), 7);
  assert.deepEqual([3, 4].map((n) => blockEndLine(fxDoc, n)), [0, 0], "the lines it goes on over open nothing of their own");
  assert.equal(blockEndLine(fxDoc, 1), 8);
});

test("a block whose call goes on over several lines is one shape: all its lines, a line down the block's left from its first, its end", () => {
  const by = new Map([[2, "fx"], [3, "fx"], [4, "fx"], [5, "sound"], [7, "fx"]]);
  const all = litShapes({
    lines: [...by.keys()], byOf: (n) => by.get(n), rowsOf: fxRows, lastOf: (n) => statementEnd(fxDoc, n),
    endOf: (n) => { const m = blockEndLine(fxDoc, n); return m && by.get(m) === by.get(n) ? m : 0; },
  });
  assert.deepEqual(all.map((s) => ({ line: s.line, kind: s.kind, also: s.also })), [{ line: 2, kind: "block", also: [3, 4] }, { line: 5, kind: "", also: [] }]);
  const bar = /M(-?[\d.]+) (-?[\d.]+)L\1 (-?[\d.]+)/.exec(all[0].o.d);
  assert.ok(bar, all[0].o.d);
  // the first line is 20 to 40 and the next stepped in under its options: the bar leaves where the first line's
  // bottom edge is, not the do's line's (60), and lands on the end's top (120, less half the gap)
  assert.equal(Number(bar[1]), 20 - 11 + 7, "a cut in from the shape's left side, its first line's");
  assert.ok(Number(bar[2]) > 36 && Number(bar[2]) <= 40, `from the first line's bottom edge: ${bar[2]}`);
  assert.ok(Number(bar[3]) >= 120 && Number(bar[3]) <= 124, `to the end's top: ${bar[3]}`);
});

test("a block whose call's lines are not all lit with it is not joined", () => {
  const by = new Map([[2, "fx"], [4, "fx"], [7, "fx"]]);
  const all = litShapes({
    lines: [...by.keys()], byOf: (n) => by.get(n), rowsOf: fxRows, lastOf: (n) => statementEnd(fxDoc, n),
    endOf: (n) => { const m = blockEndLine(fxDoc, n); return m && by.get(m) === by.get(n) ? m : 0; },
  });
  assert.deepEqual(all.map((s) => s.kind), ["", "", ""]);
});

// the with_fx on one line, wrapped onto three rows as on a phone, the rows after the first hung under its first
// option; each line after it a row of its own
const WRAP = ["live_loop :wobble do", "  with_fx :wobble, phase: 2, cutoff_min: 50, cutoff_max: 110 do", "    synth :dsaw", "    sleep 4", "  end", "end"];
const wrapDoc = { lines: WRAP.length, line: (n) => ({ text: WRAP[n - 1] }) };
const WRAP_TOPS = [0, 20, 80, 100, 120, 140];
const wrapRows = (n) => n === 2
  ? { boxes: [{ left: 20, top: 20, width: 260, height: 20 }, { left: 150, top: 40, width: 150, height: 20 }, { left: 150, top: 60, width: 170, height: 20 }], top: 20, bottom: 80 }
  : { boxes: [{ left: WRAP[n - 1].search(/\S/) * 10, top: WRAP_TOPS[n - 1], width: 100, height: 20 }], top: WRAP_TOPS[n - 1], bottom: WRAP_TOPS[n - 1] + 20 };

test("a block whose do line wraps onto more rows is one shape: a line down the block's left from its first row to its end", () => {
  const by = new Map([[2, "fx"], [3, "sound"], [5, "fx"]]);
  const all = litShapes({
    lines: [...by.keys()], byOf: (n) => by.get(n), rowsOf: wrapRows, lastOf: (n) => statementEnd(wrapDoc, n),
    endOf: (n) => { const m = blockEndLine(wrapDoc, n); return m && by.get(m) === by.get(n) ? m : 0; },
  });
  assert.deepEqual(all.map((s) => ({ line: s.line, kind: s.kind, also: s.also })), [{ line: 2, kind: "block", also: [] }, { line: 3, kind: "", also: [] }]);
  const bar = /M(-?[\d.]+) (-?[\d.]+)L\1 (-?[\d.]+)/.exec(all[0].o.d);
  assert.ok(bar, all[0].o.d);
  assert.equal(Number(bar[1]), 20 - 11 + 7, "a cut in from the shape's left side, its first row's");
  assert.ok(Number(bar[2]) > 36 && Number(bar[2]) <= 40, `from the first row's bottom edge: ${bar[2]}`);
  assert.ok(Number(bar[3]) >= 120 && Number(bar[3]) <= 124, `to the end's top: ${bar[3]}`);
});

// A block's guide (blockGuides) is the line its lit shape draws from its do to its end: the same x, top and bottom.
const litBar = (shape) => { const m = /M(-?[\d.]+) (-?[\d.]+)L\1 (-?[\d.]+)/.exec(shape.o.d); return m && { x: Number(m[1]), top: Number(m[2]), bottom: Number(m[3]) }; };
const blockLit = ({ doc: d, rowsOf: rows, lines, by = "fx" }) => litShapes({ lines, byOf: () => by, rowsOf: rows, lastOf: (n) => statementEnd(d, n), endOf: (n) => blockEndLine(d, n) }).find((s) => s.kind === "block");
const guideOf = (guides, line) => { const g = guides.find((o) => o.line === line); return g && { x: g.x, top: g.top, bottom: g.bottom }; };

test("a block's guide is the line its lit shape draws, exactly: a do on one row", () => {
  const guides = blockGuides({ doc, rowsOf });
  assert.deepEqual(guides.map((g) => [g.line, g.end]), [[1, 6]]);
  assert.deepEqual(guideOf(guides, 1), litBar(blockLit({ doc, rowsOf, lines: [1, 6], by: "block" })));
});

test("a block's guide is the line its lit shape draws, exactly: a call over several lines, its do on the last", () => {
  const guides = blockGuides({ doc: fxDoc, rowsOf: fxRows });
  assert.deepEqual(guides.map((g) => [g.line, g.end]), [[1, 8], [2, 7]], "one a block, from its first line: none from the call's later lines");
  assert.deepEqual(guideOf(guides, 2), litBar(blockLit({ doc: fxDoc, rowsOf: fxRows, lines: [2, 3, 4, 7] })));
});

test("a block's guide is the line its lit shape draws, exactly: a do wrapped onto three rows", () => {
  const guides = blockGuides({ doc: wrapDoc, rowsOf: wrapRows });
  assert.deepEqual(guideOf(guides, 2), litBar(blockLit({ doc: wrapDoc, rowsOf: wrapRows, lines: [2, 5] })));
});

test("only the blocks over the lines drawn have guides", () => {
  assert.deepEqual(blockGuides({ doc: fxDoc, rowsOf: fxRows, from: 8 }).map((g) => g.line), [1], "the with_fx ends before line 8");
  assert.deepEqual(blockGuides({ doc: fxDoc, rowsOf: fxRows, to: 1 }).map((g) => g.line), [1], "the with_fx starts after line 1");
});

test("a guide is as wide as a lit block's line, its middle on the line's", () => {
  assert.deepEqual(guideBox({ x: 16, top: 40, bottom: 120, k: 1 }), { left: 15, top: 40, width: 2, height: 80 });
  assert.deepEqual(guideBox({ x: 16, top: 40, bottom: 120, k: 0.5 }), { left: 15.5, top: 40, width: 1, height: 80 });
});

test("on a smaller line its measures are scaled: the shape stands off its code and from the next by less", () => {
  const at = (k) => litShapes({ lines: [2], byOf: () => "sound", rowsOf, endOf: () => 0, k })[0].o;
  const full = at(1), half = at(0.5);
  assert.equal(full.left, 20 - 11);   // the code at column 2, the shape PAD_X off it
  assert.equal(half.left, 20 - 5.5);
  assert.ok(half.top < full.top && half.bottom > full.bottom, "less of the line's GAP is left at top and bottom");
});

// Run's flash and the selection, in the shapes the code is lit in (src/flash-fade.js runOutlines): over the lines they
// light up, a lit line's outline is its lit shape's, and the lines not lit are one shape round them.
const ALL = [1, 2, 3, 4, 5, 6];
const endOf = (by) => (n) => { const m = blockEndLine(doc, n); return m && by.has(m) && by.get(m) === by.get(n) ? m : 0; };
const runOver = (by, lit = [...by.keys()]) => runOutlines({ lines: ALL, lit, byOf: (n) => by.get(n), rowsOf, endOf: endOf(by) });
const litOver = (by) => litShapes({ lines: [...by.keys()].sort((a, b) => a - b), byOf: (n) => by.get(n), rowsOf, endOf: endOf(by) }).map((s) => s.o.d);

test("with nothing lit, the lines are one shape round them all, as Run's flash has always been", () => {
  assert.equal(runOver(new Map()).length, 1);
});

test("a lit line takes its lit shape's own outline, path for path, and parts the lines not lit either side of it", () => {
  const by = new Map([[3, "sound"]]), run = runOver(by);
  assert.equal(run.length, 3, "lines 1 and 2, line 3, lines 4 to 6");
  assert.ok(run.some((o) => o.d === litOver(by)[0]), "line 3's outline is its lit shape's");
});

test("a lit block takes its block's shape, its do, its bar and its end, as one path, as the lit shapes draw it", () => {
  const by = new Map([[1, "block"], [6, "block"], [2, "sound"]]), run = runOver(by).map((o) => o.d);
  for (const d of litOver(by)) assert.ok(run.includes(d), d);
});

test("a do lit up in its lit shape whose end is not takes the do's own shape, not the block's", () => {
  // the selection: the end line only partly selected, so not one to take its lit shape
  const by = new Map([[1, "block"], [6, "block"]]), run = runOver(by, [1]);
  assert.equal(run[0].d, litOver(new Map([[1, "block"]]))[0], "the do's outline alone");
  assert.equal(run.length, 2, "the do, and lines 2 to 6 not in their lit shapes as one");
});

test("a row's inset is carried to its first box's left side and its last box's right, scaled, not taken off the boxes", () => {
  const [b] = litBoxes({ ...rowsOf(2), inset: [8, 0] }, 0.5);
  assert.deepEqual([b.left, b.width, b.inL, b.inR], [20, 150, 4, 0]);   // "sample :bd_haus" at column 2, its box whole
});

// A call over three lines with a blank line inside it. The runtime lights every line of a statement, the blank one
// too (scheduler.rb statement_lines), and the shape broke at it: a line of no code has no boxes (Sam, 13 Dec 2026, a
// play with blank lines between its options, drawn as three shapes).
const GAPPED = ["live_loop :lead do", "  play 60,", "", "    release: 2", "  sleep 1", "end"];
const gappedRows = (n) => { const text = GAPPED[n - 1], at = text.search(/\S/); return at < 0 ? null : { boxes: [{ left: at * 10, top: (n - 1) * 20, width: (text.length - at) * 10, height: 20 }], top: (n - 1) * 20, bottom: n * 20 }; };
const gappedRow = (lit) => (n) => litRow(n, { rowsOf: gappedRows, lit, lineBox: (m) => ({ top: (m - 1) * 20, bottom: m * 20 }), k: 1, last: GAPPED.length });
const gappedShapes = (lit) => litShapes({ lines: [...lit.keys()].sort((a, b) => a - b), byOf: (n) => lit.get(n), rowsOf: gappedRow(lit), endOf: () => 0 }).map((s) => ({ line: s.line, also: s.also }));

test("a lit statement with a blank line inside it is one shape: the blank line a bridge between its code either side", () => {
  const lit = new Map([[2, "sound"], [3, "sound"], [4, "sound"]]);
  assert.deepEqual(gappedRow(lit)(3), bridgeRow(gappedRows(2), gappedRows(4), 40, 60, 1), "the selection's bridge (bridgeRow), the same to the pixel");
  assert.deepEqual(gappedShapes(lit), [{ line: 2, also: [3, 4] }]);
});

test("a blank line not lit, or with no lit code on one side of it, is no bridge", () => {
  assert.equal(gappedRow(new Map([[2, "sound"], [4, "sound"]]))(3), null, "not lit: between two statements");
  assert.deepEqual(gappedShapes(new Map([[2, "sound"], [4, "sound"]])), [{ line: 2, also: [] }, { line: 4, also: [] }]);
  assert.equal(gappedRow(new Map([[3, "sound"], [4, "sound"]]))(3), null, "the code above it not lit");
});
