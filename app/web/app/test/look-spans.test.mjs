// The element a written list gave, as a span of the code (src/look-spans.js): the runtime says where the element
// is written, from the compiler's own parser, as lines and byte columns; the page turns those into places in its text.
import { test } from "node:test";
import assert from "node:assert/strict";
import { lookSpan, lookWithout, lookHold, lookLight, LOOK_FIRST_MS } from "../src/look-spans.js";

const text = (code, s) => (s ? code.slice(s.from, s.to) : null);

test("an element's span, and its list's place, from lines and columns", () => {
  const code = "kick  = [1,0,0,0, 1,0,0,0]\nplay kick.tick";
  const s = lookSpan(code, { line: 1, col: 8, from: [1, 18], to: [1, 19] });
  assert.deepEqual([text(code, s), s.from, s.list], ["1", 18, 8]);
});

test("an element on a later line than its list opens, and one over several lines", () => {
  const code = "notes = [:c4, :e4,   # low\n         :g4, [1,\n 2]]\nplay notes.tick";
  assert.equal(text(code, lookSpan(code, { line: 1, col: 8, from: [2, 9], to: [2, 12] })), ":g4");
  assert.equal(text(code, lookSpan(code, { line: 1, col: 8, from: [2, 14], to: [3, 3] })), "[1,\n 2]");
});

test("columns are the runtime's, in bytes: characters before that take more than one", () => {
  const code = "x = \"é♪\"; play [60, 62].tick";
  const bytes = (s) => new TextEncoder().encode(s).length;
  const s = lookSpan(code, { line: 1, col: bytes("x = \"é♪\"; play "), from: [1, bytes("x = \"é♪\"; play [60, ")], to: [1, bytes("x = \"é♪\"; play [60, 62")] });
  assert.deepEqual([text(code, s), s.list], ["62", code.indexOf("[")]);
});

test("nothing where the code has no such place: a line or a column past its end", () => {
  const code = "play [1, 2, 3].tick";
  assert.equal(lookSpan(code, { line: 9, col: 5, from: [9, 6], to: [9, 7] }), null);
  assert.equal(lookSpan(code, { line: 1, col: 5, from: [1, 6], to: [1, 70] }), null);
  assert.equal(lookSpan(code, { line: 1, col: 5, from: [1, 7], to: [1, 6] }), null);
});

test("a run with something ahead of its first line: the columns on line 1 are the code's own without it", () => {
  const code = "play [60,\n 62].tick", ran = { line: 1, col: 25, from: [2, 1], to: [2, 3] };   // 20 bytes ahead of line 1
  assert.deepEqual(lookWithout(ran, 20), { line: 1, col: 5, from: [2, 1], to: [2, 3] });
  assert.equal(text(code, lookSpan(code, lookWithout(ran, 20))), "62");
  assert.equal(text(code, lookSpan(code, lookWithout({ line: 1, col: 25, from: [1, 26], to: [1, 28] }, 20))), "60");
  assert.equal(lookSpan(code, lookWithout({ line: 1, col: 5, from: [1, 6], to: [1, 8] }, 20)), null, "a place inside what was ahead is no place in the code");
});

test("a light lasts a step and a half of the pace its list is read at", () => {
  const first = lookHold(undefined, 1000);
  assert.deepEqual(first, { at: 1000, hold: LOOK_FIRST_MS });
  assert.deepEqual(lookHold(first, 1125), { at: 1125, hold: 187.5 });
  assert.equal(lookHold({ at: 0, hold: 1 }, 8000).hold, 12000, "a list read every eight seconds stays lit between");
});

test("each thread reading a list has a light of its own there", () => {
  const left = { thread: 7, name: "left" }, right = { thread: 9, name: "right" };
  assert.notEqual(lookLight(12, left), lookLight(12, right), "two loops reading one list");
  assert.equal(lookLight(12, left), lookLight(12, { thread: 31, name: "left" }), "a live loop keeps its light when a run gives it a new thread");
  assert.notEqual(lookLight(12, left), lookLight(40, left), "one loop reading two lists");
  assert.notEqual(lookLight(12, { thread: 7, name: null }), lookLight(12, { thread: 9, name: null }), "threads with no name go by their ids");
  assert.notEqual(lookLight(12, { thread: 7, name: null }), lookLight(12, { thread: 3, name: "7" }), "a name is never taken for an id");
});
