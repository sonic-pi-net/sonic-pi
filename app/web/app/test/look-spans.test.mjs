// The element a written list gave, as a span of the code (src/look-spans.js): the runtime says where the list
// was written and which element of how many it gave; the page finds that element's characters.
import { test } from "node:test";
import assert from "node:assert/strict";
import { lookSpan, lookHold, LOOK_FIRST_MS } from "../src/look-spans.js";

const text = (code, s) => (s ? code.slice(s.from, s.to) : null);

test("an element of a list, from where the list was written", () => {
  const code = "kick  = [1,0,0,0, 1,0,0,0]\nlive_loop :d do\n  sample :bd_haus, on: kick.tick\nend";
  const s = lookSpan(code, 1, 8, 4, 8);
  assert.deepEqual([text(code, s), s.from, s.list], ["1", code.indexOf("1,0,0,0]"), 8]);
  assert.equal(text(code, lookSpan(code, 1, 8, 0, 8)), "1");
});

test("a ring written either way, and a bools", () => {
  const call = "s = ring( :bd_haus, :sn_dolf).look";
  assert.equal(text(call, lookSpan(call, 1, 4, 1, 2)), ":sn_dolf");
  const lisp = "play (ring 60, 62, 64).tick, on: (bools 1, 0).look";   // the runtime's place is the word, after the bracket
  assert.equal(text(lisp, lookSpan(lisp, 1, 6, 2, 3)), "64");
  assert.equal(text(lisp, lookSpan(lisp, 1, 34, 1, 2)), "0");
});

test("a ring or knit written with spaces inside its bracket", () => {
  const ring = "play ( ring 60, 62, 64).tick", knit = "play (  knit 60, 2, 64, 1 ).look";
  assert.deepEqual([0, 2].map((i) => text(ring, lookSpan(ring, 1, 7, i, 3))), ["60", "64"]);
  assert.deepEqual([0, 2].map((i) => text(knit, lookSpan(knit, 1, 8, i, 4))), ["60", "64"]);
});

test("a knit: the runtime names the written value, one of its arguments", () => {
  const code = "steps = (knit 0.5, 2, 0.25, 8, 0.125, 8)";
  assert.deepEqual([0, 2, 4].map((i) => text(code, lookSpan(code, 1, 9, i, 6))), ["0.5", "0.25", "0.125"]);
});

test("a list written over several lines, and elements that hold commas, strings and comments", () => {
  const code = "notes = [:c4, :e4,   # low\n         :g4, :b4]\nplay notes.tick";
  assert.equal(text(code, lookSpan(code, 1, 8, 2, 4)), ":g4");
  const mixed = "play [chord(:e3, :minor), \"a,b\", [1, 2]].tick";
  assert.deepEqual([0, 1, 2].map((i) => text(mixed, lookSpan(mixed, 1, 5, i, 3))), ["chord(:e3, :minor)", "\"a,b\"", "[1, 2]"]);
});

test("the column is the runtime's, in bytes: characters before the list that take more than one", () => {
  const code = "x = \"é♪\"; play [60, 62].tick";
  assert.equal(text(code, lookSpan(code, 1, new TextEncoder().encode("x = \"é♪\"; play ").length, 1, 2)), "62");
});

test("nothing where the code no longer has that list: another size, another thing, no such line", () => {
  const code = "play [1, 2, 3].tick";
  assert.equal(lookSpan(code, 1, 5, 0, 4), null);
  assert.equal(lookSpan(code, 1, 0, 0, 3), null);
  assert.equal(lookSpan(code, 9, 5, 0, 3), null);
});

test("a light lasts a step and a half of the pace its list is read at", () => {
  const first = lookHold(undefined, 1000);
  assert.deepEqual(first, { at: 1000, hold: LOOK_FIRST_MS });
  assert.deepEqual(lookHold(first, 1125), { at: 1125, hold: 187.5 });
  assert.equal(lookHold({ at: 0, hold: 1 }, 8000).hold, 12000, "a list read every eight seconds stays lit between");
});
