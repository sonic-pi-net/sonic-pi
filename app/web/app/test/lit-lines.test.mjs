// SPDX-License-Identifier: AGPL-3.0-or-later
// createLitLines (app/src/lit-lines.js): how many times flash() calls apply(), and with which lines.
import test from "node:test";
import assert from "node:assert/strict";
import { createLitLines } from "../src/lit-lines.js";
import { createDueQueue } from "../src/due-queue.js";

// Stub clock and timers: advance(ms) moves `time` forward and runs the timers that come due. `applied` records every
// apply() call as the line numbers it lit (adds) and put out (drops).
function rig(hold = 150) {
  let time = 0, ids = 0;
  const pending = new Map(), applied = [], soon = [];
  const queue = createDueQueue({
    now: () => time,
    setTimer: (fn, ms) => { pending.set(++ids, { fn, at: time + ms }); return ids; },
    clearTimer: (id) => pending.delete(id),
  });
  const flush = () => { while (soon.length) soon.shift()(); };
  const lit = createLitLines({
    hold,
    now: () => time,
    after: (ms, fn) => queue.after(ms, fn),
    soon: (fn) => soon.push(fn),
    apply: (adds, drops) => applied.push({ adds: adds.map((a) => a.line), drops: drops.map((d) => d.line) }),
  });
  const advance = (ms) => {
    const end = time + ms;
    for (;;) {
      const next = [...pending.entries()].filter(([, t]) => t.at <= end).sort((a, b) => a[1].at - b[1].at)[0];
      if (!next) break;
      time = Math.max(time, next[1].at);
      pending.delete(next[0]);
      next[1].fn();
      flush();
    }
    time = end;
  };
  return { lit, applied, flush, advance };
}

test("flash() on a lit line does not call apply(), and apply() puts the line out 150 ms after that flash()", () => {
  const r = rig();
  r.lit.flash(7);
  r.flush();
  r.advance(100);
  r.lit.flash(7);
  r.flush();
  assert.deepEqual(r.applied, [{ adds: [7], drops: [] }], "one apply() call, to light the line");
  r.advance(100);
  assert.equal(r.applied.length, 1, "200 ms after the first flash the line is still lit");
  r.advance(60);
  assert.deepEqual(r.applied, [{ adds: [7], drops: [] }, { adds: [], drops: [7] }]);
});

test("a hold given as a function is asked at each flash(): the editor's Flash fade, changed while lines are lit", () => {
  let ms = 700;
  const r = rig(() => ms);
  r.lit.flash(4);
  r.flush();
  r.advance(500);
  ms = 300;          // Flash fade set shorter: the next flash() holds the line 300 ms from then
  r.lit.flash(4);
  r.flush();
  r.advance(250);
  assert.equal(r.applied.length, 1, "750 ms after the first flash, 250 after the second, the line is still lit");
  r.advance(60);
  assert.deepEqual(r.applied, [{ adds: [4], drops: [] }, { adds: [], drops: [4] }]);
});

test("flash() on three lines in one task calls apply() once to light them and once to put them out", () => {
  const r = rig();
  for (const line of [3, 4, 5]) r.lit.flash(line);
  r.flush();
  assert.deepEqual(r.applied, [{ adds: [3, 4, 5], drops: [] }]);
  r.advance(200);
  assert.deepEqual(r.applied[1], { adds: [], drops: [3, 4, 5] });
  assert.equal(r.applied.length, 2);
});

test("1,000 flash() calls on one line over a second call apply() twice", () => {
  const r = rig();
  for (let i = 0; i < 1000; i++) {
    r.lit.flash(9);
    r.flush();
    r.advance(1);
  }
  r.advance(200);
  assert.deepEqual(r.applied, [{ adds: [9], drops: [] }, { adds: [], drops: [9] }]);
});

test("flash() lights a line again after apply() has put it out", () => {
  const r = rig();
  r.lit.flash(2);
  r.flush();
  r.advance(200);
  r.lit.flash(2);
  r.flush();
  assert.deepEqual(r.applied.map((a) => a.adds), [[2], [], [2]]);
});

test("after clear(), flash() lights the line again and the timer of the earlier flash() does not call apply()", () => {
  const r = rig();
  r.lit.flash(2);
  r.flush();
  r.lit.clear();   // editor.js calls clear() on a document change, after flashField has removed its lit lines
  r.lit.flash(2);
  r.flush();
  assert.deepEqual(r.applied.map((a) => a.adds), [[2], [2]]);
  r.advance(200);
  assert.deepEqual(r.applied[2], { adds: [], drops: [2] });
  assert.equal(r.applied.length, 3);
});

test("apply() gets an id with each line it lights and the same id when it puts the line out", () => {
  const ends = [];
  let time = 0;
  const waiting = [];
  const lit = createLitLines({
    hold: 150, now: () => time, after: (ms, fn) => waiting.push(fn), soon: (fn) => fn(),
    apply: (adds, drops) => ends.push(...adds.map((a) => ["add", a.line, a.id]), ...drops.map((d) => ["drop", d.line, d.id])),
  });
  lit.flash(1);
  time = 200;
  waiting.shift()();
  assert.equal(ends[0][0], "add");
  assert.deepEqual(ends[1], ["drop", 1, ends[0][2]]);
});

// The editor passes the Flash code and Flash gutter settings as a flash's options (main.js flashLine). A loop that
// flashes a line every 20 ms keeps the line lit for as long as it plays, so a setting changed in that time has to
// reach a line that is already lit.
test("flash() with other options on a lit line calls apply() to light the line again with those options", () => {
  let time = 0;
  const applied = [], soon = [], timers = [];
  const lit = createLitLines({
    hold: 150,
    now: () => time,
    after: (ms, fn) => timers.push({ at: time + ms, fn }),
    soon: (fn) => soon.push(fn),
    apply: (adds, drops) => applied.push({ adds, drops }),
  });
  const flush = () => { while (soon.length) soon.shift()(); };
  const advance = (ms) => {
    time += ms;
    for (const t of timers.splice(0).sort((a, b) => a.at - b.at)) (t.at <= time ? t.fn() : timers.push(t));
    flush();
  };
  lit.flash(1, { wash: true, dot: false });
  flush();
  advance(20);
  lit.flash(1, { wash: true, dot: false });
  flush();
  assert.equal(applied.length, 1, "the same options: the line is only held lit");
  advance(20);
  lit.flash(1, { wash: false, dot: true });
  flush();
  assert.equal(applied.length, 2, "other options: apply() is called again");
  assert.deepEqual(applied[1].adds.map(({ line, wash, dot }) => ({ line, wash, dot })), [{ line: 1, wash: false, dot: true }]);
  assert.notEqual(applied[1].adds[0].id, applied[0].adds[0].id, "the line is lit under a new id");
  // The first flash's timer comes due 150 ms after it. The line was lit again 40 ms in, so it stays lit until 190 ms.
  advance(120);
  assert.equal(applied.length, 2, "160 ms after the first flash the line is still lit");
  advance(40);
  assert.deepEqual(applied[2]?.drops.map((d) => d.line), [1], "the line goes out 150 ms after the latest flash");
  assert.equal(applied[2].drops[0].id, applied[1].adds[0].id);
});

test("a held line stays lit past its flash's hold, and goes out one hold after it is released", () => {
  const { lit, applied, advance, flush } = rig(150);
  lit.flash(4);
  lit.hold(4);
  flush();
  advance(1000);
  assert.deepEqual(applied, [{ adds: [4], drops: [] }]);
  lit.release(4);
  advance(149);
  assert.equal(applied.length, 1);
  advance(1);
  assert.deepEqual(applied[1], { adds: [], drops: [4] });
});

test("holding a line that is not lit lights it, once; a flash on it while held lights nothing more", () => {
  const { lit, applied, advance, flush } = rig(150);
  lit.hold(7);
  flush();
  lit.flash(7);
  flush();
  advance(500);
  assert.deepEqual(applied, [{ adds: [7], drops: [] }]);
  lit.release(7);
  advance(150);
  assert.deepEqual(applied[1], { adds: [], drops: [7] });
});

test("a line released and flashed again goes out one hold after the flash", () => {
  const { lit, applied, advance, flush } = rig(150);
  lit.hold(2);
  flush();
  lit.release(2);
  advance(100);
  lit.flash(2);
  advance(149);
  assert.equal(applied.length, 1);
  advance(1);
  assert.deepEqual(applied[1], { adds: [], drops: [2] });
});
