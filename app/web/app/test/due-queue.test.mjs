// SPDX-License-Identifier: AGPL-3.0-or-later
// createDueQueue (app/src/due-queue.js): many delayed callbacks on one pending timer.
import test from "node:test";
import assert from "node:assert/strict";
import { createDueQueue } from "../src/due-queue.js";

// Stub clock and timers: advance(ms) moves `time` forward and runs the timers that come due. `pending` holds every
// timer that has been set and has not fired or been cleared.
function rig(options = {}) {
  let time = 0, ids = 0;
  const pending = new Map();
  const queue = createDueQueue({
    now: () => time,
    setTimer: (fn, ms) => { pending.set(++ids, { fn, at: time + ms }); return ids; },
    clearTimer: (id) => pending.delete(id),
    ...options,
  });
  const advance = (ms) => {
    const end = time + ms;
    for (;;) {
      const next = [...pending.entries()].filter(([, t]) => t.at <= end).sort((a, b) => a[1].at - b[1].at)[0];
      if (!next) break;
      time = Math.max(time, next[1].at);
      pending.delete(next[0]);
      next[1].fn();
    }
    time = end;
  };
  return { queue, pending, advance };
}

test("10,000 after() calls leave one pending timer", () => {
  const r = rig({ limit: 20000 });
  let ran = 0;
  for (let i = 0; i < 10000; i++) r.queue.after(100 + i / 100, () => ran++);
  assert.equal(r.pending.size, 1);
  assert.equal(r.queue.size, 10000);
  r.advance(150);
  assert.equal(ran, 5001, "the callbacks due in the first 150 ms have run");
  assert.equal(r.pending.size, 1, "and one timer is pending for the rest");
  r.advance(100);
  assert.equal(ran, 10000);
  assert.equal(r.pending.size, 0, "no timer is left once the queue is empty");
});

test("callbacks run in order of their due time, and in the order added when the times are equal", () => {
  const r = rig();
  const ran = [];
  r.queue.after(30, () => ran.push("c"));
  r.queue.after(10, () => ran.push("a"));
  r.queue.after(20, () => ran.push("b1"));
  r.queue.after(20, () => ran.push("b2"));
  r.advance(15);
  assert.deepEqual(ran, ["a"]);
  r.advance(100);
  assert.deepEqual(ran, ["a", "b1", "b2", "c"]);
});

test("a callback added with a shorter delay than the pending timer runs at its due time", () => {
  const r = rig();
  const ran = [];
  r.queue.after(500, () => ran.push("late"));
  r.queue.after(5, () => ran.push("early"));
  assert.equal(r.pending.size, 1);
  r.advance(10);
  assert.deepEqual(ran, ["early"]);
});

test("over the limit, the oldest callback is dropped and never runs", () => {
  const r = rig({ limit: 3 });
  const ran = [];
  for (const name of ["a", "b", "c", "d"]) r.queue.after(10, () => ran.push(name));
  assert.equal(r.queue.size, 3);
  r.advance(20);
  assert.deepEqual(ran, ["b", "c", "d"]);
});

test("a callback can call after() while it runs", () => {
  const r = rig();
  const ran = [];
  r.queue.after(10, () => { ran.push(1); r.queue.after(10, () => ran.push(2)); });
  r.advance(30);
  assert.deepEqual(ran, [1, 2]);
});
