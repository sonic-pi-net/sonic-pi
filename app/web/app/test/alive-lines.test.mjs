// SPDX-License-Identifier: AGPL-3.0-or-later
// createAlive (app/src/alive-lines.js): which lines are held lit, from the records and the process table's rows.
import test from "node:test";
import assert from "node:assert/strict";
import { createAlive } from "../src/alive-lines.js";

const FIELDS = ["uid", "kind", "state", "node"];
const KIND = { liveLoop: 2, fx: 6, synth: 7 };
const table = (...rows) => Float64Array.from(rows.flatMap((r) => [r.uid ?? 0, r.kind, r.state ?? 0, r.node ?? -1]));
const idOf = (uid) => `thread-${uid}`;
const held = (a, rows, now) => a.frame(table(...rows), now, idOf).map((h) => `${h.job}:${h.line}:${h.by}`).sort();
const synth = (node, line, { job = 1, thread = "thread-5", t = 0 } = {}) => ({ kind: "synth", node, line, job, thread, t });

test("a sound's line is held from its moment until its node's row says it has ended", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, new Map([[3, "sound"]]), 10);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 10.1), ["1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 12), ["1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100, state: 3 }], 12.1), []);
  assert.equal(a.size, 0);
});

test("a chord's line is held until the last of its nodes has ended, and a node whose row has gone has ended", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.note(synth(101, 3));
  a.begin(1, "thread-5", 0, new Map([[3, "sound"]]), 10);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }, { kind: KIND.synth, node: 101 }], 10.1), ["1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 101 }], 10.2), ["1:3:sound"]);
  assert.deepEqual(held(a, [], 10.3), []);
});

test("a node that never has a row is given up a second after its moment", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, new Map([[3, "sound"]]), 10);
  assert.deepEqual(held(a, [], 10.9), ["1:3:sound"]);
  assert.deepEqual(held(a, [], 11.1), []);
});

test("a line with no node of its own is not held: a control's, a sleep's", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-5", 0, new Map([[4, "control"]]), 10);
  assert.deepEqual(held(a, [], 10.1), []);
});

test("a with_fx's header is held while its fx node is open; its end is not the page's to find", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(200, 2));   // the fx's own synth, made on the with_fx line
  a.begin(1, "thread-5", 0, new Map([[2, "block"], [6, "block"]]), 10);
  assert.deepEqual(held(a, [{ kind: KIND.fx, node: 200 }], 10.1), ["1:2:block"]);
  assert.deepEqual(held(a, [{ kind: KIND.fx, node: 200, state: 3 }], 15), []);
});

test("a live loop's header, the least block line of its round with no node of its own, is held while its thread is going", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-5", 0, new Map([[1, "block"], [9, "block"]]), 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }], 10.1), ["1:1:block"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 2 }], 30), ["1:1:block"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 5 }], 30.1), [], "stopped");
});

test("a with_fx part-way through a loop's round is the fx's alone: its end is not taken for a loop's header", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(200, 4, { t: 0.5 }));
  a.begin(1, "thread-5", 0.5, new Map([[4, "block"], [7, "block"]]), 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }, { kind: KIND.fx, node: 200 }], 10.1), ["1:4:block"]);
});

test("a loop's round that starts with a with_fx: the loop's header is found whichever order the lines come in", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(200, 2));
  a.begin(1, "thread-5", 0, new Map([[2, "block"], [5, "block"], [1, "block"], [6, "block"]]), 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }, { kind: KIND.fx, node: 200 }], 10.1), ["1:1:block", "1:2:block"]);
});

test("a loop taken over by a later run is held at that run's line, not the earlier one's too", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-5", 0, new Map([[1, "block"], [9, "block"]]), 10);
  a.begin(2, "thread-5", 1, new Map([[3, "block"], [11, "block"]]), 11);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }], 11.1), ["2:3:block"]);
});

test("clear() forgets everything held", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, new Map([[3, "sound"]]), 10);
  a.clear();
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 10.1), []);
});
