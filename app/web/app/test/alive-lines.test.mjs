// SPDX-License-Identifier: AGPL-3.0-or-later
// createAlive (app/src/alive-lines.js): which lines are held lit, from the records and the process table's rows.
import test from "node:test";
import assert from "node:assert/strict";
import { createAlive } from "../src/alive-lines.js";

const FIELDS = ["uid", "kind", "state", "node"];
const KIND = { liveLoop: 2, named: 3, thread: 4, fx: 6, synth: 7 };
const table = (...rows) => Float64Array.from(rows.flatMap((r) => [r.uid ?? 0, r.kind, r.state ?? 0, r.node ?? -1]));
const idOf = (uid) => `thread-${uid}`;
const held = (a, rows, now) => a.frame(table(...rows), now, idOf).map((h) => `${h.job}:${h.line}:${h.by}`).sort();
const synth = (node, line, { job = 1, thread = "thread-5", t = 0 } = {}) => ({ kind: "synth", node, line, job, thread, t });
// a flash record, as scheduler.rb record_flash sends it: the line of its synth or fx record, and every line to light
const lit = (by, line, lines = [line]) => ({ by, line, lines });

test("a sound's line is held from its moment until its node's row says it has ended", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, [lit("sound", 3)], 10);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 10.1), ["1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 12), ["1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100, state: 3 }], 12.1), []);
  assert.equal(a.size, 0);
});

test("holds every line of a sound written over several lines until its node ends, finding the node by the record's line", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));   // the runtime records it on its last line
  a.begin(1, "thread-5", 0, [lit("sound", 3, [2, 3])], 10);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 12), ["1:2:sound", "1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100, state: 3 }], 12.1), []);
});

test("a chord's line is held until the last of its nodes has ended, and a node whose row has gone has ended", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.note(synth(101, 3));
  a.begin(1, "thread-5", 0, [lit("sound", 3)], 10);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }, { kind: KIND.synth, node: 101 }], 10.1), ["1:3:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 101 }], 10.2), ["1:3:sound"]);
  assert.deepEqual(held(a, [], 10.3), []);
});

test("two sounds on one line at the same time: holds the line until both nodes end", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 1));
  a.note(synth(101, 1));
  a.begin(1, "thread-5", 0, [lit("sound", 1), lit("sound", 1)], 10);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }, { kind: KIND.synth, node: 101 }], 10.1), ["1:1:sound"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 101 }], 10.2), ["1:1:sound"]);
  assert.deepEqual(held(a, [], 10.3), []);
});

test("a node that never has a row is given up a second after its moment", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, [lit("sound", 3)], 10);
  assert.deepEqual(held(a, [], 10.9), ["1:3:sound"]);
  assert.deepEqual(held(a, [], 11.1), []);
});

test("a control's line is held while the sound it controls plays, a sound made earlier on another line, and let go when it ends", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, [lit("sound", 3)], 10);
  a.note({ ...synth(100, 6, { t: 0.5 }), kind: "control" });   // gui-stream.js "control": the node it is aimed at
  a.begin(1, "thread-5", 0.5, [lit("control", 6)], 10.5);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 10.6), ["1:3:sound", "1:6:control"]);
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100, state: 3 }], 12), []);
});

test("a MIDI flash has no node, so its line is not held", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-5", 0, [lit("midi", 5)], 10);
  assert.deepEqual(held(a, [], 10.1), []);
});

test("holds a with_fx's header and end until its fx node ends", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(200, 2));   // the fx synth, recorded on the with_fx line
  a.begin(1, "thread-5", 0, [lit("fx", 2, [2, 6])], 10);
  assert.deepEqual(held(a, [{ kind: KIND.fx, node: 200 }], 10.1), ["1:2:fx", "1:6:fx"]);
  assert.deepEqual(held(a, [{ kind: KIND.fx, node: 200, state: 3 }], 15), []);
});

test("holds a live_loop's header and end while its thread runs", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-5", 0, [lit("block", 1, [1, 9])], 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }], 10.1), ["1:1:block", "1:9:block"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 2 }], 30), ["1:1:block", "1:9:block"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 5 }], 30.1), [], "stopped");
});

test("holds an in_thread's header and end while its thread runs, named or not", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-6", 0, [lit("thread", 2, [2, 5])], 10);
  assert.deepEqual(held(a, [{ uid: 6, kind: KIND.thread, state: 1 }], 10.1), ["1:2:thread", "1:5:thread"]);
  assert.deepEqual(held(a, [{ uid: 6, kind: KIND.named, state: 2 }], 20), ["1:2:thread", "1:5:thread"], "one given a name: (process-tree.js KIND)");
  assert.deepEqual(held(a, [{ uid: 6, kind: KIND.thread, state: 3 }], 20.1), [], "done");
});

test("a live_loop on one line with a sound on it: its thread keeps the line held after the sound ends", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 1));
  a.begin(1, "thread-5", 0, [lit("block", 1), lit("sound", 1)], 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }, { kind: KIND.synth, node: 100 }], 10.1), ["1:1:block", "1:1:sound"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }], 10.5), ["1:1:block"]);
});

test("a with_fx inside a live_loop is held by its fx node only, not by the loop's thread", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(200, 4, { t: 0.5 }));
  a.begin(1, "thread-5", 0.5, [lit("fx", 4, [4, 7])], 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }, { kind: KIND.fx, node: 200 }], 10.1), ["1:4:fx", "1:7:fx"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }, { kind: KIND.fx, node: 200, state: 3 }], 10.2), []);
});

test("a live_loop round that starts with a with_fx: the fx node holds the with_fx lines and the thread holds the loop's, in either order", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(200, 2));
  a.begin(1, "thread-5", 0, [lit("fx", 2, [2, 5]), lit("block", 1, [1, 6])], 10);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }, { kind: KIND.fx, node: 200 }], 10.1), ["1:1:block", "1:2:fx", "1:5:fx", "1:6:block"]);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }], 10.2), ["1:1:block", "1:6:block"]);
});

test("a live_loop redefined by a later run is held at the new run's lines only", () => {
  const a = createAlive({ fields: FIELDS });
  a.begin(1, "thread-5", 0, [lit("block", 1, [1, 9])], 10);
  a.begin(2, "thread-5", 1, [lit("block", 3, [3, 11])], 11);
  assert.deepEqual(held(a, [{ uid: 5, kind: KIND.liveLoop, state: 1 }], 11.1), ["2:11:block", "2:3:block"]);
});

test("clear() forgets everything held", () => {
  const a = createAlive({ fields: FIELDS });
  a.note(synth(100, 3));
  a.begin(1, "thread-5", 0, [lit("sound", 3)], 10);
  a.clear();
  assert.deepEqual(held(a, [{ kind: KIND.synth, node: 100 }], 10.1), []);
});
