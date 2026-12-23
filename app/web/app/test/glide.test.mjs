// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The plugin page's preview following a mouse's wheel (glide.js).
import test from "node:test";
import assert from "node:assert/strict";
import { glide, jumped, notched } from "../src/glide.js";

const run = (state, to, frames, dt = 1 / 60) => Array.from({ length: frames }, () => (state = glide(state, to, dt)));

test("a wheel's notch is told from a trackpad's scroll", () => {
  assert.equal(notched({ deltaMode: 0, wheelDeltaY: -120 }), true);   // one notch, whatever the pixels are at this zoom
  assert.equal(notched({ deltaMode: 0, wheelDeltaY: 240 }), true);
  assert.equal(notched({ deltaMode: 1, wheelDeltaY: undefined }), true);   // Firefox counts lines
  assert.equal(notched({ deltaMode: 0, wheelDeltaY: -9 }), false);
  assert.equal(notched({ deltaMode: 0, wheelDeltaY: 0 }), false);   // sideways
});
test("a scroll that jumps is told from one that gathers speed", () => {
  assert.equal(jumped(100, 0), true);
  for (const [i, step] of [2, 9, 22, 41, 60, 55, 38, 20, 8, 1].entries()) assert.equal(jumped(step, [0, 2, 9, 22, 41, 60, 55, 38, 20, 8][i]), false);
});
test("the glide goes one way, never past its place, and is there in about half a second", () => {
  const at = run({ at: 0, speed: 0 }, 1, 30).map((s) => s.at);
  assert.ok(at.every((v, i) => v > (i ? at[i - 1] : 0) && v <= 1));
  assert.ok(at[0] < 0.05, `the first frame is a small one: ${at[0]}`);
  assert.ok(at[29] > 0.93, `at half a second: ${at[29]}`);
});
test("a second notch on the way carries on from the first, with no stop between them", () => {
  const on = run({ at: 0, speed: 0 }, 0.3, 6).at(-1), next = glide(on, 0.6, 1 / 60);
  assert.ok(next.at > on.at && next.speed > on.speed);
});
test("it is in the same place at the same time whatever the screen's rate", () => {
  const slow = run({ at: 0, speed: 0 }, 1, 12, 1 / 60).at(-1), fast = run({ at: 0, speed: 0 }, 1, 28, 1 / 140).at(-1);
  assert.ok(Math.abs(slow.at - fast.at) < 1e-9);
});
