// SPDX-License-Identifier: AGPL-3.0-or-later
// loopscope.js sayHeard: the data-sound a scope sets on its canvas, which style.css fades it by.
import { test, mock } from "node:test";
import assert from "node:assert/strict";
import { sayHeard, SILENT_HOLD_MS } from "../src/loopscope.js";

// A canvas as sayHeard uses one: its dataset, with every change to data-sound counted, as a page-wide watcher (an ad
// blocker's MutationObserver) would hear it.
const canvas = () => {
  const changes = [];
  const dataset = new Proxy({}, { set: (o, k, v) => { if (o[k] !== v) changes.push(v); o[k] = v; return true; } });
  return { dataset, changes };
};
const sounding = { settled: false, samples: new Float32Array(4) };
const settled = { settled: true, samples: null };

test("a scope starts marked off, and is marked on the moment it has sound", () => {
  const c = canvas();
  sayHeard(c);
  assert.equal(c.dataset.sound, "off");
  sayHeard(c, sounding);
  assert.equal(c.dataset.sound, "on");
});

test("a loop's notes with silence between them are one sound: data-sound does not change as each note ends", () => {
  mock.timers.enable({ apis: ["setTimeout"] });
  try {
    const c = canvas();
    sayHeard(c);
    for (let note = 0; note < 8; note++) {
      sayHeard(c, sounding);
      mock.timers.tick(200);
      sayHeard(c, settled);   // the note has decayed: the trace has settled
      mock.timers.tick(SILENT_HOLD_MS - 300);
    }
    assert.deepEqual(c.changes, ["off", "on"], "on once, for all eight notes");
  } finally { mock.timers.reset(); }
});

test("silent for SILENT_HOLD_MS, it is marked off, and on again as soon as there is sound", () => {
  mock.timers.enable({ apis: ["setTimeout"] });
  try {
    const c = canvas();
    sayHeard(c, sounding);
    sayHeard(c, settled);
    mock.timers.tick(SILENT_HOLD_MS - 1);
    assert.equal(c.dataset.sound, "on", "not yet");
    mock.timers.tick(1);
    assert.equal(c.dataset.sound, "off", "silent long enough");
    sayHeard(c, settled);
    mock.timers.tick(SILENT_HOLD_MS * 2);
    sayHeard(c, sounding);
    assert.deepEqual(c.changes, ["on", "off", "on"]);
  } finally { mock.timers.reset(); }
});
