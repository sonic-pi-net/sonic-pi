// SPDX-License-Identifier: AGPL-3.0-or-later
// What every run opens with, for the player's settings (the preferences' switches): on line 1, ahead of the code.
import { test } from "node:test";
import assert from "node:assert/strict";
import { runPrefix, onBeatByDefault } from "../src/run-prefix.js";

const none = { safe: false, warnUnknownOpts: false, externalSynths: false, onBeat: false, buffer: false };

test("with every setting off a run opens with nothing", () => {
  assert.equal(runPrefix(none), "");
  assert.equal(runPrefix({ ...none, buffer: true }), "");
});

test("each setting that is on puts its own call on line 1", () => {
  assert.equal(runPrefix({ ...none, safe: true }), "use_arg_checks true; ");
  assert.equal(runPrefix({ ...none, warnUnknownOpts: true }), "__warn_unknown_opts true; ");
  assert.equal(runPrefix({ ...none, externalSynths: true }), "use_external_synths true; ");
});

test("the Logging switches, turned off, open the run as native's do: no synth lines, no cue lines", () => {
  assert.equal(runPrefix({ ...none, logSynths: false }), "use_debug false; ");
  assert.equal(runPrefix({ ...none, logCues: false }), "use_cue_logging false; ");
  assert.equal(runPrefix({ ...none, logSynths: true, logCues: true }), "");
});

test("Run on the next beat has a buffer's run wait for the beat, as link 1 at the top of its code would", () => {
  assert.equal(runPrefix({ ...none, onBeat: true, buffer: true }), "link 1; ");
});

test("a run that is not a buffer's is never held for the beat: a key, a card and a sample's preview sound at once", () => {
  assert.equal(runPrefix({ ...none, onBeat: true, buffer: false }), "");
  assert.equal(runPrefix({ ...none, safe: true, onBeat: true }), "use_arg_checks true; ");
});

test("a buffer the DAW's transport starts is never held for the beat: it starts as the DAW starts", () => {
  assert.equal(runPrefix({ ...none, onBeat: true, buffer: true, byTransport: true }), "");
  assert.equal(runPrefix({ ...none, safe: true, onBeat: true, buffer: true, byTransport: true }), "use_arg_checks true; ");
});

test("the wait comes after the settings, and the prefix stays on one line so every line of the code keeps its number", () => {
  const all = runPrefix({ safe: true, warnUnknownOpts: true, externalSynths: true, logSynths: false, logCues: false, onBeat: true, buffer: true });
  assert.equal(all, "use_arg_checks true; __warn_unknown_opts true; use_external_synths true; use_debug false; use_cue_logging false; link 1; ");
  assert.ok(!all.includes("\n"));
});

test("Run on the next beat starts on in a plugin and off on the web, until the player sets it", () => {
  assert.equal(onBeatByDefault({ inPlugin: true }), true);
  assert.equal(onBeatByDefault({ inPlugin: false }), false);
});
