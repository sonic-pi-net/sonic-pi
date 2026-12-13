// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// How a lit shape fades (src/flash-fade.js flashCore): the opacities each of its animations runs through, on stand-in
// elements that keep their animations as a browser's do. Time goes by only when a test says so (done).
import test from "node:test";
import assert from "node:assert/strict";
import { flashCore } from "../src/flash-fade.js";

// an element with Web Animations' animate() and getAnimations(): each animation runs until done() finishes them all,
// as the moment passes in a browser, or until a later one cancels it
function element(lines) {
  const anims = [];
  const animator = (list) => (keyframes, timing) => {
    const a = { keyframes, timing, playState: "running", startTime: null, cancel() { this.playState = "idle"; } };
    list.push(a);
    return a;
  };
  return {
    dataset: {}, isConnected: true, sp_lines: lines, sp_rings: [], sp_edge: { animate: animator([]) },   // its edge's dashes: their own
    animate: animator(anims), getAnimations: () => anims.filter((a) => a.playState !== "idle"),
    done() { for (const a of anims) if (a.playState === "running") a.playState = "finished"; },
    // the opacities its animation runs through, the latest one's
    opacities() { const a = this.getAnimations().at(-1); return a && a.keyframes.map((k) => k.opacity); },
  };
}

// A sound written over two lines is one shape, shown for both of them (flash-fade.js Shape). It is held lit while its
// note plays (alive-lines.js), so a hit leaves it at REST; when the note ends it fades out from there. Visited for
// each of its lines as the hold ended, it took the fade out it had just been given for a fade under way and lit up
// again to full: a call over two lines flashed brighter than the same call on one (Sam, 13 Dec 2026).
test("a shape of two lines fades out from where it rests when its note ends, and does not light up again", () => {
  const core = flashCore({ still: () => false, fadeMs: () => 300, litLines: null });
  const lines = new Map([[6, "sound"], [7, "sound"]]);
  const el = element([6, 7]);
  core.show(6, el);
  core.shown.get(7)?.add(el) ?? core.shown.set(7, new Set([el]));
  el.done();
  core.hold(lines);   // main.js flashLine: held before they flash
  core.hit(lines, 1000);
  assert.deepEqual(el.opacities(), [0.5, 0.5], "the hit leaves it at its rest: it is held");
  el.done();          // the note plays
  core.hold(new Map());
  assert.deepEqual(el.opacities(), [0.5, 0], "its note ended: it fades out from its rest");
  assert.equal(el.getAnimations().length, 1, "one fade, not two");
});

test("a shape of one line fades out from where it rests when its note ends", () => {
  const core = flashCore({ still: () => false, fadeMs: () => 300, litLines: null });
  const lines = new Map([[6, "sound"]]);
  const el = element([6]);
  core.show(6, el);
  el.done();
  core.hold(lines);
  core.hit(lines, 1000);
  el.done();
  core.hold(new Map());
  assert.deepEqual(el.opacities(), [0.5, 0]);
});

test("a shape of two lines whose hold ends while its hit's fade is under way fades out from that hit", () => {
  const core = flashCore({ still: () => false, fadeMs: () => 300, litLines: null });
  const lines = new Map([[6, "sound"], [7, "sound"]]);
  const el = element([6, 7]);
  core.show(6, el);
  core.shown.get(7)?.add(el) ?? core.shown.set(7, new Set([el]));
  el.done();
  core.hit(lines, 1000);   // not held: the hit's fade, up to full and out
  core.hold(lines);        // its note is found a moment later: the fade under way goes to its rest
  assert.deepEqual(el.opacities(), [0.5, 0.5]);
  core.hold(new Map());    // and ends at once: the fade from the hit, out
  const a = el.getAnimations().at(-1);
  assert.deepEqual(el.opacities(), [0, 1, 0]);
  assert.equal(a.startTime, 1000, "from the hit's moment");
});
