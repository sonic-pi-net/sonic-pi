// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// How a lit shape fades (src/flash-fade.js flashCore): the opacities each of its animations runs through, on stand-in
// elements that keep their animations as a browser's do. Time goes by only when a test says so (done).
import test from "node:test";
import assert from "node:assert/strict";
import { flashCore } from "../src/flash-fade.js";

// an element with Web Animations' animate() and getAnimations(): each animation runs until done() finishes them all,
// as the moment passes in a browser, or until a later one cancels it. getAnimations() lists those running and those
// ended that fill on, as a browser's does: one that ended without filling is not listed, though it is not cancelled.
// Its edge and its glow's `rings` (shapeEl's) have animations of their own; `made` is every one, cancelled or not.
function element(lines, { rings = 0 } = {}) {
  const made = [];
  const animator = (list, on) => (keyframes, timing) => {
    const a = { on, keyframes, timing, playState: "running", startTime: null, cancel() { this.playState = "idle"; } };
    list.push(a);
    made.push(a);
    return a;
  };
  const target = (on) => {
    const anims = [];
    return { animate: animator(anims, on), getAnimations: () => anims.filter((a) => a.playState === "running" || (a.playState === "finished" && /forwards|both/.test(a.timing.fill ?? ""))) };
  };
  return {
    ...target("shape"), made,
    dataset: {}, isConnected: true, sp_lines: lines, sp_edge: target("edge"), sp_rings: Array.from({ length: rings }, (_, i) => target(`ring ${i}`)),
    done() { for (const a of made) if (a.playState === "running") a.playState = "finished"; },
    // the opacities its animation runs through, the latest one's
    opacities() { const a = this.getAnimations().at(-1); return a && a.keyframes.map((k) => k.opacity); },
    // its animations not cancelled
    live() { return made.filter((a) => a.playState !== "idle"); },
    // how many of them are on each of its parts
    liveOn() { const n = {}; for (const a of this.live()) n[a.on] = (n[a.on] ?? 0) + 1; return n; },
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

// WebKit keeps every animation until it is cancelled, ended or not, filling or not, its element in the page or not, and
// walks every one it keeps each time it works out the page's styles: a plugin's page open ten hours in Live drew at 10
// to 15 frames a second (14 Dec 2026). A shape is lit again and again for as long as its line plays, and taken away
// when its line goes out: no animation it is given may be left to end by itself.
test("a shape lit again and again has one animation of each kind going, those before it cancelled, ended or not", () => {
  const core = flashCore({ still: () => false, fadeMs: () => 300, litLines: null });
  const el = element([3], { rings: 2 });
  const line = new Map([[3, "sound"]]);
  core.show(3, el);
  for (let i = 0; i < 6; i++) { core.hit(line, 1000 + i * 500); el.done(); }   // each fade ends before the next hit
  core.runEdge("#fff", 4000);
  el.done();
  core.runEdge("#fff", 4500);
  core.hold(line);
  el.done();
  core.hold(new Map());   // out: it fades from its rest
  assert.deepEqual(el.liveOn(), { shape: 1, edge: 2, "ring 0": 1, "ring 1": 1 }, `its fade, its dashes' tick and Run's colour on its edge, each ring's glow; ${el.made.length} made`);
});

test("a shape no longer drawn has every animation it was given cancelled: its fade, its dashes, Run's colour on its edge and its glow", () => {
  const core = flashCore({ still: () => false, fadeMs: () => 300, litLines: null });
  const el = element([3, 4], { rings: 2 });
  core.show(3, el);
  core.shown.get(4)?.add(el) ?? core.shown.set(4, new Set([el]));   // a shape of two lines (flash-fade.js Shape)
  core.hit(new Map([[3, "sound"], [4, "sound"]]), 1000);
  core.runEdge("#fff", 1100);
  el.done();   // all ended, as a moment later in a browser: ended is not cancelled
  core.drop(el);
  assert.ok(el.made.length >= 5, `${el.made.length} made`);
  assert.deepEqual(el.live(), [], "none left");
  assert.deepEqual([...core.shown.keys()], [], "no longer its lines'");
});

test("a shape dropped while it is lit and drawn again later lights as a new one does", () => {
  const core = flashCore({ still: () => false, fadeMs: () => 300, litLines: null });
  const el = element([3]);
  core.show(3, el);
  core.hit(new Map([[3, "sound"]]), 1000);
  core.drop(el);   // a card's shape, no longer drawn, kept for when it is lit again (ui/card.js)
  core.hit(new Map([[3, "sound"]]), 1500);
  assert.deepEqual(el.live(), [], "a hit lights only the shapes drawn");
  core.show(3, el);
  assert.deepEqual(el.opacities()?.at(-1), 0, "drawn again: it fades from its last hit to out");
  assert.equal(el.live().length, 2, "its fade and its dashes' tick");
});
