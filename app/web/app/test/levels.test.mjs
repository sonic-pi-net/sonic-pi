// SPDX-License-Identifier: AGPL-3.0-or-later
// The strip's Levels meter keeps native's timing (app/src/levels.js, app/gui/visualizer/scope_window.cpp): a peak in
// at once and out at 26 dB a second, and the hot overdrive past the 0 dB line only while the limiter's input is over
// full scale and the mix is still at the ceiling.
import { test } from "node:test";
import assert from "node:assert/strict";
import { newLevels, stepLevels, dbToFrac, windowPeaks, FLOOR_DB, WALL, OVER_MOST_DB } from "../src/levels.js";

const close = (a, b, why) => assert.ok(Math.abs(a - b) < 1e-6, `${why}: ${a} is not ${b}`);
const db = (d) => 10 ** (d / 20);

test("a peak shows at once and falls at 26 dB a second", () => {
  const st = newLevels();
  assert.equal(stepLevels(st, [db(-6), db(-12)], null, 16), true);
  close(st.peak[0], -6, "left at once");
  close(st.peak[1], -12, "right at once");
  stepLevels(st, null, null, 100);   // nothing new: falling
  close(st.peak[0], -6 - 2.6, "left after 100 ms");
  stepLevels(st, [db(-20), db(-20)], null, 100);   // quieter than the falling bar: it goes on falling
  close(st.peak[0], -6 - 5.2, "left after 200 ms");
  close(st.peak[1], -12 - 5.2, "right falling too, -20 dB under where it has got to");
  stepLevels(st, [db(-1), db(-1)], null, 16);   // louder than the falling bar: up at once
  close(st.peak[1], -1, "right up at once");
});

test("a long gap moves the bar as far as 200 ms would, and the last half-dB over the floor is shut", () => {
  const st = newLevels();
  stepLevels(st, [db(-30), db(-30)], null, 16);
  stepLevels(st, null, null, 5000);
  close(st.peak[0], -30 - 5.2, "a long gap");
  st.peak = [FLOOR_DB + 0.4, FLOOR_DB + 0.4];
  assert.equal(stepLevels(st, null, null, 0), false, "nothing lit");
  assert.deepEqual(st.peak, [FLOOR_DB, FLOOR_DB]);
});

test("the overdrive is how far the limiter's input is over full scale, at most 12 dB, and none without it", () => {
  const st = newLevels();
  stepLevels(st, [db(-0.1), db(-0.1)], [db(-3), db(-2)], 16);
  close(st.over, 0, "under full scale: nothing cut");
  stepLevels(st, [db(-0.1), db(-0.1)], [db(4), db(6)], 16);
  close(st.over, 6, "the louder channel's overdrive");
  stepLevels(st, [db(-0.1), db(-0.1)], [db(30), db(30)], 16);
  close(st.over, OVER_MOST_DB, "at most 12 dB");
});

test("the overdrive falls with the bar, and goes once the level leaves the ceiling or the sound stops", () => {
  const st = newLevels();
  stepLevels(st, [db(-0.1), db(-0.1)], [db(6), db(6)], 16);
  stepLevels(st, [db(-0.1), db(-0.1)], null, 100);   // no new window of the limiter's input: it holds its last
  close(st.over, 6, "held");
  stepLevels(st, [db(-0.1), db(-0.1)], [db(1), db(1)], 100);   // less over: it falls, no faster than 26 dB a second
  close(st.over, 6 - 2.6, "falling");
  stepLevels(st, [db(-3), db(-3)], [db(6), db(6)], 100);   // the bar fallen past 1 dB under the ceiling: nothing can be cut
  close(st.over, 0, "away from the ceiling");
  const quiet = newLevels();
  stepLevels(quiet, [db(-0.1), db(-0.1)], [db(6), db(6)], 16);
  stepLevels(quiet, null, null, 16);   // no new sound: the overdrive runs down to nothing at once (its target is 0)
  assert.ok(quiet.over < 6, `it falls once the sound stops: ${quiet.over}`);
});

test("with Volume turned down the output's ceiling is lower by as much, and the overdrive still shows", () => {
  const st = newLevels();
  stepLevels(st, [db(-12.1), db(-12.1)], [db(6), db(6)], 16, -12);   // Volume at -12 dB: the limited mix reads -12
  close(st.over, 6, "cut 6 dB, the output held at the lowered ceiling");
  stepLevels(st, [db(-12.1), db(-12.1)], [db(6), db(6)], 16);   // read against a ceiling of 0 it would be taken for quiet
  close(st.over, 0, "the same output under a ceiling of 0 dB");
});

test("0 dB sits at the wall; -18 dB at 45% of the way to it; the floor at the start", () => {
  close(dbToFrac(0), WALL, "0 dB");
  close(dbToFrac(-18), WALL * 0.45, "-18 dB");
  close(dbToFrac(FLOOR_DB), 0, "the floor");
  close(dbToFrac(6), WALL, "over full scale, the wall: the overdrive is drawn past it");
});

test("a window's peak per channel, from its interleaved samples", () => {
  assert.deepEqual(windowPeaks({ channels: 2, interleaved: new Float32Array([0.1, -0.5, -0.25, 0.2]) }), [0.25, 0.5]);
  assert.equal(windowPeaks(null), null);
});
