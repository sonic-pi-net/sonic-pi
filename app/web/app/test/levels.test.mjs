// SPDX-License-Identifier: AGPL-3.0-or-later
// The strip's Levels meter keeps native's timing (app/src/levels.js, app/gui/visualizer/scope_window.cpp): a peak in
// at once and out at 26 dB a second, and the hot overdrive past the 0 dB line only while the limiter's input is over
// full scale and the mix is still at the ceiling.
import { test } from "node:test";
import assert from "node:assert/strict";
import { newLevels, stepLevels, dbToFrac, windowPeaks, drawLevels, FLOOR_DB, WALL, OVER_MOST_DB } from "../src/levels.js";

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

// a canvas of the given size, its drawing kept: each cell as [x, y, w, h, colour, alpha]
const canvasOf = (w, h) => {
  const drawn = [], ctx = { setTransform() {}, clearRect() {}, fillStyle: "", globalAlpha: 1, fillRect(x, y, cw, ch) { drawn.push([x, y, cw, ch, this.fillStyle, this.globalAlpha]); } };
  return { drawn, canvas: { clientWidth: w, clientHeight: h, width: 0, height: 0, getContext: () => ctx } };
};
const COLOURS = { level: "level", hot: "hot", off: "off", fader: "fader" };

test("the strip's meter: two rows filling its box, the fader its height, unlit cells faint and fainter past the fader", () => {
  const { canvas, drawn } = canvasOf(150, 24), st = newLevels();
  st.peak = [-6, FLOOR_DB];
  drawLevels(canvas, st, COLOURS, 0.5);
  const cells = drawn.slice(0, -1), fader = drawn.at(-1);
  assert.deepEqual(fader, [71, 0, 4, 24, "fader", 1], "the fader, its right edge on the level it sets");
  assert.deepEqual([...new Set(cells.map((c) => c[1]))], [0, 14.5], "rows from the top of the box to its foot");
  const left = cells.filter((c) => c[1] === 0);
  assert.equal(left.length, 33);
  assert.ok(left.slice(0, 16).every((c) => c[4] === "level" && c[5] === 1), "lit up to the fader");
  assert.ok(left.slice(17).every((c) => c[4] === "off" && Math.abs(c[5] - 0.08) < 1e-9), "past it, fainter");
  assert.ok(cells.filter((c) => c[1] === 14.5).slice(0, 16).every((c) => c[4] === "off" && c[5] === 0.18), "a silent row, faint");
});

test("the toggle's meter in small: 2px cells the box's height, no fader, its unlit cells stronger", () => {
  const { canvas, drawn } = canvasOf(23, 13), st = newLevels();
  st.peak = [-6, FLOOR_DB];
  drawLevels(canvas, st, COLOURS, 1, { cellW: 2, cellGap: 1, offAlpha: 0.4, faderBar: false });
  assert.equal(drawn.length, 16, "8 cells a row, and no fader");
  assert.ok(drawn.every((c) => c[2] === 2 && c[3] === 5), "each 2px by 5px");
  assert.deepEqual(drawn.filter((c) => c[1] === 0).map((c) => c[0]), [0, 3, 6, 9, 12, 15, 18, 21], "a 1px gap between");
  assert.deepEqual([...new Set(drawn.map((c) => c[1]))], [0, 8], "the rows from top to bottom, 3px apart");
  assert.deepEqual(drawn.filter((c) => c[1] === 0).map((c) => c[4]), ["level", "level", "level", "level", "level", "level", "level", "off"], "-6 dB lights 7 of the 8");
  assert.ok(drawn.filter((c) => c[1] === 8).every((c) => c[4] === "off" && c[5] === 0.4), "silent, the toggle's own colour at 0.4");
});

test("a meter is drawn again only when its cells would change: a level that moves within a cell draws nothing", () => {
  const { canvas, drawn } = canvasOf(23, 13), st = newLevels(), small = { cellW: 2, cellGap: 1, offAlpha: 0.4, faderBar: false };
  st.peak = [-7, FLOOR_DB];
  drawLevels(canvas, st, COLOURS, 1, small);
  assert.equal(drawn.length, 16, "drawn");
  assert.equal(drawn.filter((c) => c[1] === 0 && c[4] === "level").length, 6, "6 of the 8 lit");
  st.peak = [-8, FLOOR_DB];   // falling, still 6 of the 8 lit
  drawLevels(canvas, st, COLOURS, 1, small);
  assert.equal(drawn.length, 16, "the same cells: not drawn again");
  drawLevels(canvas, st, { ...COLOURS, level: "other" }, 1, small);
  assert.equal(drawn.length, 32, "another colour: drawn");
  st.peak = [-30, FLOOR_DB];
  drawLevels(canvas, st, { ...COLOURS, level: "other" }, 1, small);
  assert.equal(drawn.length, 48, "fewer lit: drawn");
  canvas.clientWidth = 26;
  drawLevels(canvas, st, { ...COLOURS, level: "other" }, 1, small);
  assert.equal(drawn.length, 66, "a wider box, 9 cells a row: drawn");
});

test("a light cut by the limiter lights the last cell short of the fader, in the strip's meter and the toggle's", () => {
  const strip = canvasOf(150, 24), small = canvasOf(23, 13), st = newLevels();
  st.peak = [-0.1, -0.1];
  st.over = 0.5;   // under a cell's worth of either run
  drawLevels(strip.canvas, st, COLOURS, 0.5);
  drawLevels(small.canvas, st, COLOURS, 1, { cellW: 2, cellGap: 1, offAlpha: 0.4, faderBar: false });
  assert.deepEqual(strip.drawn.filter((c) => c[1] === 0).slice(14, 18).map((c) => c[4]), ["level", "level", "hot", "off"], "the strip's: the cell at the fader");
  assert.deepEqual(small.drawn.filter((c) => c[1] === 0).map((c) => c[4]), ["level", "level", "level", "level", "level", "level", "level", "hot"], "the toggle's: its end");
  st.over = 0;
  const calm = canvasOf(23, 13);
  drawLevels(calm.canvas, st, COLOURS, 1, { cellW: 2, cellGap: 1, offAlpha: 0.4, faderBar: false });
  assert.ok(calm.drawn.every((c) => c[4] === "level"), "nothing cut: none hot");
});
