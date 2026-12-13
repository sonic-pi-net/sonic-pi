// SPDX-License-Identifier: AGPL-3.0-or-later
import { test } from "node:test";
import assert from "node:assert/strict";
import { FRAMES, Spectrum, bucketEdges, bucketsFor, follow } from "../src/spectrum.js";

const RATE = 48000;
const sine = (hz, amp = 1) => Float32Array.from({ length: FRAMES }, (_, i) => amp * Math.sin((2 * Math.PI * hz * i) / RATE));
const silence = () => new Float32Array(FRAMES);
// the bucket a frequency falls in, by native's edges
const bucketOf = (hz, buckets) => { const e = bucketEdges(buckets, RATE), bin = Math.floor((hz * FRAMES) / RATE); let k = 0; while (k + 1 < buckets && e[k + 1] <= bin) k++; return k; };
const loudest = (a) => a.indexOf(Math.max(...a));
const SETTLED = 1e6;   // ms: long enough for any rise to have finished

test("native's bucket count: one per 4 px, at least 4, at most 256", () => {
  assert.equal(bucketsFor(463), 115);
  assert.equal(bucketsFor(8), 4);
  assert.equal(bucketsFor(4000), 256);
});

test("native's bucket edges: log-spaced from 30 Hz, each past the last, none past half the FFT", () => {
  const e = bucketEdges(115, RATE);
  assert.equal(e.length, 116);
  assert.equal(e[0], Math.floor((30 * FRAMES) / RATE));
  for (let k = 1; k < e.length; k++) assert.ok(e[k] > e[k - 1] || e[k] === FRAMES / 2, `edge ${k}: ${e[k - 1]} then ${e[k]}`);
  assert.equal(e[115], Math.floor((20000 * FRAMES) / RATE));
  // equal width per octave: the buckets from 1 kHz to 2 kHz as many as from 4 kHz to 8 kHz
  assert.equal(bucketOf(2000, 115) - bucketOf(1000, 115), bucketOf(8000, 115) - bucketOf(4000, 115));
});

test("each channel's own spectrum: a tone on the left shows on the left only, another on the right on the right", () => {
  const s = new Spectrum(), { bars } = s.update(sine(1000), sine(5000), 115, RATE, SETTLED);
  assert.equal(loudest([...bars[0]]), bucketOf(1000, 115));
  assert.equal(loudest([...bars[1]]), bucketOf(5000, 115));
  assert.ok(bars[0][bucketOf(5000, 115)] < 0.2, `the left at 5 kHz: ${bars[0][bucketOf(5000, 115)]}`);
  assert.ok(bars[1][bucketOf(1000, 115)] < 0.2, `the right at 1 kHz: ${bars[1][bucketOf(1000, 115)]}`);
  // a full-scale tone near the top of the 70 dB range; silence at the floor
  assert.ok(bars[0][bucketOf(1000, 115)] > 0.8, `the 1 kHz bar: ${bars[0][bucketOf(1000, 115)]}`);
  assert.ok(bars[0][bucketOf(100, 115)] < 0.05, `the left at 100 Hz: ${bars[0][bucketOf(100, 115)]}`);
});

test("a bar rises to a level eased, 63% of the way in 20 ms, and falls at 60 dB a second over the 70 dB range", () => {
  const k = bucketOf(1000, 115), full = new Spectrum().update(sine(1000), sine(1000), 115, RATE, SETTLED).bars[0][k];
  const s = new Spectrum(), rising = s.update(sine(1000), sine(1000), 115, RATE, 20).bars[0][k];
  assert.ok(Math.abs(rising - full * (1 - Math.exp(-1))) < 1e-6, `rose to ${rising} of ${full}`);
  const up = s.update(sine(1000), sine(1000), 115, RATE, SETTLED).bars[0][k];
  const down = s.update(silence(), silence(), 115, RATE, 100).bars[0][k];
  assert.ok(Math.abs(up - down - (60 / 70) * 0.1) < 1e-6, `fell ${up - down}`);
});

test("a peak follows its bar up, holds half a second at the most, then falls at 45 dB a second", () => {
  const s = new Spectrum(), k = bucketOf(1000, 115);
  const { bars, peaks } = s.update(sine(1000), sine(1000), 115, RATE, SETTLED), top = peaks[0][k];
  assert.equal(top, bars[0][k]);
  assert.equal(s.update(silence(), silence(), 115, RATE, 400).peaks[0][k], top);   // 400 ms on: held
  const after = s.update(silence(), silence(), 115, RATE, 200).peaks[0][k];          // 600 ms on: 100 ms of falling
  assert.ok(Math.abs(top - after - (45 / 70) * 0.1) < 1e-6, `fell ${top - after}`);
});

test("the same rules over another range: the meters' 60 dB", () => {
  const bars = [0.9], peaks = [0.9], ages = [0];
  follow(bars, peaks, ages, 0, 0, 100, 60);
  assert.ok(Math.abs(bars[0] - 0.8) < 1e-9, `the bar: ${bars[0]}`);
  assert.equal(peaks[0], 0.9);
  follow(bars, peaks, ages, 0, 0, 500, 60);   // 600 ms on: 100 ms of falling, 4.5 dB of 60
  assert.ok(Math.abs(peaks[0] - (0.9 - 0.075)) < 1e-9, `the peak: ${peaks[0]}`);
});

test("a new bucket count starts from rest, as native's does", () => {
  const s = new Spectrum();
  s.update(sine(1000), sine(1000), 115, RATE, 16);
  const { bars, peaks } = s.update(silence(), silence(), 100, RATE, 16);
  assert.equal(Math.max(...bars[0], ...peaks[0]), 0);
});
