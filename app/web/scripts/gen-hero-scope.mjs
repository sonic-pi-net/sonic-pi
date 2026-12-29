#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Makes app/src/hero-scope-data.js: what the app's scope of bars (app/src/spectrum.js) shows of one of Sonic Pi's samples,
// for the home page's scope (app/src/hero-scope.js). Needs ffmpeg. Run it again only for another sound:
//   node scripts/gen-hero-scope.mjs
import { execFileSync } from "node:child_process";
import { writeFileSync } from "node:fs";
import path from "node:path";
import { FRAMES, Spectrum } from "../app/src/spectrum.js";

const ROOT = path.resolve(import.meta.dirname, "..");
const SAMPLE = "loop_garzul", FROM = 1, SECONDS = 1.6, RATE = 44100;
const BARS = 256, A_SECOND = 15, STEPS = 4;   // the pictures kept each second, and the spectrum's own steps to each
const QUIET = 0.1;                            // the bars at the top that are never taller than this are left off

const pcm = execFileSync("ffmpeg", ["-v", "error", "-i", path.join(ROOT, `../../etc/samples/${SAMPLE}.flac`), "-f", "f32le", "-ac", "2", "-ar", String(RATE), "-"], { maxBuffer: 1 << 28 });
const both = new Float32Array(pcm.buffer, pcm.byteOffset, pcm.length / 4), left = both.filter((_, i) => i % 2 === 0), right = both.filter((_, i) => i % 2 === 1);
const spectrum = new Spectrum(), kept = [], dt = 1 / A_SECOND / STEPS;
for (let i = -5 * STEPS; i < SECONDS * A_SECOND * STEPS; i++) {   // from a little before, so the first has its bars up
  const end = Math.round((FROM + i * dt) * RATE), { bars } = spectrum.update(left.subarray(end - FRAMES, end), right.subarray(end - FRAMES, end), BARS, RATE, dt * 1000);
  if (i >= 0 && i % STEPS === 0) kept.push(bars.map((b) => Array.from(b)));
}
let top = BARS;
while (top > 1 && kept.every((frame) => frame.every((bars) => bars[top - 1] < QUIET))) top--;
const text = kept.map((frame) => frame.map((bars) => bars.slice(0, top).map((v) => String.fromCharCode(35 + Math.round(v * 56))).join("")).join("")).join("");
writeFileSync(path.join(ROOT, "app/src/hero-scope-data.js"), `// Made by scripts/gen-hero-scope.mjs from Sonic Pi's :${SAMPLE}. Do not edit.
// Pictures of the scope, A_SECOND to the second: in each the left channel's BARS bars, then the right's, a character a
// bar, 0 to 1 as # to [ (character codes 35 to 91)
export const A_SECOND = ${A_SECOND}, BARS = ${top}, PICTURES = ${kept.length};
export const LEVELS = ${JSON.stringify(text)};
`);
console.log(`${kept.length} pictures of 2 x ${top} bars, ${text.length} bytes`);
