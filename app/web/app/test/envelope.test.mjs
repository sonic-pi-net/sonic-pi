// SPDX-License-Identifier: AGPL-3.0-or-later
// ui/envelope.js: finding a synth's envelope in its compiled synthdef, and computing each shape as EnvGen does.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { parseSynthdef, parseSynthdefControls } from "../../web/runtime.js";
import { envelopeOf, levelAt, stagesOf, evaluate } from "../src/ui/envelope.js";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const COMPILED = path.resolve(HERE, "../../../../etc/synthdefs/compiled");
const def = (name) => parseSynthdef(new Uint8Array(fs.readFileSync(path.join(COMPILED, `sonic-pi-${name}.scsyndef`))));
const synths = JSON.parse(fs.readFileSync(path.resolve(HERE, "../../web/data/reference/synths.json"), "utf8")).pages;
// every control at its synthdef default: what the synth gets from a card with no dials changed, at 60 bpm
const untouched = (n, d) => d;

// Step a stage one sample at a time, as SuperSonic's LFUGens.cpp does (EnvGen_nextSegment sets up the stage,
// EnvGen_perform steps it). levelAt's closed forms must match this.
function envGen(a, b, shape, curve, n) {
  const out = [];
  let level = a;
  if (shape === 1) { const grow = (b - a) / n; for (let i = 0; i < n; i++) { out.push(level); level += grow; } }
  if (shape === 2) {
    const safe = (x, o) => (x === 0 ? (o < 0 ? -1e-4 : 1e-4) : x);
    level = safe(level, b);
    const grow = (safe(b, level) / level) ** (1 / n);
    for (let i = 0; i < n; i++) { out.push(level); level *= grow; }
  }
  if (shape === 3) {
    const w = Math.PI / n, a2 = (b + a) * 0.5, b1 = 2 * Math.cos(w);
    let y1 = (b - a) * 0.5, y2 = y1 * Math.sin(Math.PI * 0.5 - w);
    level = a2 - y1;
    for (let i = 0; i < n; i++) { out.push(level); const y0 = b1 * y1 - y2; level = a2 - y0; y2 = y1; y1 = y0; }
  }
  if (shape === 4) {
    const w = (Math.PI * 0.5) / n, b1 = 2 * Math.cos(w);
    let a2, y1, y2;
    if (b >= a) { a2 = a; y1 = 0; y2 = -Math.sin(w) * (b - a); } else { a2 = b; y1 = a - b; y2 = Math.cos(w) * (a - b); }
    level = a2 + y1;
    for (let i = 0; i < n; i++) { out.push(level); const y0 = b1 * y1 - y2; level = a2 + y0; y2 = y1; y1 = y0; }
  }
  if (shape === 5) {
    const a1 = (b - level) / (1 - Math.exp(curve)), a2 = level + a1, grow = Math.exp(curve / n);
    let b1 = a1;
    for (let i = 0; i < n; i++) { out.push(level); b1 *= grow; level = a2 - b1; }
  }
  if (shape === 6) {
    const r = (x) => Math.sign(x) * Math.sqrt(Math.abs(x));
    let y1 = r(level); const grow = (r(b) - y1) / n;
    for (let i = 0; i < n; i++) { out.push(level); y1 += grow; level = y1 * Math.abs(y1); }
  }
  if (shape === 7) {
    let y1 = Math.cbrt(level); const grow = (Math.cbrt(b) - y1) / n;
    for (let i = 0; i < n; i++) { out.push(level); y1 += grow; level = y1 * y1 * y1; }
  }
  return out;
}

test("levelAt matches EnvGen's per-sample output for every shape, rising and falling", () => {
  const n = 1000;
  for (const [shape, curve] of [[1, 0], [2, 0], [3, 0], [4, 0], [5, -4], [5, 3], [6, 0], [7, 0]]) {
    for (const [a, b] of [[0, 1], [1, 0], [0.2, 0.9], [1, 0.3], [-0.5, 0.5]]) {
      if (shape === 2 && a * b < 0) continue;   // exponential across 0: undefined in EnvGen too
      const played = envGen(a, b, shape, curve, n);
      for (const i of [0, 1, 250, 500, 750, 999]) {
        assert.ok(Math.abs(levelAt(a, b, shape, curve, i / n) - played[i]) < 1e-6, `shape ${shape} (curve ${curve}) ${a}→${b} at ${i}: ${levelAt(a, b, shape, curve, i / n)} vs ${played[i]}`);
      }
    }
  }
  assert.equal(levelAt(0.3, 0.8, 0, 0, 0), 0.8, "step: end level from the start of the stage");
  assert.equal(levelAt(0.3, 0.8, 8, 0, 0.9), 0.3, "hold: start level throughout");
});

test("bass_foundation: linear stages, and decay_level defaults to sustain_level", () => {
  const env = envelopeOf(def("bass_foundation"));
  assert.deepEqual(env.stages.map((s) => [s[1], s[2]]), [["attack", 1], ["decay", 1], ["sustain", 1], ["release", 1]]);
  const s = stagesOf(env, (n, d) => ({ attack: 0.5, decay: 0.25, sustain: 1, release: 2, sustain_level: 0.4 })[n] ?? d);
  assert.deepEqual(s.map((x) => [x.t0, x.t1, x.a, x.b, x.shape]), [[0, 0.5, 0, 1, 1], [0.5, 0.75, 1, 0.4, 1], [0.75, 1.75, 0.4, 0.4, 1], [1.75, 3.75, 0.4, 0, 1]]);
  const set = stagesOf(env, (n, d) => ({ decay: 0.25, decay_level: 0.7 })[n] ?? d);
  assert.equal(set[1].b, 0.7);
});

test("beep: stage shape comes from env_curve, which defaults to 1 (linear) in the synthdef", () => {
  const env = envelopeOf(def("beep"));
  assert.equal(env.controls.env_curve, 1);
  const s = stagesOf(env, untouched);
  assert.deepEqual(s.map((x) => [x.t0, x.t1, x.a, x.b, x.shape]), [[0, 0, 0, 1, 1], [0, 0, 1, 1, 1], [0, 0, 1, 1, 1], [0, 1, 1, 0, 1]]);
  assert.equal(stagesOf(env, (n, d) => (n === "env_curve" ? 2 : d))[3].shape, 2);
});

test("envelopeOf picks the EnvGen that uses the envelope opts and frees the synth", () => {
  // rhodey: five EnvGens free the synth, four of them scale decay; we want the one using the opts unchanged
  assert.deepEqual(envelopeOf(def("rhodey")).stages.map((s) => s[1]), ["attack", "decay", "sustain", "release"]);
  // kalimba: the ADSR from the opts, not the fixed pluck envelope (whose length uses Rand)
  assert.deepEqual(envelopeOf(def("kalimba")).stages.map((s) => s[1]), ["attack", "decay", "sustain", "release"]);
  // dull_bell frees the synth on silence (DetectSilence); the opts set its loudest partial's envelope
  assert.deepEqual(envelopeOf(def("dull_bell")).stages.map((s) => evaluate(s[1], (n) => ({ attack: 1, decay: 2, sustain: 3, release: 4 })[n])), [1, 2, 3, 4]);
  // piano passes env_curve as the curve value (shape 5), not as the shape
  assert.deepEqual(envelopeOf(def("piano")).stages.map((s) => [s[2], s[3]]), Array(4).fill([5, "env_curve"]));
  // sc808 drums: a fixed attack and a decay
  assert.deepEqual(envelopeOf(def("sc808_closed_hihat")).stages.map((s) => s[1]), [Math.fround(0.005), "decay"]);
});

test("envelopeOf returns null when no documented opt sets the envelope's times", () => {
  // sc808_clap has a decay control in its synthdef, but it isn't a documented opt: it sets the click's envelope
  const opts = (key) => new Set(synths.find((p) => p.key === key).opts.map((o) => o.name));
  assert.equal(envelopeOf(def("sc808_clap"), opts("sc808_clap")), null);
  assert.ok(envelopeOf(def("sc808_snare"), opts("sc808_snare")));
});

test("envelopeOf finds an envelope for every built-in synth with envelope opts", () => {
  const missing = synths.filter((p) => p.opts.some((o) => /^(attack|decay|sustain|release)$/.test(o.name)))
    .filter((p) => fs.existsSync(path.join(COMPILED, `sonic-pi-${p.key}.scsyndef`)))
    .filter((p) => !envelopeOf(def(p.key), new Set(p.opts.map((o) => o.name)))).map((p) => p.key);
  assert.deepEqual(missing, []);
});

test("parseSynthdefControls returns control names and defaults in file order", () => {
  const { name, controls } = parseSynthdefControls(new Uint8Array(fs.readFileSync(path.join(COMPILED, "sonic-pi-beep.scsyndef"))));
  assert.equal(name, "sonic-pi-beep");
  assert.deepEqual(controls.slice(0, 3), [{ name: "note", default: 52 }, { name: "note_slide", default: 0 }, { name: "note_slide_shape", default: 1 }]);
  assert.deepEqual(controls.find((c) => c.name === "release"), { name: "release", default: 1 });
});

test("parseSynthdef reads every compiled synthdef, including version 3 files (fx_flanger), which put each def's size before it", () => {
  const files = fs.readdirSync(COMPILED).filter((f) => f.endsWith(".scsyndef"));
  const versions = new Set();
  for (const f of files) {
    const bytes = new Uint8Array(fs.readFileSync(path.join(COMPILED, f)));
    versions.add(new DataView(bytes.buffer, bytes.byteOffset).getInt32(4));
    assert.equal(parseSynthdef(bytes).name, f.replace(/\.scsyndef$/, ""), f);
  }
  assert.ok(files.length > 100, `${files.length} files`);
  assert.ok(versions.has(2) && versions.has(3), `versions ${[...versions]}`);
  const flanger = parseSynthdefControls(new Uint8Array(fs.readFileSync(path.join(COMPILED, "sonic-pi-fx_flanger.scsyndef"))));
  assert.deepEqual(flanger.controls.find((c) => c.name === "mix"), { name: "mix", default: 1 });
});
