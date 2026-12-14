// SPDX-License-Identifier: AGPL-3.0-or-later
// The documented synth and FX opts (synthinfo.rb, through web/data/reference) against the compiled synthdefs. Sonic Pi
// sends a documented default only for a time opt, scaled to the tempo, when the result differs from that default
// (lang.rb __scale_time_args!): at a tempo other than 60 bpm, and always when the default names another opt (tb303's
// cutoff_attack defaults to :attack). Any other opt left out of a call plays at the synthdef's default, so when the two
// defaults differ, the help, the docs and the card dials show a value that doesn't play.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { parseSynthdefControls } from "../../web/runtime.js";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const COMPILED = path.resolve(HERE, "../../../../etc/synthdefs/compiled");
const read = (f) => JSON.parse(fs.readFileSync(path.resolve(HERE, "../../web/data/reference", f), "utf8")).pages;

// synthdef names from the runtime's synth table: sine plays sonic-pi-beep, mod_beep plays sonic-pi-mod_sine
const table = fs.readFileSync(path.resolve(HERE, "../../runtime/data/synths.rb"), "utf8");
const [synthPart, fxPart] = table.split(/^FX = \{$/m);
const scsynthNames = (src) => new Map([...src.matchAll(/^  (\w+): \{\n    scsynth_name: "([^"]+)"/gm)].map((m) => [m[1], m[2]]));
const PAGES = [...read("synths.json").map((p) => [p, scsynthNames(synthPart).get(p.key)]),
  ...read("fx.json").map((p) => [p, scsynthNames(fxPart).get(p.key)])];

// each control's default by name. For a repeated name, take the first: scsynth's HashTable::Add keeps the first, so
// that's the control the name sets. fx_reverb has its FreeVerb mix (0.4) before the FX wrapper's mix (1).
function controlsOf(scsynthName) {
  const { controls } = parseSynthdefControls(new Uint8Array(fs.readFileSync(path.join(COMPILED, `${scsynthName}.scsyndef`))));
  const byName = new Map();
  for (const c of controls) if (!byName.has(c.name)) byName.set(c.name, c.default);
  return byName;
}

test("every documented synth and FX opt is a control in its synthdef", () => {
  const missing = [];
  let opts = 0;
  for (const [page, name] of PAGES) {
    assert.ok(name, `${page.key} has no scsynth_name in runtime/data/synths.rb`);
    const controls = controlsOf(name);
    for (const o of page.opts) { opts++; if (!controls.has(o.name)) missing.push(`${page.key}.${o.name}`); }
  }
  assert.ok(PAGES.length > 100 && opts > 1000, `${PAGES.length} pages, ${opts} opts`);
  assert.deepEqual(missing, []);
});

test("every documented synth and FX default is the synthdef's default", () => {
  const differ = [];
  let compared = 0;
  for (const [page, name] of PAGES) {
    const controls = controlsOf(name);
    for (const o of page.opts) {
      if (typeof o.default !== "number" || !controls.has(o.name)) continue;
      compared++;
      const s = controls.get(o.name);
      if (Math.abs(s - o.default) > 1e-4 * Math.max(1, Math.abs(o.default))) differ.push(`${page.key}.${o.name}: docs ${o.default}, synthdef ${s}`);
    }
  }
  assert.ok(compared > 1000, `${compared} defaults compared`);
  assert.deepEqual(differ, []);
});

test("every opt documented as slidable has a _slide control in its synthdef", () => {
  const unslidable = [];
  for (const [page, name] of PAGES) {
    const controls = controlsOf(name);
    for (const o of page.opts) if (o.slidable && !controls.has(`${o.name}_slide`)) unslidable.push(`${page.key}.${o.name}`);
  }
  assert.deepEqual(unslidable, []);
});

test("every opt in the runtime's synth table is a control in its synthdef, slide opts included", () => {
  // the docs leave out the _slide opts, so only the runtime's table (runtime/data/synths.rb) shows a misspelt one
  const missing = [];
  let opts = 0;
  for (const part of [synthPart, fxPart]) {
    for (const [, key, name, defaults] of part.matchAll(/^  (\w+): \{\n    scsynth_name: "([^"]+)",\n    defaults: \{\n([\s\S]*?)\n    \}/gm)) {
      const controls = controlsOf(name);
      for (const [, opt] of defaults.matchAll(/^      (\w+):/gm)) { opts++; if (!controls.has(opt)) missing.push(`${key}.${opt}`); }
    }
  }
  assert.ok(opts > 3000, `${opts} opts`);
  assert.deepEqual(missing, []);
});
