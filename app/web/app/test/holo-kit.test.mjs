// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The home page's hologram: what vendor/holospot has in its own form is still what it was made from, and the licence
// page names the three.js that is bundled.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { transformSync } from "esbuild";
import { RectAreaLightTexturesLib } from "three/addons/lights/RectAreaLightTexturesLib.js";
import { scopeFrameOf } from "../src/card-scope.js";

const read = (f) => fs.readFileSync(new URL(f, import.meta.url), "utf8");

test("the packed lighting tables are three.js's, number for number", async () => {
  const { code } = transformSync(read("../../vendor/holospot/engine/scene/ltcTables.ts"), { loader: "ts", format: "esm" });
  const { ltcTables } = await import(`data:text/javascript;base64,${Buffer.from(code).toString("base64")}`);
  const { LTC_HALF_1, LTC_HALF_2 } = RectAreaLightTexturesLib.init(), [a, b] = ltcTables();
  assert.equal(a.length, 64 * 64 * 4);
  assert.deepEqual(a, LTC_HALF_1.image.data);
  assert.deepEqual(b, LTC_HALF_2.image.data);
});

test("the licence page's three.js is the one installed", () => {
  const listed = JSON.parse(read("../../../licence-page/components.json")).find((c) => c.name === "three.js");
  assert.equal(listed.version, JSON.parse(read("../../node_modules/three/package.json")).version);
});

test("the card's scope: nothing before a sound is hit, its sound after, and the same each time", () => {
  const peak = (hits, now) => scopeFrameOf(hits, now).interleaved.reduce((m, v) => Math.max(m, Math.abs(v)), 0);
  const kick = [{ voice: "kick", at: 1000 }], hat = [{ voice: "hat", at: 1000 }];
  assert.equal(peak(kick, 1000), 0);
  assert.ok(peak(kick, 1030) > 0.5, "the kick is heard");
  assert.ok(peak(kick, 1030) > peak(kick, 1400) * 5, "and dies away");
  assert.ok(peak(hat, 1010) > 0.02 && peak(hat, 1010) < peak(kick, 1030), "the hi-hat is quieter");
  assert.deepEqual(scopeFrameOf(hat, 1010), scopeFrameOf(hat, 1010));
});
