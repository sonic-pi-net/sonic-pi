// SPDX-License-Identifier: AGPL-3.0-or-later
// keySize and fitKeys on a touch phone (ui/piano.js). matchMedia is stubbed to match before piano.js is imported.
import { test } from "node:test";
import assert from "node:assert/strict";

globalThis.matchMedia = () => ({ matches: true });
const { fitKeys, keySize } = await import("../src/ui/piano.js");

test("on a phone, fitKeys gives one octave until keySize.set(true)", () => {
  assert.equal(keySize.range, false);
  assert.equal(fitKeys(316).octaves, 1);
  keySize.set(true);
  assert.equal(keySize.range, true);
  assert.deepEqual(fitKeys(316), fitKeys(316, false));   // same as the mouse sizes: two octaves
  keySize.set(false);
  assert.equal(fitKeys(316).octaves, 1);
});

test("keySize.set() calls every registered redraw, only when the value changes", () => {
  const drawn = [];
  const a = {}, b = {};
  keySize.follow(a, () => drawn.push("a"));
  keySize.follow(b, () => drawn.push("b"));
  keySize.set(false);   // no change
  assert.deepEqual(drawn, []);
  keySize.set(true);
  assert.deepEqual(drawn, ["a", "b"]);
  keySize.set(false);
  assert.deepEqual(drawn, ["a", "b", "a", "b"]);
});
