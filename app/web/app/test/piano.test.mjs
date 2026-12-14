// SPDX-License-Identifier: AGPL-3.0-or-later
// fitKeys (ui/piano.js): octave count and key width for mouse and touch keyboards.
import { test } from "node:test";
import assert from "node:assert/strict";
import { fitKeys } from "../src/ui/piano.js";

const fills = ({ octaves, keyWidth }, room) => assert.ok(Math.abs(keyWidth * (octaves * 7 + 1) - room) < 1e-9, `${octaves} octaves of ${keyWidth} px fill ${room} px`);

test("mouse keyboard: at least two octaves, as many as fit", () => {
  assert.equal(fitKeys(316, false).octaves, 2);   // iPhone 15 width: 21 px keys
  assert.equal(fitKeys(600, false).octaves, 3);
  assert.equal(fitKeys(1200, false).octaves, 4);
  fills(fitKeys(316, false), 316);
  fills(fitKeys(600, false), 600);
});

test("touch keyboard: at least one octave, keys at least 39 px wide", () => {
  const phone = fitKeys(316, true);   // iPhone 15 width
  assert.equal(phone.octaves, 1);
  assert.ok(phone.keyWidth >= 39, `${phone.keyWidth} px`);
  fills(phone, 316);
  assert.equal(fitKeys(280, true).octaves, 1);   // smaller phone: still one octave, narrower keys
  fills(fitKeys(280, true), 280);
  const wide = fitKeys(600, true);   // phone in landscape
  assert.equal(wide.octaves, 2);
  assert.ok(wide.keyWidth >= 39, `${wide.keyWidth} px`);
  fills(wide, 600);
});

test("fitKeys uses mouse sizes when matchMedia is missing", () => {
  assert.deepEqual(fitKeys(316), fitKeys(316, false));   // node has no matchMedia
});
