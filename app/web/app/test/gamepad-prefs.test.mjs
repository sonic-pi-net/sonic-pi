// SPDX-License-Identifier: AGPL-3.0-or-later
// What Preferences' Game controllers section shows on the web and in a plugin (gamepad-prefs.js).
import test from "node:test";
import assert from "node:assert/strict";
import { gamepadSection, padsFromCue, DEVICES_CUE } from "../src/gamepad-prefs.js";

const said = (section) => section.notes.join(" | ");

// Plugin 1.1.0 showed the web's section in a plugin: "Game controllers are not available: the engine has no gamepad
// support", beside a switch that did nothing, while the plugin read controllers natively all along. The page's
// engine in a plugin is a copy and has no gamepad front, which is every argument below.
test("in a plugin the section says controllers are on, names them, and offers no switch", () => {
  const none = gamepadSection({ inPlugin: true, browserApi: true, cues: true, engine: true, engineGamepad: false, pads: null });
  assert.equal(none.toggle, null, "nothing on the page turns a plugin's controllers off, so there is no switch");
  assert.equal(none.padSwitches, false);
  assert.doesNotMatch(said(none), /not available|no gamepad support/);
  assert.match(said(none), /enabled/);
  // before the runtime has said which controllers there are, the page does not claim there are none
  assert.doesNotMatch(said(none), /No controllers connected/);
  assert.deepEqual(none.pads, []);
  const empty = gamepadSection({ inPlugin: true, pads: [] });
  assert.match(said(empty), /No controllers connected/);

  const two = gamepadSection({ inPlugin: true, pads: ["xbox_controller", "dualsense_wireless_controller"] });
  assert.deepEqual(two.pads, [["xbox_controller", true], ["dualsense_wireless_controller", true]]);
  assert.doesNotMatch(said(two), /No controllers connected|not available/);
  assert.equal(two.toggle, null);
});

test("in a plugin the section is the same whatever the browser or the page's engine has", () => {
  const base = gamepadSection({ inPlugin: true, pads: ["xbox_controller"] });
  for (const browserApi of [false, true]) for (const cues of [false, true]) for (const engine of [false, true]) for (const engineGamepad of [false, true])
    assert.deepEqual(gamepadSection({ inPlugin: true, browserApi, cues, engine, engineGamepad, engineError: "no front", pads: ["xbox_controller"] }), base);
});

test("the devices cue names the controllers there are", () => {
  assert.equal(DEVICES_CUE, "/gamepad/devices");
  assert.deepEqual(padsFromCue(["xbox_controller", "xbox_controller_2"]), ["xbox_controller", "xbox_controller_2"]);
  assert.deepEqual(padsFromCue([]), []);
  assert.deepEqual(padsFromCue(null), []);
  assert.deepEqual(padsFromCue("xbox_controller"), ["xbox_controller"]);
  // as text, the way a record for the Cues log carries it
  assert.deepEqual(padsFromCue('["xbox_controller", "xbox_controller_2"]'), ["xbox_controller", "xbox_controller_2"]);
  assert.deepEqual(padsFromCue("[]"), []);
  assert.deepEqual(padsFromCue(""), []);
});

// The web's section, as it was: each state says what it said before.
test("on the web the section follows the browser, the setting and the engine", () => {
  const noApi = gamepadSection({ browserApi: false, cues: true });
  assert.deepEqual(noApi.toggle, { on: false, disabled: true });
  assert.equal(said(noApi), "This browser has no gamepad support");

  const off = gamepadSection({ browserApi: true, cues: false, engine: true, engineGamepad: true, pads: [["Pad", true]] });
  assert.deepEqual(off.toggle, { on: false, disabled: false });
  assert.equal(said(off), "");
  assert.deepEqual(off.pads, [], "with the cues off no controller is listed");

  const notStarted = gamepadSection({ browserApi: true, cues: true, engine: false });
  assert.equal(said(notStarted), "Controllers are listed once the engine has started: press Run");

  const noFront = gamepadSection({ browserApi: true, cues: true, engine: true, engineGamepad: false, engineError: "the wasm did not load", describe: (e) => `<${e}>` });
  assert.equal(said(noFront), "Game controllers are not available: <the wasm did not load>");
  const noFrontNoReason = gamepadSection({ browserApi: true, cues: true, engine: true, engineGamepad: false });
  assert.equal(said(noFrontNoReason), "Game controllers are not available: the engine has no gamepad support");

  const none = gamepadSection({ browserApi: true, cues: true, engine: true, engineGamepad: true, pads: [] });
  assert.match(said(none), /^No controllers yet: plug one in/);
  assert.equal(none.padSwitches, true);

  const some = gamepadSection({ browserApi: true, cues: true, engine: true, engineGamepad: true, pads: [["Xbox Controller", true], ["Other", false]] });
  assert.equal(said(some), "");
  assert.deepEqual(some.pads, [["Xbox Controller", true], ["Other", false]]);
  assert.deepEqual(some.toggle, { on: true, disabled: false });
});
