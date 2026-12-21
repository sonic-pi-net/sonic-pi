// SPDX-License-Identifier: AGPL-3.0-or-later
/**
 * What the Game controllers section of Preferences shows.
 *
 * On the web the page's engine reads the browser's Gamepad API, and the page keeps what native's preferences keep:
 * incoming cues on or off, and each controller on or off (main.js). In a plugin the controllers are read by the
 * plugin itself, in its host's process, always, and the page's engine is a copy that reads none: so there the
 * section says they are on and names the ones there are, and offers no switch, since nothing on the page turns them
 * off. Version 1.1.0 showed a plugin the web's section, which said "the engine has no gamepad support" beside a
 * switch that did nothing.
 */
import { tr } from "./i18n.js";

export const DEVICES_CUE = "/gamepad/devices";   // the runtime's cue as a controller comes or goes: its names (gamepad_cues.rb)

/**
 * The controllers a "/gamepad/devices" cue names, in its order. The value comes as the list itself or, in a
 * record for the Cues log, as its text (`["xbox_controller", "xbox_controller_2"]`).
 */
export function padsFromCue(val) {
  if (typeof val === "string") {
    const quoted = [...val.matchAll(/"((?:[^"\\]|\\.)*)"/g)].map((m) => m[1]);
    val = quoted.length ? quoted : val.replace(/^\s*\[|\]\s*$/g, "").split(",").map((name) => name.trim());
  }
  return (Array.isArray(val) ? val : val == null ? [] : [val]).map(String).filter((name) => name !== "");
}

/**
 * The section, as data for the page to draw.
 * @param inPlugin    the page is a plugin's
 * @param browserApi  navigator.getGamepads is there (the web's engine reads it)
 * @param cues        the player's setting: incoming cues on (web)
 * @param engine      the engine has started (web)
 * @param engineGamepad  the engine's gamepad front came up (web); engineError says why not
 * @param pads        web: [name, enabled] as the engine last said; plugin: the names the last devices cue gave,
 *                    or null when none has been heard yet
 * @returns {{ toggle: null | { on: boolean, disabled: boolean }, notes: string[], pads: Array<[string, boolean]>, padSwitches: boolean }}
 */
export function gamepadSection({ inPlugin = false, browserApi = false, cues = true, engine = false, engineGamepad = false, engineError = null, pads = null, describe = String } = {}) {
  if (inPlugin) {
    const names = pads ?? [];
    return {
      toggle: null,
      // none is said only once the runtime has said there are none: before its first word the page does not know
      notes: [tr("Game controllers are enabled: their buttons and sticks arrive as cues"), ...(pads && !names.length ? [tr("No controllers connected")] : [])],
      pads: names.map((name) => [name, true]),
      padSwitches: false,
    };
  }
  const section = { toggle: { on: cues && browserApi, disabled: !browserApi }, notes: [], pads: [], padSwitches: true };
  if (!browserApi) section.notes.push(tr("This browser has no gamepad support"));
  else if (!cues) {}
  else if (!engine) section.notes.push(tr("Controllers are listed once the engine has started: press Run"));
  else if (!engineGamepad) section.notes.push(tr("Game controllers are not available: %1", describe(engineError ?? tr("the engine has no gamepad support"))));
  else {
    section.pads = pads ?? [];
    if (!section.pads.length) section.notes.push(tr("No controllers yet: plug one in and press a button on it (the browser shows a controller only once it has been pressed)"));
  }
  return section;
}
