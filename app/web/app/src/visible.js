// SPDX-License-Identifier: AGPL-3.0-or-later
// How much of the page shows. On an iPad or a phone the system's keyboard covers the page without resizing it: Safari's
// layout viewport stays put and only the visual viewport shrinks. And Safari can go on counting a keyboard that has gone,
// through a reload too, so the app stopped a keyboard's height short of the screen's foot (an iPhone, 16 December 2026).
// So a keyboard is believed only while the focus is in something it comes up for: with none, the whole page shows.
import { deepActive } from "./shadow.js";

const KEYBOARD = 120;   // px: covered by more than this it is a keyboard, not the browser's own bars

// Text is typed in it with the system's keyboard, not the app's own (inputmode="none", keyboard.js)
const UNTYPED = ["button", "checkbox", "color", "file", "image", "radio", "range", "reset", "submit"].map((t) => `[type="${t}"]`).join(", ");
const takesKeyboard = (el) => !!el && el.inputMode !== "none" && (el.isContentEditable || el.matches(`textarea, input:not(${UNTYPED})`));

/** What shows of the page: { top, height }, and whether the system's keyboard is over the rest. `typing`: whether it may be up. */
export function visiblePage(typing = takesKeyboard(deepActive())) {
  const vv = window.visualViewport, whole = { top: 0, height: window.innerHeight, keyboard: false };
  if (!vv) return whole;
  const keyboard = window.innerHeight - vv.height > KEYBOARD;
  return keyboard && !typing ? whole : { top: vv.offsetTop, height: vv.height, keyboard };
}
