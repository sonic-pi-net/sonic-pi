// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// A run's flashes, as every renderer of them draws them (editor.js flashField, ui/card.js flash), and as native's do
// (app/gui/utils/lineflashes.h, flash_style.h): the runtime says which lines (its flash records, main.js onRecord),
// each lit behind its code, held FLASH_HOLD_MS after its latest flash, then gone. Any number lit at once. The
// editor's and the cards' fade instead, over Flash fade (flash-fade.js, ui/card.js), with Reduce animations off.

export const FLASH_HOLD_MS = 150;
export const FLASH_FADE = { least: 100, most: 2000, step: 50, ms: 1000 };   // Flash fade: its range and default, in ms (the default two beats at 120 bpm: Sam, 13 Dec 2026)
export const FLASH_BRIGHTNESS = 35;   // Flash Brightness's default, a percent: how strongly the wash lies (theme.js)
/** The fade's curve, as CSS eases it: from full to nothing as (1 + cos πt) / 2, to within a hundredth (CSS's sine ease
 *  in and out). It leaves its top slowly, so a loop that goes round faster than the fade glows with a small dip at each
 *  sound rather than flickering, and a slow one pulses from full to nothing (at the default 1000 ms, at 120 bpm: a dip of
 *  4% between sixteenths, 15% between eighths, half between beats, and out as the next sound comes every other beat). */
export const FLASH_EASING = "cubic-bezier(0.37, 0, 0.63, 1)";

/** Where a line's code is in its text, [from, to]: its indent and any space after it left out. Null for none. */
export function codeSpan(text) {
  const from = text.search(/\S/);
  return from < 0 ? null : [from, text.trimEnd().length];
}
