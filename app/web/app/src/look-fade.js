// The light on a list's element (the editor's, editor.js lookLayer; a card's, ui/card.js look) comes up over a moment
// and, when its list moves on, fades out over the List element trail: never snapped on or off, which on a list read
// several times a second strobed (Sam, 12 Dec 2026). Each is one animation of a patch's opacity and nothing else,
// which the browser runs on its compositor: no style, layout or paint while it fades. Each is started from the moment
// it happened (performance.now(), the document's timeline), so a patch made or drawn again later carries on from
// where it should be.

export const LOOK_TRAIL = { least: 0, most: 1000, step: 20, ms: 260 };   // List element trail: its range and default, in ms. 0: no trail, the light switches
export const LOOK_IN_MS = 90;   // a light comes up at an even rate, so how lit it is when its list moves on is plain to work out (lookLevel)

/** How lit a patch lit at `litAt` has come to be by `now`, 0 to 1. */
export const lookLevel = (litAt, now) => Math.min(1, Math.max(0, (now - litAt) / LOOK_IN_MS));

/** A patch coming up from `at`, then lit. With `hold` (ms), lit only that long and then out over `trail` by itself:
 *  for a patch nothing will come back to put out (a card's, whose list may be read no more). */
export function lookFadeIn(el, at, hold = null, trail = 0) {
  const fade = hold == null ? el.animate([{ opacity: 0 }, { opacity: 1 }], { duration: LOOK_IN_MS, easing: "linear", fill: "forwards" })
    : el.animate([{ opacity: 0 }, { opacity: 1, offset: Math.min(1, LOOK_IN_MS / (Math.max(hold, LOOK_IN_MS) + trail)) }, { opacity: 1, offset: Math.max(hold, LOOK_IN_MS) / (Math.max(hold, LOOK_IN_MS) + trail) }, { opacity: 0 }], { duration: Math.max(hold, LOOK_IN_MS) + trail, easing: "linear" });
  fade.startTime = at;
  return fade;
}

/** A patch left at `at`: it fades from `level` (as lit as it had come to be: lookLevel) to nothing at the trail's
 *  rate, so one left half lit (a list read faster than a light comes up) does not jump to full first. */
export function lookFadeOut(el, level, at, trail) {
  const fade = el.animate([{ opacity: level }, { opacity: 0 }], { duration: trail * level, easing: "linear", fill: "backwards" });
  fade.startTime = at;
  return fade;
}

/** A list element's patch, unseen until lit (style.css .sp-look). */
export function newLookPatch() {
  const el = document.createElement("div");
  el.className = "sp-look";
  el.setAttribute("aria-hidden", "true");
  return el;
}
/** The patch's letters, the element's own, shown when it is inverted, and the colour they are written in (--look-ink),
 *  inverted its ground. Each written only as it changes. */
export function fillLookPatch(el, text, ink) {
  if (el.textContent !== text) el.textContent = text;
  if (el.sp_ink !== ink) el.style.setProperty("--look-ink", (el.sp_ink = ink));
  return el;
}
// How far the patch reaches past its element's letters, as a fraction of their line's height, so its outline (inside
// the patch, style.css .sp-look) stands clear of them. Sideways it reaches into the space between them and the
// characters either side, the font's own and the code's letter-spacing (style.css --code-tracking), rounded down to a
// device pixel: 2.5px at 18px on a 2x screen, 2px on a 1x one. Up and down there is far more room (the editor's lines
// are twice the font's height apart), rounded to a device pixel.
const ROOM_X = 0.115, ROOM_Y = 0.18;
const devicePx = (v, round) => { const d = globalThis.devicePixelRatio || 1; return round(v * d) / d; };
/** The patch over its element: `box`, in px, in the patch's parent's frame, the element's letters and their line's
 *  height, and `track`, the code's letter-spacing (style.css --code-tracking), which a browser leaves after each letter,
 *  the last one's inside the box. The patch is round the letters alone, wider and taller by ROOM_X and ROOM_Y on each
 *  side and padded by as much, its own letters (shown when it is inverted) spaced as the code's, so they sit on the
 *  element's. */
export function placeLookPatch(el, box) {
  const track = box.track ?? 0, x = devicePx(box.height * ROOM_X, Math.floor), y = devicePx(box.height * ROOM_Y, Math.round);
  Object.assign(el.style, { left: `${box.left - x}px`, top: `${box.top - y}px`, width: `${box.width - track + 2 * x}px`, height: `${box.height + 2 * y}px`, padding: `${y}px ${x}px`, lineHeight: `${box.height}px`, letterSpacing: `${track}px` });
  return el;
}
