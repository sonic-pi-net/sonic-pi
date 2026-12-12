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
/** The patch over its element: `box`, in px, in the patch's parent's frame; its letters' line as tall. */
export function placeLookPatch(el, box) {
  Object.assign(el.style, { left: `${box.left}px`, top: `${box.top}px`, width: `${box.width}px`, height: `${box.height}px`, lineHeight: `${box.height}px` });
  return el;
}
