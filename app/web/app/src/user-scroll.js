// SPDX-License-Identifier: AGPL-3.0-or-later
// For a pane that follows its newest line (main.js: the log and cue panes; logs.js: the Logs pane and the Debug
// pane's OSC logs): whether a scroll event comes from the player scrolling or from the browser.
//
// Such a pane lets go of its end only when the player scrolls it back: a wheel, a touch, a key that scrolls, or a
// press in it (the scrollbar dragged). The browser moves a box's scroll position too, and fires the same scroll
// event: Chromium's scroll anchoring as lines are redrawn, a box made shorter by the panes around it, and a hidden
// box shown again (WebKit puts the scroll position back short of the end, by the height of a horizontal scrollbar).
// A pane that took one of those for the player reading back would stay where it was while lines went on arriving
// below it. A scroll event carries no mark of its cause, so the panes go by time: a scroll event within
// USER_SCROLL_MS of one of the player's inputs in the box is the player's.
const USER_SCROLL_MS = 1000;

/**
 * Watches `box` for the inputs the player scrolls it with.
 * @param {HTMLElement} box the scrolling element
 * @returns {() => boolean} whether a wheel, a touch move, a press or a scrolling key came in `box` within the last
 *   USER_SCROLL_MS
 */
export function userScrolling(box) {
  let at = -Infinity;
  const input = () => { at = performance.now(); };
  for (const ev of ["wheel", "touchmove", "pointerdown"]) box.addEventListener(ev, input, { passive: true });
  box.addEventListener("keydown", (e) => { if (/^(Arrow(Up|Down)|Page(Up|Down)|Home|End| )$/.test(e.key)) input(); });
  return () => performance.now() - at < USER_SCROLL_MS;
}
