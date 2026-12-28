// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Keeps the screen on while there is sound to lose. A phone's screen going to sleep hides the page, and a hidden
// page's sound is suspended, so without this the music stops soon after the player last touched the screen.
//
// The browser's Screen Wake Lock does it. The browser lets go of the lock itself whenever the page is hidden, so it is
// asked for again as the page shows. It can refuse (iOS, in Low Power Mode): then the screen sleeps as it always did.

/**
 * Returns keep(on): whether the screen is to stay on, said as often as is handy.
 * `refused(e)` gets why, when the browser wouldn't.
 */
export function createScreenAwake({ wakeLock = globalThis.navigator?.wakeLock, doc = globalThis.document, refused = () => {} } = {}) {
  if (!wakeLock) return () => {};
  let wanted = false, lock = null, asking = false, declined = false;
  const letGo = () => { const held = lock; lock = null; held?.release().catch(() => {}); };
  const settle = async () => {
    if (!wanted) { letGo(); return; }
    if (lock || asking || declined || doc.hidden) return;
    asking = true;
    try {
      const got = await wakeLock.request("screen");
      if (!got.released) {
        lock = got;
        got.addEventListener("release", () => { if (lock === got) lock = null; });
      }
    } catch (e) {
      declined = true;
      refused(e);
    }
    asking = false;
    if (!wanted) letGo();
  };
  doc.addEventListener("visibilitychange", () => { if (!doc.hidden) { declined = false; settle(); } });
  return (on) => {
    if (on !== wanted) declined = false;
    wanted = on;
    settle();
  };
}
