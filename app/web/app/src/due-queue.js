// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Runs callbacks after given delays using one pending timer, however many callbacks are queued. The code-line
// flashes use it (main.js flashLine, editor.js flashLine). One setTimeout per flash record leaves thousands of
// timers pending when a program plays fast, and WebKit re-times every pending timer each time the page gets a user
// gesture, which in the plugin includes every evaluateJavaScript call the plugin makes.

/**
 * @param now         returns the current time in ms
 * @param setTimer    setTimeout
 * @param clearTimer  clearTimeout
 * @param limit       the most callbacks kept; adding one more drops the oldest without running it
 */
export function createDueQueue({ now = () => performance.now(), setTimer = (fn, ms) => setTimeout(fn, ms),
                                 clearTimer = (timer) => clearTimeout(timer), limit = 4096 } = {}) {
  let queue = [];   // { at, run }, sorted by `at`
  let timer = null, timerAt = Infinity;
  const arm = () => {
    if (!queue.length) {
      if (timer != null) clearTimer(timer);
      timer = null;
      timerAt = Infinity;
      return;
    }
    if (timer != null && timerAt <= queue[0].at) return;   // the pending timer fires at or before queue[0].at
    if (timer != null) clearTimer(timer);
    timerAt = queue[0].at;
    timer = setTimer(drain, Math.max(0, timerAt - now()));
  };
  const drain = () => {
    timer = null;
    timerAt = Infinity;
    const t = now();
    let n = 0;
    while (n < queue.length && queue[n].at <= t) n++;
    const due = queue.slice(0, n);
    queue = queue.slice(n);
    arm();
    for (const d of due) d.run();
  };
  return {
    /** Runs `run` after `delay` ms. Callbacks with the same due time run in the order they were added. */
    after(delay, run) {
      const at = now() + Math.max(0, delay);
      let i = queue.length;
      while (i > 0 && queue[i - 1].at > at) i--;   // callers mostly add in time order, so this loop usually runs zero times
      queue.splice(i, 0, { at, run });
      if (queue.length > limit) queue.shift();
      arm();
    },
    /** How many callbacks are waiting. */
    get size() { return queue.length; },
  };
}
