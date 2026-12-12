// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Tracks which editor lines are lit by code-line flashes and calls apply() with the lines to light and the lines to
// put out (editor.js flashLine). A flash on a line that is already lit with the same options only extends how long
// the line stays lit, so overlapping flashes on a line are one long flash and cost one update to light the line and
// one to put it out. A flash with other options (the player changed a Flash setting) lights the line again with them.
// All the lines lit or put out in the same task go to apply() in one call, which the editor turns into one
// transaction.

/**
 * @param hold   how long a line stays lit after its latest flash, in ms, or a function that says it as each flash comes
 * @param now    returns the current time in ms
 * @param after  after(ms, fn) runs fn after ms (a due queue: due-queue.js)
 * @param soon   soon(fn) runs fn at the end of the current task (queueMicrotask)
 * @param apply  apply(adds, drops): adds are { line, id, ...options } to light, drops are { line, id } to put out
 */
export function createLitLines({ hold, now = () => performance.now(), after, soon = (fn) => queueMicrotask(fn), apply }) {
  const holdMs = typeof hold === "function" ? hold : () => hold;
  const lit = new Map();   // line -> { id, until, options: the options as JSON }
  const held = new Set();  // lines kept lit whatever their flashes' holds say (hold, release)
  let ids = 0;
  let adds = [], drops = [], flushing = false;
  const flush = () => {
    flushing = false;
    const a = adds, d = drops;
    adds = [];
    drops = [];
    if (a.length || d.length) apply(a, d);
  };
  const batch = () => { if (!flushing) { flushing = true; soon(flush); } };
  // Runs `hold` ms after flash() lit the line. If a later flash() extended entry.until, waits for the remaining time.
  const check = (line, id) => {
    const entry = lit.get(line);
    if (!entry || entry.id !== id) return;   // clear() removed the line, or flash() lit it again after that
    if (held.has(line)) return;              // kept lit: release() looks again
    const left = entry.until - now();
    if (left > 0) return after(left, () => check(line, id));
    lit.delete(line);
    drops.push({ line, id });
    batch();
  };
  return {
    /** Lights `line`, or extends its hold if it is already lit with the same `options`. apply() receives `options`
     *  (the editor's wash and dot) with the line when it lights it. A line lit with other options is lit again under
     *  a new id, which replaces the earlier one: check() for the earlier id then does nothing. */
    flash(line, options = {}) {
      const entry = lit.get(line), same = JSON.stringify(options);
      const ms = holdMs();
      if (entry && entry.options === same) {
        entry.until = now() + ms;
        return;
      }
      const id = ++ids;
      lit.set(line, { id, until: now() + ms, options: same });
      adds.push({ line, id, ...options });
      batch();
      after(ms, () => check(line, id));
    },
    /** Keeps `line` lit until release(line), lighting it if it is not lit (or is lit with other options): what made
     *  it sound is still going (editor.js setHeld). A flash on it meanwhile changes nothing here. */
    hold(line, options = {}) {
      held.add(line);
      const entry = lit.get(line), same = JSON.stringify(options);
      if (entry && entry.options === same) return;
      const id = ++ids;
      lit.set(line, { id, until: now(), options: same });
      adds.push({ line, id, ...options });
      batch();
    },
    /** A held line is no longer kept: it goes out one hold from now (the time its fade out takes), or from its latest
     *  flash if that is later. */
    release(line) {
      if (!held.delete(line)) return;
      const entry = lit.get(line);
      if (!entry) return;
      const ms = holdMs();
      entry.until = Math.max(entry.until, now() + ms);
      const { id } = entry;
      after(ms, () => check(line, id));
    },
    /** Empties the map of lit lines without calling apply(). editor.js calls it on a document change, when flashField
     *  has already removed its lit lines. */
    clear() { lit.clear(); held.clear(); },
    /** How many lines are lit. */
    get size() { return lit.size; },
  };
}
