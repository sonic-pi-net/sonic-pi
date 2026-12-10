// SPDX-License-Identifier: AGPL-3.0-or-later
// The element a written list gave, as a span of the code. The runtime says where the list is written and where the
// element is, as the compiler's parser has them (runtime written.rb, scheduler.rb record_look): lines from 1 and
// columns in bytes from 0. This turns those into places in the page's text, and reads nothing of the code itself.

const utf8 = new TextEncoder();
// where in `code` a line (from 1) and a byte column (from 0) is, or -1 when the code has no such place
function place(code, line, col) {
  let from = 0;
  for (let n = 1; n < line; n++) { from = code.indexOf("\n", from) + 1; if (from === 0) return -1; }
  const end = code.indexOf("\n", from), stop = end < 0 ? code.length : end;
  let at = from, seen = 0;
  while (seen < col && at < stop) {
    const ch = String.fromCodePoint(code.codePointAt(at));
    seen += utf8.encode(ch).length;
    at += ch.length;
  }
  return seen === col ? at : -1;
}

/**
 * The span of a look in `code`: { from, to, list } (list: where its list opens, the list's identity), or null when
 * the code has no such places (it has changed since it ran). `look`: a look record's line and col (its list's
 * place) and its from and to ([line, col] each: the element's).
 */
export function lookSpan(code, look) {
  const list = place(code, look.line, look.col), from = place(code, look.from[0], look.from[1]), to = place(code, look.to[0], look.to[1]);
  return list < 0 || from < 0 || to <= from ? null : { from, to, list };
}

/**
 * A look as the code alone has it, for a run that had `ahead` bytes in front of its first line (main.js runPrefix):
 * the columns on line 1 without them.
 */
export function lookWithout(look, ahead) {
  const at = ([line, col]) => [line, line === 1 ? col - ahead : col];
  return { ...look, col: at([look.line, look.col])[1], from: at(look.from), to: at(look.to) };
}

/**
 * Which light a look is: one for each thread reading a list, so two loops stepping through one list each keep
 * their own place lit. `list`: where the list opens in the page's text now; `look`: the record, whose thread goes
 * by its name where it has one (a live loop's, the same from run to run) and by its id otherwise.
 */
export const lookLight = (list, look) => `${list} ${look.name != null ? `n${look.name}` : `t${look.thread}`}`;

/**
 * How long a list's light lasts once it is read at `now` (ms), from its read before (`last`, or undefined for a
 * first): a step and a half of the pace it is being read at, so a list read steadily stays lit from one element to
 * the next and one no longer read goes out; LOOK_FIRST_MS for a first read, whose pace is not known yet.
 * Returns the read: { at, hold }.
 */
export const LOOK_FIRST_MS = 2000;
export function lookHold(last, now) {
  return { at: now, hold: last ? Math.max(100, (now - last.at) * 1.5) : LOOK_FIRST_MS };
}
