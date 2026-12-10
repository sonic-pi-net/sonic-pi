// SPDX-License-Identifier: AGPL-3.0-or-later
// The element a written list gave, as a span of the code. The runtime says where the list was written, its line
// and column, and which element of how many it gave (runtime written.rb, scheduler.rb record_look); this finds
// that element's characters. Nothing here searches for the list: a list that was not written out is never sent.

// A list's elements as spans of the code, from where it opens: [..], ring(..), bools(..) or knit(..), which the page's text
// may still have as (ring ..). Null for anything else, or a list that does not close.
function elements(code, open) {
  let i = open, close = "]";
  if (code[open] === "[") i++;
  else {
    const word = /^(?:ring|bools|knit)\b[ \t]*\(?/.exec(code.slice(open, open + 24));
    if (!word) return null;
    i += word[0].length;
    close = ")";
  }
  const spans = [];
  let depth = 0, from = -1, last = -1;
  const cut = () => { if (from >= 0) spans.push([from, last + 1]); from = -1; };
  for (; i < code.length; i++) {
    const c = code[i];
    if (c === "\"" || c === "'") {   // a string, whole
      const start = i;
      for (i++; i < code.length && code[i] !== c; i++) if (code[i] === "\\") i++;
      if (from < 0) from = start;
      last = i;
    } else if (c === "#") { while (i + 1 < code.length && code[i + 1] !== "\n") i++; }   // a comment, to its line's end
    else if (depth === 0 && c === close) { cut(); return spans; }
    else if (depth === 0 && c === ",") cut();
    else {
      if (c === "[" || c === "(" || c === "{") depth++;
      else if (c === "]" || c === ")" || c === "}") depth--;
      if (c.trim()) { if (from < 0) from = i; last = i; }
    }
  }
  return null;
}

const utf8 = new TextEncoder();
// a column counted in bytes, as the runtime counts, as one counted in the text's characters
function column(text, bytes) {
  if (bytes <= 0) return 0;
  let at = 0, seen = 0;
  for (const ch of text) {
    if (seen >= bytes) break;
    seen += utf8.encode(ch).length;
    at += ch.length;
  }
  return at;
}

/**
 * The span of element `index` of the list written at `line` (from 1) and byte column `col` (from 0) of `code`:
 * { from, to, list } (list: where the list opens, its identity), or null when what is written there is not a
 * list of `size` elements (the code has changed since it ran).
 */
export function lookSpan(code, line, col, index, size) {
  let from = 0;
  for (let n = 1; n < line; n++) { from = code.indexOf("\n", from) + 1; if (from === 0) return null; }
  const end = code.indexOf("\n", from), open = from + column(code.slice(from, end < 0 ? code.length : end), col);
  const spans = elements(code, open);
  if (!spans || spans.length !== size || !spans[index]) return null;
  return { from: spans[index][0], to: spans[index][1], list: open };
}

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
