// SPDX-License-Identifier: AGPL-3.0-or-later
// Where the rows after the first start when a line of code is wrapped (ui/card.js, ui/card.css): the column they
// hang from. A call's arguments start under its first argument, as they are written when carried over lines:
//
//     sample :loop_amen, onset: 2,
//            rate: 0.5
//
// A list's elements start under its first element, and a comment's words under its first word. Any other line hangs
// two columns in from where it starts.

const HANG = 2;
// a call at the start of a line, up to where its first argument starts: an assignment before it or not
// (s = synth, note, velocity = sync), the call's name, then a space or its bracket (spread(, and (ring too)
const TARGET = String.raw`[A-Za-z_@$][\w.\[\]]*`;
const ASSIGNED = String.raw`(?:${TARGET}(?:\s*,\s*${TARGET})*\s*(?:[-+*\/|&]|\|\||&&|<<)?=\s+)?`;
const CALL = new RegExp(String.raw`^${ASSIGNED}\(*[A-Za-z_][\w.]*[?!]?(?: +|\()`);
// a list or a bracketed sum at the start of a line, up to its first element: kick = [1, 0, 0, 0,
const OPENED = new RegExp(String.raw`^${ASSIGNED}[(\[{]+`);
// what follows a name and is no argument: nothing, an operator, a block's opening, a condition, a comment
const NO_ARGUMENT = /^(?:$|[-+*\/%<>=&|?:^,][ =]|[<>=!&|*.]{2}|[{|#]|(?:do|if|unless|while|until|and|or|then|rescue)\b)/;

/** The column a wrapped line's later rows start at. `tab` is the columns a tab stop is apart. */
export function hangColumn(text, tab = 4) {
  const code = text.trimStart();
  let indent = 0;
  for (const c of text.slice(0, text.length - code.length)) indent = c === "\t" ? indent + tab - (indent % tab) : indent + 1;
  const comment = /^#+ */.exec(code);
  if (comment) return indent + comment[0].length;
  const call = CALL.exec(code);
  if (call && !NO_ARGUMENT.test(code.slice(call[0].length))) return indent + call[0].length;
  const opened = OPENED.exec(code);
  return indent + (opened && code.length > opened[0].length ? opened[0].length : HANG);
}

// An option's key where a name can start: a name, a colon, a space and a value (cutoff: 70)
const KEY = /[A-Za-z_]\w*:(?= \S)/y;
const NAME = /[A-Za-z_]\w*/y;
// what ends a line's last option where no comma does: a block's opening or a condition after it
const AFTER_OPTIONS = /^ +(?:do|if|unless|while|until|and|or|then|rescue)\b/;

/**
 * The stretches of a line that a wrap keeps on one row where they fit: each option with its value (cutoff: 70,),
 * so no row ends at a key with its value on the next. An option inside another's value is a stretch too.
 * [from, to) pairs of the line's text, a stretch inside another before it.
 */
export function keepSpans(text) {
  const spans = [], open = [];   // open: the options being read, each { from, depth }
  const end = (to, depth) => {
    while (to > 0 && text[to - 1] === " ") to--;
    while (open.length && open.at(-1).depth >= depth) spans.push([open.pop().from, to]);
  };
  let depth = 0, quote = null, i = 0;
  for (; i < text.length; i++) {
    const c = text[i];
    if (quote) { if (c === "\\") i++; else if (c === quote) quote = null; continue; }
    if (c === '"' || c === "'") { quote = c; continue; }
    if (c === "#") break;   // a comment: the options end before it
    if (c === "(" || c === "[" || c === "{") { depth++; continue; }
    if (c === ")" || c === "]" || c === "}") { end(i, depth); depth = Math.max(0, depth - 1); continue; }   // an option inside the brackets ends before they close
    if (c === ",") { end(i + 1, depth); continue; }   // an option takes its comma with it
    if (c === " " && depth === 0 && open.length && AFTER_OPTIONS.test(text.slice(i))) { end(i, 0); continue; }
    if (/[A-Za-z_]/.test(c) && !/[\w:.@$?!]/.test(text[i - 1] ?? "")) {
      KEY.lastIndex = NAME.lastIndex = i;
      const key = KEY.exec(text);
      if (key) open.push({ from: i, depth });
      i += (key ?? NAME.exec(text))[0].length - 1;
    }
  }
  end(i, 0);
  return spans;
}
