// SPDX-License-Identifier: AGPL-3.0-or-later
// Ruby block structure, for the editor's Enter and Align: how deep each line sits in its blocks.

const stripLine = (text) => text
  .replace(/"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'/g, '""')
  .replace(/#.*$/, "")
  .trim();

const OPENS_AT_START = /^(if|unless|while|until|case|def|begin|class|module|for)\b/;
// The word do, as a regexp's source. Ruby ends a number at `do`, so `mix: 0.24do` opens a block though no word boundary
// sits between the two: the number is looked back over, so a match starts at the do itself.
const NUMBER = /\b\d[\d_]*(?:\.\d[\d_]*)?(?:e[+-]?\d+)?/.source;
export const DO = String.raw`(?:\b|(?<=${NUMBER}))do\b`;
const OPENS_AT_END = new RegExp(String.raw`(${DO}\s*(\|[^|]*\|)?|\{\s*(\|[^|]*\|)?|=\s*(if|unless|case|begin)\b.*)$`);
const DEDENTS = /^(end\b|\}|else\b|elsif\b|when\b|in\b|rescue\b|ensure\b)/;
const CLOSES = /^(end\b|\})/;

function opens(s) {
  if (/^def\b.*\)\s*=\s*\S/.test(s) || /^def\s+\w+[?!]?\s*=\s*\S/.test(s)) return false; // endless def
  const open = OPENS_AT_START.test(s) || OPENS_AT_END.test(s);
  return open && !/\bend\s*$/.test(s.replace(/^end\b/, ""));
}

/** Block depth after each line; `indents[i]` is line i's own indent level. */
export function blockIndents(lines) {
  const indents = [];
  let depth = 0;
  for (const raw of lines) {
    const s = stripLine(raw);
    indents.push(Math.max(0, DEDENTS.test(s) ? depth - 1 : depth));
    if (CLOSES.test(s)) depth = Math.max(0, depth - 1);
    if (opens(s)) depth++;
  }
  return { indents, depth };
}

/** Whether a line starts by leaving a block (end, else, …): it sits one level out from the depth before it. */
export const dedents = (text) => DEDENTS.test(stripLine(text));
