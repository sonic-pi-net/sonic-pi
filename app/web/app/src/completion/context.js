// SPDX-License-Identifier: AGPL-3.0-or-later
// Where the caret is, in words: a port of native Sonic Pi's
// app/gui/utils/completion_context.cpp (v5 GUI), function for function, so
// the web editor reads a line the way the native one does. Pinned by
// app/test/completion-context.test.mjs, ported from native's gui-tests.

const isLetter = (c) => /\p{L}/u.test(c);
const isLetterOrNumber = (c) => /[\p{L}\p{N}]/u.test(c);

/** What the text before the caret is inside: a string, a comment, brackets. */
export function scanLineToCaret(line, caretCol) {
  const s = { inComment: false, inString: false, quote: null, openQuoteCol: -1, bracketDepth: 0 };
  let end = caretCol < 0 ? 0 : caretCol;
  if (end > line.length) end = line.length;
  for (let i = 0; i < end; ++i) {
    const c = line[i];
    if (s.inString) {
      if (c === "\\") { ++i; continue; }
      if (c === s.quote) { s.inString = false; s.quote = null; s.openQuoteCol = -1; }
      continue;
    }
    if (c === "#") { s.inComment = true; break; }
    if (c === '"' || c === "'") { s.inString = true; s.quote = c; s.openQuoteCol = i; continue; }
    if (c === "(" || c === "[" || c === "{") { ++s.bracketDepth; continue; }
    if (c === ")" || c === "]" || c === "}") { if (s.bracketDepth > 0) --s.bracketDepth; }
  }
  return s;
}

function isTokenSeparator(c) {
  return c === " " || c === "\t" || c === "\n" || c === "\r" || c === "," ||
         c === "(" || c === ")" || c === "{" || c === "}" ||
         c === "[" || c === "]" || c === '"' || c === "'" || c === "#";
}

/** The end of the token the caret is in: `lpf: 7|0` completes 70, not 7. */
export function tokenEndAtCaret(line, caretCol) {
  let end = caretCol < 0 ? 0 : caretCol;
  if (end > line.length) end = line.length;
  while (end < line.length && !isTokenSeparator(line[end])) ++end;
  return end;
}

/**
 * Whether a word taken with the caret inside one keeps the rest of it, the text from the caret to the token's end:
 * `sam|foo` and sample give samplefoo, as v4's editor did (Scintilla's default) and as editors do. Not when the word
 * taken already ends with that rest (`:ambi_ch|oir` and :ambi_choir: no oir twice), not for a value, a number or a
 * string, which replaces the one under the caret whole (`lpf: 7|0` completes 70), and not with nothing typed before
 * the caret, where the word taken is put in the place of the one there (`sample |:bd_haus`). `typed` is the word's
 * text before the caret, `rest` its text after it. Native's completion_context.cpp keepsRestOfWord is the same rule.
 */
export function keepsRestOfWord(typed, rest, chosen) {
  if (!typed || !rest || chosen.endsWith(rest)) return false;
  return !/^(?:["']|-?\d)/.test(chosen);
}

const MODIFIERS = new Set(["if", "unless", "while", "until", "and", "or", "then", "do"]);

/**
 * The call the caret is in, as tokens: the function and its arguments so far,
 * the last token being the partial under the caret.
 */
export function lineToContext(fullLine, caretCol) {
  let line = fullLine.slice(0, tokenEndAtCaret(fullLine, caretCol));
  // A trailing statement modifier or operator ends the call's argument list:
  // text after it is a fresh expression.
  {
    let depth = 0, cut = -1, quote = null;
    for (let i = 0; i < line.length; ++i) {
      const c = line[i];
      if (quote !== null) { if (c === quote) quote = null; continue; }
      if (c === '"' || c === "'") { quote = c; continue; }
      if (c === "(" || c === "[" || c === "{") { ++depth; continue; }
      if (c === ")" || c === "]" || c === "}") { if (depth > 0) --depth; continue; }
      if (depth !== 0) continue;
      if (c === ";") { cut = i + 1; continue; }
      if ((c === "&" && line[i + 1] === "&") || (c === "|" && line[i + 1] === "|")) { cut = i + 2; ++i; continue; }
      const startsWord = (isLetter(c) || c === "_") && (i === 0 || !(isLetterOrNumber(line[i - 1]) || line[i - 1] === "_"));
      if (!startsWord) continue;
      let j = i;
      while (j < line.length && (isLetterOrNumber(line[j]) || line[j] === "_")) ++j;
      if (MODIFIERS.has(line.slice(i, j))) cut = j;
      i = j - 1;
    }
    if (cut >= 0) {
      while (cut < line.length && line[cut] === " ") ++cut;
      line = line.slice(cut);
    }
  }
  // Nested calls resolve to the innermost: `play (scale ` completes scale's args.
  const open = [];
  for (let i = 0; i < line.length; ++i) {
    const c = line[i];
    if (c === "(" || c === "[" || c === "{") open.push(i);
    else if ((c === ")" || c === "]" || c === "}") && open.length) open.pop();
  }
  if (open.length) {
    const innermost = open[open.length - 1];
    let s = innermost;
    while (s > 0 && (isLetterOrNumber(line[s - 1]) || line[s - 1] === "_")) --s;
    const fn = line.slice(s, innermost);
    line = line.slice(innermost + 1);
    if (fn) line = fn + " " + line;
  }
  // Split on spaces, commas and brackets, except inside a string, which stays
  // one token. A run of separators yields one split.
  const out = [];
  let cur = "", quote = null, inSeparators = false;
  for (let i = 0; i < line.length; ++i) {
    const c = line[i];
    if (quote !== null) {
      cur += c;
      if (c === "\\" && i + 1 < line.length) { cur += line[++i]; continue; }
      if (c === quote) quote = null;
      continue;
    }
    if (c === " " || c === "," || c === "(" || c === ")" || c === "{" || c === "}") {
      if (!inSeparators) { out.push(cur); cur = ""; inSeparators = true; }
      continue;
    }
    inSeparators = false;
    if (c === '"' || c === "'") quote = c;
    cur += c;
  }
  out.push(cur);
  return out;
}

const wordsBeforePartial = (context) => context.slice(0, -1).filter((w) => w !== "");

/** What kind of value the caret's argument slot takes, from the arg-kinds table. */
export function resolveArgKind(context, table) {
  if (!context.length) return "None";
  const words = wordsBeforePartial(context);
  let argIndex = 0;
  for (let i = words.length - 1; i >= 0; --i) {
    if (words[i].endsWith(":")) return "None";
    const kinds = table[words[i]];
    if (kinds) return argIndex < kinds.length ? kinds[argIndex] : "None";
    ++argIndex;
  }
  return "None";
}

const isOptKey = (w) => w.length > 1 && w.endsWith(":") && !w.startsWith(":");

/** The function whose opts can go at the caret, once past its first argument: its name, or "" for none. */
export function resolveOptsFn(context, table) {
  if (!context.length) return "";
  const words = wordsBeforePartial(context);
  if (!words.length) return "";
  if (isOptKey(words[words.length - 1])) return "";
  for (let i = words.length - 1; i >= 0; --i) {
    if (table[words[i]]) return i < words.length - 1 ? words[i] : "";
  }
  return "";
}

/** The documented opts of the function the caret is in, once past its first argument. */
export const resolveFnOpts = (context, table) => table[resolveOptsFn(context, table)] ?? [];

/** True where another opt key goes: an opt has been given and its value too. */
export function atOptKeySlot(context) {
  let seen = false, last = "";
  for (let i = 0; i < context.length - 1; ++i) {
    if (!context[i]) continue;
    if (isOptKey(context[i])) seen = true;
    last = context[i];
  }
  return seen && !isOptKey(last);
}

/** The caret sits right after a closing bracket or quote: no completion. */
export function caretAfterClosedValue(line, caretCol) {
  let i = caretCol < 0 ? 0 : caretCol;
  if (i > line.length) i = line.length;
  if (i === 0) return false;
  const prev = line[i - 1];
  return prev === ")" || prev === "]" || prev === "}" || prev === '"' || prev === "'";
}

/**
 * Fuzzy subsequence match and rank: every char of `pat` in `text`, in order,
 * case-insensitive. Tiers: exact > prefix > substring (word boundary > mid
 * word) > scattered, shorter winning ties. Returns the score, or null.
 */
// Ruby keywords are complete words, not names to complete: typing `end` must not open a list of every name that
// happens to contain those letters (osc_send, midi_pitch_bend, ...), which Return would then take. The same list as
// native's kRubyKeywords (SonicPiScintilla::updateCompletion).
const COMPLETE_WORDS = new Set([
  "end", "do", "then", "begin", "rescue", "ensure", "else", "elsif", "when", "while", "until", "for", "if", "unless",
  "case", "def", "class", "module", "return", "next", "break", "yield", "and", "or", "not", "in",
]);
export const isCompleteWord = (word) => COMPLETE_WORDS.has(word);

export function fuzzyMatch(pat, text) {
  if (!pat) return 0;
  const lower = (c) => c.toLowerCase();
  const isBoundary = (i) => {
    if (i === 0) return true;
    const c = text[i - 1];
    return c === ":" || c === "_" || c === " " || c === "-" || c === "/" || c === "." || c === "!" || c === "?";
  };
  let ti = 0, pi = 0, run = 0, base = 0, gaps = 0;
  while (ti < text.length && pi < pat.length) {
    if (lower(text[ti]) === lower(pat[pi])) {
      if (isBoundary(ti) && ti > 0) base += 8;
      ++run;
      base += 1 + run * 3;
      ++pi;
    } else {
      if (pi > 0) ++gaps;
      run = 0;
    }
    ++ti;
  }
  if (pi !== pat.length) return null;
  base -= gaps * 2;
  const t = text.toLowerCase(), p = pat.toLowerCase();
  let tier = 0;
  if (t === p) tier = 1000;
  else if (t.startsWith(p)) tier = 600;
  else {
    const idx = t.indexOf(p);
    if (idx >= 0) tier = isBoundary(idx) ? 400 : 250;
  }
  return tier + base - text.length;
}
