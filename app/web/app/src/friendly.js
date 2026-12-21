// SPDX-License-Identifier: AGPL-3.0-or-later
// Errors as Sonic Pi explains them: what went wrong, in the words of someone making music, where, and how to fix it.
// The parser's and the interpreter's own words stay available (the card's Details), never the headline.
//
// explainError({ syntax, cls, message, line, col, code, thread }, known) answers
//   { headline, hint?, line, from, to, fix?, example?, reason }
// headline and hint mark code with backticks (the card sets them as code); line is 1-based, from/to 0-based columns in
// it (from === to: a point, drawn as a caret); a fix is { line, from, to, insert, label } in the same terms, only when
// the change is certain enough to offer as one tap. known (makeKnown) is what the docs say exists.
//
// explainRecord(r, { code, prefix, wrap }, known) takes an error record from web/gui-stream.js, converts its line and
// column to a position in `code`, and calls explainError. main.js showError and ui/deck.js error() both call it.
import { tr, trn } from "./i18n.js";
import { loopName } from "./loop-name.js";
import { DO } from "./indent.js";

export function makeKnown(completion) {
  const entries = completion.entries ?? {};
  const fns = [], blockFns = new Set(), usage = new Map();
  for (const [k, e] of Object.entries(entries)) {
    if (k.startsWith(":")) continue;
    fns.push(k);
    if (e.usage) usage.set(k, e.usage);
    if (/\bdo\b/.test(e.usage ?? "")) blockFns.add(k);
  }
  ["loop", "define", "in_thread", "live_loop", "with_fx", "uncomment", "comment"].forEach((f) => blockFns.add(f));
  const optDefault = new Map(Object.entries(completion.optRanges ?? {}).map(([k, r]) => [k.replace(/:$/, ""), r[2]]));
  const synthNames = new Set(Object.keys(completion.synths ?? {})), fxNames = new Set(Object.keys(completion.fx ?? {}));
  const bare = (list) => (list ?? []).map((o) => o.replace(/:$/, ""));
  return {
    fns, blockFns, usage, optDefault,
    // each synth's, FX's and sample's opts, for "did you mean" on an unknown one
    opts: {
      synth: (name) => bare(completion.synths?.[`:${name}`]),
      FX: (name) => bare(completion.fx?.[`:${name}`]),
      sample: () => bare(completion.sampleArgs),
    },
    allOpts: [...new Set([...Object.values(completion.synths ?? {}), ...Object.values(completion.fx ?? {}), completion.sampleArgs ?? []].flat().map((o) => o.replace(/:$/, "")))],
    samples: Object.keys(entries).filter((k) => k.startsWith(":") && !synthNames.has(k) && !fxNames.has(k)).map((k) => k.slice(1)),
    synths: Object.keys(completion.synths ?? {}).map((s) => s.slice(1)),
    fx: Object.keys(completion.fx ?? {}).map((s) => s.slice(1)),
    chords: Object.keys(completion.chordIntervals ?? {}),
    scales: Object.keys(completion.scaleIntervals ?? {}),
  };
}

// ── Reading the code ────────────────────────────────────────────────────────

// a line with its strings and comment blanked (same length), so brackets and words in them are not counted
function bare(line) {
  let out = "", quote = null;
  for (let i = 0; i < line.length; i++) {
    const ch = line[i];
    if (quote) {
      if (ch === "\\") { out += "  "; i++; continue; }
      if (ch === quote) { quote = null; out += ch; continue; }
      out += " ";
    } else if (ch === "#") {
      return out + " ".repeat(line.length - i);
    } else {
      if (ch === '"' || ch === "'") quote = ch;
      out += ch;
    }
  }
  return out;
}

// the word do (indent.js DO: a number may run straight into it), anywhere and where it ends a line and opens a block
const DO_WORD = new RegExp(DO);
const DO_AT_END = new RegExp(String.raw`${DO}(\s*\|[^|]*\|)?\s*$`);
const TOKENS = new RegExp(String.raw`[()[\]{}]|${DO}|\bend\b`, "g");
const FROM_DO = new RegExp(String.raw`\s*${DO}.*$`);
const ENDS_IN_DO_OR_END = new RegExp(String.raw`(?:${DO}|\bend)\s*$`);

const indentOf = (s) => /^\s*/.exec(s)[0];
const OPENERS = /^(if|unless|while|until|case|begin|def|class|module)\b/;
const PAIRS = { "(": ")", "[": "]", "{": "}" };

// the brackets and blocks still open at the end of the code: [{ kind: "(" | "do" | "if" …, line, col, text }]
function openings(lines) {
  const stack = [];
  lines.forEach((raw, i) => {
    const s = bare(raw);
    const start = s.search(/\S/);
    // if, def and the like open a block only where they start a line (play 60 if x does not)
    const m = start >= 0 ? OPENERS.exec(s.slice(start)) : null;
    if (m) stack.push({ kind: m[0], line: i + 1, col: start, text: raw.trim() });
    TOKENS.lastIndex = 0;
    for (let m; (m = TOKENS.exec(s)); ) {
      const t = m[0];
      if (t === "do") stack.push({ kind: "do", line: i + 1, col: m.index, text: raw.trim() });
      else if (t === "end") {
        const k = stack.findLastIndex((o) => !PAIRS[o.kind]);
        if (k >= 0) stack.splice(k, 1);
      } else if (PAIRS[t]) stack.push({ kind: t, line: i + 1, col: m.index, text: raw.trim() });
      else {
        const k = stack.findLastIndex((o) => PAIRS[o.kind] === t);
        if (k >= 0) stack.splice(k, 1);
      }
    }
  });
  return stack;
}

// Damerau–Levenshtein distance, for "did you mean"
function distance(a, b) {
  const d = Array.from({ length: a.length + 1 }, (_, i) => [i, ...new Array(b.length).fill(0)]);
  for (let j = 1; j <= b.length; j++) d[0][j] = j;
  for (let i = 1; i <= a.length; i++) {
    for (let j = 1; j <= b.length; j++) {
      const cost = a[i - 1] === b[j - 1] ? 0 : 1;
      d[i][j] = Math.min(d[i - 1][j] + 1, d[i][j - 1] + 1, d[i - 1][j - 1] + cost);
      if (i > 1 && j > 1 && a[i - 1] === b[j - 2] && a[i - 2] === b[j - 1]) d[i][j] = Math.min(d[i][j], d[i - 2][j - 2] + 1);
    }
  }
  return d[a.length][b.length];
}
function closest(word, candidates) {
  const limit = word.length <= 4 ? 1 : word.length <= 8 ? 2 : 3;
  let best = null, bestD = Infinity;
  for (const c of candidates) {
    if (Math.abs(c.length - word.length) > limit) continue;
    const d = distance(word, c);
    // on a tie, the one sharing the longer start with the word, then the shorter (minorr: minor, not minor7)
    const prefix = (x) => { let i = 0; while (i < x.length && x[i] === word[i]) i++; return i; };
    if (d < bestD || (d === bestD && (prefix(c) > prefix(best) || (prefix(c) === prefix(best) && c.length < best.length)))) { best = c; bestD = d; }
  }
  return bestD <= limit ? best : null;
}

// where a word sits in a line, whole-word: [from, to] or null
function wordAt(line, word) {
  const esc = word.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
  const m = new RegExp(`(^|[^\\w:])(${esc})(?![\\w])`).exec(line);
  return m ? [m.index + m[1].length, m.index + m[1].length + m[2].length] : null;
}

const example = (known, fn) => (known.usage.get(fn) ? { code: known.usage.get(fn), fn } : undefined);

// ── Syntax errors: the code could not be read ─────────────────────────────

function explainSyntax(raw, code, line, col, known) {
  const lines = code.split("\n");
  const at = (n) => lines[n - 1] ?? "";
  const L = at(line), c0 = Math.max(0, Math.min((col || 1) - 1, L.length));
  const msg = raw.replace(/^syntax error,?\s*/, "");
  const tok = (/^(\d[\w.]*|[A-Za-z_]\w*[?!]?:?|:\w+[?!]?|\S)/.exec(L.slice(c0)) ?? [""])[0];
  const before = L.slice(0, c0);
  const firstFn = (s) => (/^\s*([a-z_]\w*)/.exec(s) ?? [])[1];
  const here = (headline, extra = {}) => ({ headline, line, from: c0, to: c0 + tok.length, ...extra });
  const opens = openings(lines);

  // a word at the start of a line with a stray , ' or " in it (p,ay, use_s,ynth, sam'ple): the parser reads a list of
  // names to assign to, or a string, and says something beside the point. The word, rejoined, is a function's name.
  {
    const w = /^(\s*)([a-z_][\w,'"]*[\w'"])(?=\s|$|\()/.exec(L) ?? /^(\s*)([a-z_]\w*['"]\w+)/.exec(L);
    if (w && /[,'"]/.test(w[2])) {
      const guess = known.fns.includes(w[2].replace(/[,'"]/g, "")) ? w[2].replace(/[,'"]/g, "") : closest(w[2], known.fns);
      if (guess) {
        const stray = /[,'"]/.exec(w[2])[0];
        const from = w[1].length, to = from + w[2].length;
        return {
          headline: tr("`%1` has a stray `%2` in it. Did you mean `%3`?", w[2], stray, guess),
          line, from, to,
          fix: { line, from, to, insert: guess, label: tr("Change it to `%1`", guess) },
          example: example(known, guess),
        };
      }
    }
  }

  // a number written without its leading 0 (.4): the parser trips on the point, at columns that vary (the point, the
  // digits, the = or comma before), so the line itself is searched, nearest the column first
  if (/unexpected '\.'|unexpected integer|expected an expression|expected an argument|receiver for unary/.test(msg)) {
    const bareLine = bare(L);
    const dots = [...bareLine.matchAll(/(^|[^\w.)\]}"'])(\.\d+)/g)].map((m) => ({ at: m.index + m[1].length, text: m[2] }));
    if (dots.length) {
      const d = dots.sort((a, b) => Math.abs(a.at - c0) - Math.abs(b.at - c0))[0];
      return {
        headline: tr("`%1` needs a `0` in front of it: a number starts with a digit, so write `0%2`.", d.text, d.text),
        line, from: d.at, to: d.at + d.text.length,
        fix: { line, from: d.at, to: d.at, insert: "0", label: tr("Use `0%1`", d.text) },
      };
    }
  }

  // a string that never ends
  if (/unterminated string/.test(msg)) {
    const q = L[c0] === "'" ? "'" : '"';
    return {
      headline: tr("This text in quotes never ends: it starts with `%1` but has no closing `%2`.", q, q),
      line, from: c0, to: c0 + 1,
      fix: { line, from: L.length, to: L.length, insert: q, label: tr("Close it with `%1` at the end of the line", q) },
    };
  }

  // a bracket opened and never closed
  const bracket = opens.findLast((o) => PAIRS[o.kind]);
  if (bracket && /end-of-input|expected a `[\]),]`|separator|expected a matching/.test(msg)) {
    const close = PAIRS[bracket.kind], B = at(bracket.line);
    const endAt = bare(B).trimEnd().length;
    return {
      headline: tr("This `%1` is never closed: it needs a `%2` to match it.", bracket.kind, close),
      line: bracket.line, from: bracket.col, to: bracket.col + 1,
      fix: { line: bracket.line, from: endAt, to: endAt, insert: close, label: tr("Add `%1` at the end of line %2", close, bracket.line) },
    };
  }

  // a block with no end: by the indentation, the block whose lines stop without one (so a missing end inside another
  // block is found there, not at the outer block the ends were counted against); else the last left open
  const byIndent = () => {
    let found = null;
    lines.forEach((raw, i) => {
      const s = bare(raw);
      if (!DO_AT_END.test(s.trimEnd()) && !OPENERS.test(s.trim())) return;
      const ind = indentOf(raw).length;
      for (let n = i + 2; n <= lines.length; n++) {
        const t = lines[n - 1];
        if (!t.trim()) continue;
        if (indentOf(t).length > ind) continue;
        if (!/^(end|else|elsif|when|rescue|ensure)\b/.test(t.trim())) found = { kind: "do", line: i + 1, col: Math.max(0, s.search(DO_WORD)), text: raw.trim() };
        return;
      }
      found = { kind: "do", line: i + 1, col: Math.max(0, s.search(DO_WORD)), text: raw.trim() };
    });
    return found;
  };
  const block = /end-of-input/.test(msg) ? (byIndent() ?? opens.findLast((o) => !PAIRS[o.kind])) : null;
  if (block) {
    const B = at(block.line), ind = indentOf(B);
    let last = block.line;
    for (let n = block.line + 1; n <= lines.length; n++) {
      const s = at(n);
      if (!s.trim()) continue;
      if (indentOf(s).length > ind.length) last = n; else break;
    }
    const fn = firstFn(B);
    const headline = block.kind !== "do" ? tr("This `%1` on line %2 has no `end` to finish it.", block.kind, block.line)
      : fn ? tr("`%1` on line %2 has no `end` to finish it.", B.trim().replace(FROM_DO, ""), block.line)
      : tr("This block on line %1 has no `end` to finish it.", block.line);
    return {
      headline,
      hint: tr("Every `do` needs an `end` to show where its block stops."),
      line: block.line, from: block.col, to: block.col + block.kind.length,
      fix: { line: last, from: at(last).length, to: at(last).length, insert: `\n${ind}end`, label: tr("Add `end` after line %1", last) },
    };
  }

  // an end with nothing to close: most often the do was left off the line that starts the block
  if (/unexpected 'end'/.test(msg)) {
    for (let n = line - 1; n >= Math.max(1, line - 40); n--) {
      const s = bare(at(n)).trimEnd(), fn = firstFn(s);
      if (!s.trim()) continue;
      if (/\bdo(\s*\|[^|]*\|)?$/.test(s) || /^\s*end\b/.test(s)) break;
      if ((fn && known.blockFns.has(fn)) || /\.(times|each\w*|map)\s*$/.test(s)) {
        const call = at(n).trim();
        return {
          headline: tr("`%1` needs a `do` at the end of its line to start its block.", call),
          hint: tr("That's why the `end` on line %1 has nothing to finish.", line),
          line: n, from: s.length, to: s.length,
          fix: { line: n, from: s.length, to: s.length, insert: " do", label: tr("Add `do` to the end of line %1", n) },
          example: example(known, fn),
        };
      }
    }
    return here(tr("This `end` has nothing to finish."), {
      hint: tr("Remove it, or check that the block above it starts with a `do`."),
      ...(L.trim() === "end" ? { fix: { line, from: 0, to: L.length, insert: "", label: tr("Remove this `end`") } } : {}),
    });
  }

  // a closing bracket with nothing to close
  if (/unexpected '[)\]}]'/.test(msg) && /[)\]}]/.test(tok)) {
    const gap = /\s*$/.exec(before)[0].length;
    return here(tr("This `%1` has nothing to close.", tok), { fix: { line, from: c0 - gap, to: c0 + 1, insert: "", label: tr("Remove the `%1`", tok) } });
  }

  // the line before ends mid-thought (a comma, an opt with no value), so this line was read as more of it
  const prevN = (() => { for (let n = line - 1; n >= 1; n--) if (bare(at(n)).trim()) return n; return 0; })();
  const prev = prevN ? bare(at(prevN)).trimEnd() : "";
  if (prevN && /unexpected/.test(msg)) {
    const label = /(?<![:\w])([a-z_]\w*):$/.exec(prev);
    if (label) {
      const v = known.optDefault.get(label[1]);
      return {
        headline: tr("`%1:` on line %2 is missing its value.", label[1], prevN),
        hint: tr("Give it one, like `%1: %2`.", label[1], v ?? 1),
        line: prevN, from: label.index, to: prev.length,
        fix: { line: prevN, from: prev.length, to: prev.length, insert: ` ${v ?? 1}`, label: tr("Give `%1:` the value `%2`", label[1], v ?? 1) },
      };
    }
    if (prev.endsWith(",")) {
      return {
        headline: tr("Line %1 ends with a comma, so Sonic Pi read this line as more of it.", prevN),
        line: prevN, from: prev.length - 1, to: prev.length,
        fix: { line: prevN, from: prev.length - 1, to: prev.length, insert: "", label: tr("Remove the comma at the end of line %1", prevN) },
      };
    }
  }

  // an opt with no comma before it
  if (/^[a-z_]\w*:$/.test(tok) && L[c0 + tok.length] !== ":" && /[\w)\]"':]\s*$/.test(before)) {
    const gap = /\s*$/.exec(before)[0].length;
    const fn = firstFn(L);
    return here(tr("Opts are separated by commas: `%1` needs a `,` before it.", tok), {
      fix: { line, from: c0 - gap, to: c0, insert: ", ", label: tr("Add a comma before `%1`", tok) },
      example: example(known, fn),
    });
  }

  // letters straight after a number: 4s
  if (/^[A-Za-z_]/.test(tok) && /\d$/.test(before)) {
    const num = /[\d.]+$/.exec(before)[0];
    return {
      headline: tr("`%1%2` isn't a number: a number can't have letters straight after it.", num, tok),
      line, from: c0, to: c0 + tok.length,   // the letters marked, as native marks them: they are what was not expected
      fix: { line, from: c0, to: c0 + tok.length, insert: "", label: tr("Use `%1`", num) },
    };
  }

  // two commas in a row
  if (/unexpected ','/.test(msg) && /,\s*$/.test(before)) {
    return here(tr("There are two commas in a row here."), { fix: { line, from: c0, to: c0 + 1, insert: "", label: tr("Remove the extra comma") } });
  }

  // two values with no comma between them: play :c4 :e4
  if (/unexpected (integer|float|local variable or method|symbol|string|':'|constant)/.test(msg) && /[\w)\]"']\s+$/.test(before) && !ENDS_IN_DO_OR_END.test(before)) {
    const gap = /\s*$/.exec(before)[0].length;
    return here(tr("Two values in a row need a comma between them: add a `,` before `%1`.", tok === ":" ? L.slice(c0).split(/[\s,)]/)[0] : tok), {
      fix: { line, from: c0 - gap, to: c0 - gap, insert: ",", label: tr("Add the comma") },
    });
  }

  if (/fraction part after numeric literal/.test(msg)) {
    const head = /[\d.]+$/.exec(before)?.[0] ?? "", tail = /^[\d.]+/.exec(L.slice(c0))?.[0] ?? "";
    return { headline: tr("`%1%2` has more than one decimal point: a number can only have one.", head, tail), line, from: c0 - head.length, to: c0 + tail.length };
  }
  if (/block parameters to end with `\|`/.test(msg)) {
    const m = /\|\s*([\w, ]*)$/.exec(bare(at(line - 1) || "").trimEnd()) ?? /\|\s*([\w, ]*)$/.exec(bare(L).trimEnd());
    const n = m && /\|\s*[\w, ]*$/.test(bare(at(line - 1)).trimEnd()) ? line - 1 : line;
    const s = bare(at(n)).trimEnd();
    return {
      headline: tr("The block's `|` needs a matching `|` after its names, like `do |i|`."),
      line: n, from: s.lastIndexOf("|"), to: s.length,
      fix: { line: n, from: s.length, to: s.length, insert: "|", label: tr("Add the closing `|`") },
    };
  }
  if (/expected an expression after the operator/.test(msg)) return here(tr("The `%1` needs something after it.", before.trim().slice(-1)));
  if (/receiver for unary `-`/.test(msg)) return here(tr("The `-` needs a number after it, like `-1`."));

  return here(tok ? tr("Sonic Pi didn't expect `%1` here.", tok) : tr("Sonic Pi couldn't make sense of this line."), {
    hint: tr("Look for a missing comma, bracket, `do` or `end` just before it."),
  });
}

// ── Runtime errors: the code was read, then something went wrong running it ─

// A link's code that could not be read (share.js decodeCode, main.js loadFromHash): what happened to it on its way,
// and what to do. No line: it is the link's fault, not the code's.
function explainLink(raw) {
  const said = (headline, hint) => ({ headline, hint, line: 0, from: 0, to: 0 });
  if (/cut short/.test(raw)) return said(tr("This link is missing part of its code: it was cut short on its way here."), tr("A copy that missed the end, or a message that clipped a long link. Ask for the link again, or for the program as a file."));
  if (/newer Sonic Pi/.test(raw)) return said(tr("This link was made by a newer Sonic Pi than this page."), tr("Reload the page for the latest Sonic Pi, then open the link again."));
  return said(tr("This link's code could not be read: part of it is missing or changed."), tr("Ask for the link again, or for the program as a file. From another Sonic Pi? Reload this page first: the link may be newer than it."));
}

function explainRuntime(cls, raw, code, line, thread, known, fault) {
  const lines = code.split("\n");
  const L = lines[line - 1] ?? "";
  const span = (word) => wordAt(L, word) ?? [0, 0];
  const firstFn = (/^\s*([a-z_]\w*)/.exec(L) ?? [])[1];
  // the word the error is about, else the whole of the line's code
  const whole = () => [indentOf(L).length, L.trimEnd().length];
  const out = (headline, word, extra = {}) => { const [from, to] = (word && wordAt(L, word)) || whole(); return { headline, line, from, to, ...extra }; };
  const replace = (word, by, label) => { const s = wordAt(L, word); return s ? { line, from: s[0], to: s[1], insert: by, label } : undefined; };

  let m;
  if ((m = /undefined (?:local variable or method|method) '([^']+)'/.exec(raw))) {
    const name = m[1];
    if (!/^[A-Za-z_]/.test(name)) {
      const op = L.indexOf(` ${name} `);
      if (op >= 0) return { headline: tr("Something on this line has no value (it's `nil`), so `%1` can't work with it.", name), hint: tr("A variable that was never given a value, or a function that gives nothing back, is `nil`."), line, from: op + 1, to: op + 1 + name.length };
      return out(tr("Something on this line has no value (it's `nil`), so `%1` can't work with it.", name), null, {
        hint: tr("A variable that was never given a value, or a function that gives nothing back, is `nil`."),
      });
    }
    const defined = [...code.matchAll(/\bdefine\s+:(\w+)/g)].map((d) => d[1]);
    const assigned = [...code.matchAll(/^\s*([a-z_]\w*)\s*=[^=]/gm)].map((d) => d[1]);
    const setAt = lines.findIndex((s) => new RegExp(`^\\s*${name}\\s*=[^=]`).test(s)) + 1;
    if (setAt > line) {
      return out(tr("`%1` is used here, on line %2, before it's given a value on line %3.", name, line, setAt), name, {
        hint: tr("Move `%1` above line %2.", lines[setAt - 1].trim(), line),
      });
    }
    // half a word split by a stray . ; , ' or space (sl.eep names sl, pla y names y): the word rejoined is a function's
    const esc = name.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
    for (const re of [new RegExp(`(?<![\\w.])(${esc})[.,;' ](\\w+)`), new RegExp(`(?<![\\w.])(\\w+)[.,;' ](${esc})(?!\\w)`)]) {
      const sm = re.exec(L);
      if (!sm) continue;
      const joined = sm[1] + sm[2];
      const g = known.fns.includes(joined) ? joined : closest(joined, known.fns);
      if (!g) continue;
      const stray = sm[0].slice(sm[1].length, sm[1].length + 1);
      return {
        headline: stray === " " ? tr("`%1` has a stray space in it. Did you mean `%2`?", sm[0], g) : tr("`%1` has a stray `%2` in it. Did you mean `%3`?", sm[0], stray, g),
        line, from: sm.index, to: sm.index + sm[0].length,
        fix: { line, from: sm.index, to: sm.index + sm[0].length, insert: g, label: tr("Change it to `%1`", g) },
        example: example(known, g),
      };
    }
    // a name with a .method after it (notes.tick) is a value, a variable: only the code's own are candidates
    const asValue = new RegExp(`(?<![\\w.])${esc}\\s*\\.\\w`).test(L);
    if (asValue && !closest(name, assigned)) {
      return out(tr("`%1` hasn't been given a value.", name), name, { hint: tr("Give it one before it's used, like `%1 = (ring 60, 64, 67)`.", name) });
    }
    const guess = closest(name, asValue ? assigned : [...known.fns, ...defined, ...assigned]);
    if (guess) {
      return out(tr("Sonic Pi doesn't know `%1`. Did you mean `%2`?", name, guess), name, {
        fix: replace(name, guess, tr("Change `%1` to `%2`", name, guess)),
        example: assigned.includes(guess) || defined.includes(guess) ? undefined : example(known, guess),   // the code's own name has no docs
      });
    }
    return out(tr("Sonic Pi doesn't know `%1`.", name), name, {
      hint: tr("If it's a variable, give it a value before it's used (`%1 = 1`). If it's a function of your own, make it first with `define :%2 do … end`.", name, name),
    });
  }

  // says: { none, near, where }: there is none of that name; the same with the name that may have been meant; where they are listed
  const unknownName = (list, word, says) => {
    const guess = closest(word, list);
    return out(guess ? says.near(word, guess) : says.none(word), `:${word}`, {
      ...(guess ? { fix: replace(`:${word}`, `:${guess}`, tr("Change it to `:%1`", guess)) } : { hint: says.where }),
    });
  };
  // the unknown-opt warning (Preferences: Warn about unknown opts): an opt nothing takes, ignored as Sonic Pi ignores
  // it, the code playing on
  if ((m = /Unknown opt (\w+): for (synth|FX|sample) :?(\w+)/.exec(raw))) {
    const [, opt, kind, name] = m;
    const own = known.opts[kind](name);
    const guess = closest(opt, own) ?? closest(opt, known.allOpts);
    const what = kind === "sample" ? "`sample`" : `\`:${name}\``;
    if (!guess) return out(tr("`%1:` isn't an opt %2 takes, so Sonic Pi ignores it.", opt, what), `${opt}:`, { hint: tr("The docs for %1 list the opts it takes.", what) });
    return out(tr("`%1:` isn't an opt, so it does nothing here. Did you mean `%2:`?", opt, guess), `${opt}:`, {
      // a real opt, but not one this synth has: said, so the fix is not taken for a cure
      ...(own.includes(guess) ? {} : { hint: tr("%1 doesn't use `%2:` either: other synths do.", what, guess) }),
      fix: replace(`${opt}:`, `${guess}:`, tr("Change it to `%1:`", guess)),
    });
  }
  if ((m = /Unknown sample :(\w+)/.exec(raw))) return unknownName(known.samples, m[1], {
    none: (w) => tr("There's no sample called `:%1`.", w), near: (w, g) => tr("There's no sample called `:%1`. Did you mean `:%2`?", w, g), where: tr("Help's Samples tab lists them all."),
  });
  // Safe mode: an opt given a value its synth doesn't allow. The runtime sends the rule itself (SonicPi::OptError's
  // fault, from validation.rb, the same rule native checks), so this says the rule in Sonic Pi's friendliest words
  // and works out a value that would do — neither is read back out of the sentence the runtime raised.
  if (fault && fault.rule) {
    const { rule } = fault;
    // the opt as the code writes it: a sample's cutoff: reaches the synth as lpf:, and an error about a word that is
    // not on the line is no help
    const named = new RegExp(`\\b(${fault.opt}|${fault.as ?? fault.opt}):`);
    // which line: the run may not know (a sample heard for the first time loads in a thread of its own, and the
    // error comes from there), and then the one line that names the opt is the line meant
    let at = line, text = L;
    if (!named.test(text)) {
      const hits = lines.map((t, i) => [t, i + 1]).filter(([t]) => named.test(t));
      if (hits.length === 1) [text, at] = hits[0];
    }
    const opt = fault.as && new RegExp(`\\b${fault.as}:`).test(text) ? fault.as : fault.opt;
    const v = typeof fault.value === "number" ? fault.value : Number(fault.value);
    let got = fault.value == null ? tr("nothing") : String(fault.value);
    const num = Number.isFinite(v);
    // the nearest end of the range, when the value has overshot one
    const near = (lo, hi) => (num ? (lo != null && v < lo ? lo : hi != null && v > hi ? hi : null) : null);
    // just inside a bound it may not touch: a whole step below a whole bound over 2 (cutoff under 131 → 130),
    // otherwise a hundredth (res under 1 → 0.99)
    const inside = (n, below) => {
      const step = Number.isInteger(n) && Math.abs(n) > 2 ? 1 : 0.01;
      return Number(((below ? n - step : n + step)).toFixed(2));
    };
    // each rule's whole sentence, given the opt and its value here
    let said = (o, g) => tr("`%1:` isn't a value Sonic Pi will take here, but here it's `%2`.", o, g), to = null;
    switch (rule.kind) {
      case "positive":
        if (rule.incl) { said = (o, g) => tr("`%1:` can't be less than 0, but here it's `%2`.", o, g); to = near(0, null); }
        else { said = (o, g) => tr("`%1:` must be more than 0, but here it's `%2`.", o, g); to = num && v <= 0 ? inside(0, false) : null; }
        break;
      case "min":
        if (rule.incl) { said = (o, g) => tr("`%1:` can't be less than %3, but here it's `%2`.", o, g, rule.min); to = near(rule.min, null); }
        else { said = (o, g) => tr("`%1:` must be over %3, but here it's `%2`.", o, g, rule.min); to = num && v <= rule.min ? inside(rule.min, false) : null; }
        break;
      case "max":
        if (rule.incl) { said = (o, g) => tr("`%1:` can't be more than %3, but here it's `%2`.", o, g, rule.max); to = near(null, rule.max); }
        else { said = (o, g) => tr("`%1:` must be under %3, but here it's `%2`.", o, g, rule.max); to = num && v >= rule.max ? inside(rule.max, true) : null; }
        break;
      case "between":
        said = rule.incl ? (o, g) => tr("`%1:` must be between %3 and %4, but here it's `%2`.", o, g, rule.min, rule.max)
                         : (o, g) => tr("`%1:` must be between %3 and %4, and neither of them, but here it's `%2`.", o, g, rule.min, rule.max);
        to = rule.incl ? near(rule.min, rule.max)
                       : num && v <= rule.min ? inside(rule.min, false) : num && v >= rule.max ? inside(rule.max, true) : null;
        break;
      case "one_of": {
        const list = rule.options ?? [];
        said = (o, g) => tr("`%1:` must be one of %3, but here it's `%2`.", o, g, list.join(", "));
        if (num && list.length) to = list.reduce((a, b) => (Math.abs(b - v) < Math.abs(a - v) ? b : a));
        break;
      }
      case "not":
        said = (o, g) => tr("`%1:` can't be %3, but here it's `%2`.", o, g, rule.value);
        break;
      case "positive_or":
        said = (o, g) => tr("`%1:` must be more than 0, or %3 to turn it off, but here it's `%2`.", o, g, rule.other);
        to = num && v < 0 && v !== rule.other ? rule.other : null;
        break;
      case "sum_max":
        said = (o, g) => tr("`%1:` and `%3:` can't add up to more than %4, but here it's `%2`.", o, g, rule.other, rule.max);
        break;
      case "buffer_like":
        said = (o, g) => tr("`%1:` needs a sample's name, like `:loop_amen`, but here it's `%2`.", o, g);
        break;
    }
    // the value as written, when it is a plain number: then it can be set right in one tap, and it is quoted back
    // as it was typed (the tempo-scaled opts reach the runtime as floats: -1 should not come back as -1.0)
    const lit = new RegExp(`\\b${opt}:\\s*(-?[\\d.]+)(?![\\w.])`).exec(text);
    if (lit && num && Number(lit[1]) === v) got = lit[1];
    return {
      headline: said(opt, got),
      line: at,
      ...(lit ? { from: lit.index, to: lit.index + lit[0].length }
              : (() => { const [from, t] = wordAt(text, `${opt}:`) ?? [indentOf(text).length, text.trimEnd().length]; return { from, to: t }; })()),
      ...(lit && to != null ? { fix: { line: at, from: lit.index + lit[0].length - lit[1].length, to: lit.index + lit[0].length, insert: String(to), label: tr("Use `%1: %2`", opt, to) } } : {}),
    };
  }

  if ((m = /Unknown synth :(\w+)/.exec(raw))) return unknownName(known.synths, m[1], {
    none: (w) => tr("There's no synth called `:%1`.", w), near: (w, g) => tr("There's no synth called `:%1`. Did you mean `:%2`?", w, g), where: tr("Help's Synths tab lists them all."),
  });
  if ((m = /Unknown FX :(\w+)/i.exec(raw))) return unknownName(known.fx, m[1], {
    none: (w) => tr("There's no FX called `:%1`.", w), near: (w, g) => tr("There's no FX called `:%1`. Did you mean `:%2`?", w, g), where: tr("Help's FX tab lists them all."),
  });
  if ((m = /Unknown chord name: :?(\w+)/.exec(raw))) return unknownName(known.chords, m[1], {
    none: (w) => tr("There's no chord called `:%1`.", w), near: (w, g) => tr("There's no chord called `:%1`. Did you mean `:%2`?", w, g), where: tr("Help's `chord` page lists them all."),
  });
  if ((m = /Unknown scale name: :?(\w+)/.exec(raw))) return unknownName(known.scales, m[1], {
    none: (w) => tr("There's no scale called `:%1`.", w), near: (w, g) => tr("There's no scale called `:%1`. Did you mean `:%2`?", w, g), where: tr("Help's `scale` page lists them all."),
  });
  if ((m = /Invalid note: :?(\S+)/.exec(raw))) {
    return out(tr("`:%1` isn't a note Sonic Pi knows.", m[1].replace(/^:/, "")), `:${m[1].replace(/^:/, "")}`, {
      hint: tr("A note is a letter from `a` to `g`, then `s` for sharp or `b` for flat if it needs one, then its octave: `:c4`, `:fs3`, `:eb5`."),
    });
  }
  if ((m = /wrong number of arguments \(given (\d+), expected (\d+)(\+|\.\.\d+)?\)/.exec(raw))) {
    const [given, want] = [Number(m[1]), Number(m[2])];
    // a function of the code's own: the error names its define; the call is the line that gave it the wrong count
    const own = /^\s*define\s+:(\w+)/.exec(L)?.[1];
    if (own) {
      const call = lines.findIndex((s, i) => i !== line - 1 && new RegExp(`^\\s*${own}\\b`).test(s)) + 1;
      const C = lines[call - 1] ?? L;
      const span = wordAt(C, own) ?? [0, 0];
      return {
        headline: want === 0 ? tr("`%1` takes no values, but it was given %2.", own, given) : trn("`%2` takes %1 value, but it was given %3.", "`%2` takes %1 values, but it was given %3.", want, own, given),
        hint: want === 0 ? tr("To give it values, name them after its `do`: `define :%1 do |n|`.", own) : tr("Its `|…|` after `define :%1 do` names each value it takes.", own),
        line: call || line, from: span[0], to: span[1],
      };
    }
    const fn = firstFn;
    const ex = example(known, fn);
    const atLeast = m[3] === "+";
    const headline = fn ? (atLeast ? trn("`%2` needs at least %1 value, but it was given %3.", "`%2` needs at least %1 values, but it was given %3.", want, fn, given)
                                   : trn("`%2` needs %1 value, but it was given %3.", "`%2` needs %1 values, but it was given %3.", want, fn, given))
      : atLeast ? trn("This needs at least %1 value, but it was given %2.", "This needs at least %1 values, but it was given %2.", want, given)
                : trn("This needs %1 value, but it was given %2.", "This needs %1 values, but it was given %2.", want, given);
    return out(headline, fn, {
      ...(ex ? { example: ex } : {}),
    });
  }
  if ((m = /(\w+) does not work with a do\/end block\. Perhaps you meant (\w+)/.exec(raw))) {
    return out(tr("`%1` doesn't take a `do`/`end` block. For a block, use `%2`.", m[1], m[2]), m[1], {
      fix: replace(m[1], m[2], tr("Change `%1` to `%2`", m[1], m[2])),
      example: example(known, m[2]),
    });
  }
  if (/String cannot be converted to|no implicit conversion of String/.test(raw)) {
    return out(tr("Text in quotes was used where a number is needed."), null, { hint: tr("Numbers go without quotes: `0.5`, not `\"0.5\"`.") });
  }
  if (/nil can't be coerced|nil cannot be converted|no implicit conversion (of|from) nil/.test(raw)) {
    return out(tr("Something here has no value (it's `nil`) where a number is needed."), null, {
      hint: tr("A variable that was never given a value, or a function that gives nothing back, is `nil`."),
    });
  }
  if (/ZeroTimeLoopError|did not sleep or sync/.test(cls + raw)) {
    const loop = loopName(thread);
    const name = (/^\w+$/.test(loop ?? "") ? loop : null) ?? /:(\w+)/.exec(thread ?? "")?.[1];
    const start = name ? lines.findIndex((s) => new RegExp(`\\blive_loop\\s+:${name}\\b`).test(s)) + 1 : 0;
    let fix;
    if (start) {
      const ind = indentOf(lines[start - 1]);
      for (let n = start + 1; n <= lines.length; n++) {
        if (indentOf(lines[n - 1]) === ind && lines[n - 1].trim() === "end") { fix = { line: n, from: 0, to: 0, insert: `${ind}  sleep 1\n`, label: tr("Add `sleep 1` before line %1's `end`", n) }; break; }
      }
    }
    return {
      headline: tr("All live loops must call `sleep` or `sync` otherwise they spin wildly out of control."),
      hint: name ? tr("The live loop `:%1` never sleeps or syncs.", name) : tr("The live loop never sleeps or syncs."),
      line: start || line, from: 0, to: 0, fix,
      example: example(known, "live_loop"),
    };
  }
  const said = raw.replace(/^[A-Z]\w*(::\w+)*:\s*/, "");
  return out(said.charAt(0).toUpperCase() + said.slice(1), null);
}

export function explainError({ syntax, cls, message, line, col, code, thread, fault }, known) {
  const reason = syntax ? String(message) : `${cls ? `${cls}: ` : ""}${message}`;
  if (cls === "LinkError") return { ...explainLink(String(message)), reason };
  try {
    const e = syntax ? explainSyntax(String(message), code ?? "", line, col, known) : explainRuntime(cls ?? "", String(message), code ?? "", line, thread, known, fault);
    return { ...e, reason };
  } catch {
    return { headline: String(message), line, from: 0, to: 0, reason };
  }
}

/**
 * Explains an error record from web/gui-stream.js.
 * @param r       { class, message, line, name, fault }
 * @param code    the program text the user sees
 * @param prefix  number of characters main.js play() put before `code` on line 1 (run-prefix.js)
 * @param wrap    number of lines that ran above `code` (ui/deck.js WRAP_LINES)
 * @returns explainError's result plus { syntax, at }: `at` is the record's line as a line of `code`, or null
 */
export function explainRecord(r, { code = "", prefix = 0, wrap = 0 } = {}, known) {
  // A SyntaxError record has line -1. The runtime puts the line and column in the message
  // ("file run-1 line 8:12: …"), so parse them from there.
  const syntax = r.class === "SyntaxError";
  let line = r.line > 0 ? r.line : null, col = null, message = String(r.message ?? "");
  if (syntax) {
    const m = /^(?:file \S+ )?line (\d+)(?::(\d+))?:\s*/.exec(message);
    if (m) { line ??= Number(m[1]); col = m[2] ? Number(m[2]) : null; message = message.slice(m[0].length); }
  }
  if (col && line === 1 && prefix) col = Math.max(1, col - prefix);
  if (line != null) line = line > wrap ? line - wrap : null;   // lines 1..wrap are not in `code`
  if (line == null) col = null;
  const e = explainError({ syntax, cls: r.class, message, line: line ?? 0, col, code, thread: r.name, fault: r.fault }, known);
  return { ...e, syntax, at: line };
}
