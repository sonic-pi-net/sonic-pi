// SPDX-License-Identifier: AGPL-3.0-or-later
// The app's texts to translate, read from its source (app/src/i18n.js says how they are marked): every tr("..."),
// trc("...", "...") and trn("...", "...", n) of a module, and what a page marks with data-i18n. For scripts/gen-pot.mjs.

const lineAt = (text, i) => { let n = 1; for (let k = text.indexOf("\n"); k !== -1 && k < i; k = text.indexOf("\n", k + 1)) n += 1; return n; };
const ESC = { n: "\n", t: "\t", r: "\r", b: "\b", f: "\f", v: "\v", 0: "\0" };
const unescape = (s) => s.replace(/\\(u\{[0-9a-fA-F]+\}|u[0-9a-fA-F]{4}|x[0-9a-fA-F]{2}|\r?\n|[\s\S])/g, (_, c) => {
  if (c[0] === "u" && c.length > 1) return String.fromCodePoint(parseInt(c.replace(/[u{}]/g, ""), 16));
  if (c[0] === "x" && c.length > 1) return String.fromCharCode(parseInt(c.slice(1), 16));
  if (c === "\n" || c === "\r\n") return "";
  return ESC[c] ?? c;
});
// a word before a slash that makes it a regular expression's, not a division's
const BEFORE_REGEX = new Set(["return", "typeof", "instanceof", "in", "of", "new", "delete", "void", "throw", "case", "do", "else", "yield", "await"]);

/**
 * The messages a module's text asks for: [{ context, text, plural, line }], in its order. A tr, trc or trn whose text is not
 * written out as a string (or strings joined by +) throws, with its place.
 */
export function scanJs(text, file = "") {
  const found = [], n = text.length;
  const fail = (i, why) => { throw new Error(`${file}:${lineAt(text, i)}: ${why}`); };
  // a string or a template from its opening quote: [its value or null if it has a ${, the index after it]
  const literal = (i) => {
    const q = text[i];
    let k = i + 1, plain = true;
    for (; k < n; k += 1) {
      const c = text[k];
      if (c === "\\") { k += 1; continue; }
      if (c === q) break;
      if (q === "`" && c === "$" && text[k + 1] === "{") { plain = false; k = code(k + 2, true) - 1; continue; }
      if (q !== "`" && c === "\n") fail(i, "a string with no end");
    }
    if (k >= n) fail(i, "a string with no end");
    return [plain ? unescape(text.slice(i + 1, k)) : null, k + 1];
  };
  const space = (i) => {
    for (;;) {
      while (i < n && /\s/.test(text[i])) i += 1;
      if (text.startsWith("//", i)) { i = text.indexOf("\n", i); if (i === -1) return n; continue; }
      if (text.startsWith("/*", i)) { i = text.indexOf("*/", i) + 2; if (i === 1) return n; continue; }
      return i;
    }
  };
  // one text of a call from i: strings joined by +. [the text, the index after it]
  const written = (i, name) => {
    let out = "";
    for (;;) {
      i = space(i);
      if (!`"'\``.includes(text[i] ?? " ")) fail(i, `${name}'s text is not written out: a translator is shown the text in the call, so it is a string there (a value goes in by %1)`);
      const [s, after] = literal(i);
      if (s === null) fail(i, `${name}'s text has a \${...} in it: a value goes in by %1, given after the text`);
      out += s;
      i = space(after);
      if (text[i] !== "+") return [out, i];
      i += 1;
    }
  };
  // code from i; inside a template's ${ it ends at the } that closes it. Gives the index after what it read
  function code(i, inTemplate) {
    let depth = 0, last = "";   // last: the last thing read, for telling a division from a regular expression
    while (i < n) {
      const c = text[i];
      if (/\s/.test(c)) { i += 1; continue; }
      if (c === "/" && (text[i + 1] === "/" || text[i + 1] === "*")) { i = space(i); continue; }
      if (c === '"' || c === "'" || c === "`") { i = literal(i)[1]; last = "value"; continue; }
      if (c === "/" && last !== "value") {   // a regular expression
        let k = i + 1, inClass = false;
        for (; k < n; k += 1) {
          const d = text[k];
          if (d === "\\") { k += 1; continue; }
          if (d === "\n") fail(i, "a regular expression with no end");
          if (d === "[") inClass = true; else if (d === "]") inClass = false; else if (d === "/" && !inClass) break;
        }
        i = k + 1;
        while (i < n && /[a-z]/.test(text[i])) i += 1;
        last = "value";
        continue;
      }
      if (/[A-Za-z_$]/.test(c)) {
        let k = i + 1;
        while (k < n && /[\w$]/.test(text[k])) k += 1;
        const word = text.slice(i, k), member = last === ".";
        const open = space(k);
        if ((word === "tr" || word === "trc" || word === "trn") && !member && text[open] === "(") {
          let at = open + 1, context = null, message, plural = null;
          if (word === "trc") {
            [context, at] = written(at, word);
            if (text[at] !== ",") fail(at, "trc takes a context and then its text");
            at += 1;
          }
          [message, at] = written(at, word);
          if (word === "trn") {
            if (text[at] !== ",") fail(at, "trn takes the text for one, the text for more, and the count");
            [plural, at] = written(at + 1, word);
            if (text[at] !== ",") fail(at, "trn takes the text for one, the text for more, and the count");
          }
          if (text[at] !== "," && text[at] !== ")") fail(at, `${word}'s text is not written out: a translator is shown the text in the call, so it is a string there (a value goes in by %1)`);
          if (!message) fail(i, `${word} with no text`);
          found.push({ context, text: message, plural, line: lineAt(text, i) });
          i = at;   // what follows (the values) is read as code
          last = "";
          continue;
        }
        i = k;
        last = BEFORE_REGEX.has(word) ? "" : "value";
        continue;
      }
      if (/[0-9]/.test(c)) { let k = i + 1; while (k < n && /[\w.]/.test(text[k])) k += 1; i = k; last = "value"; continue; }
      if (c === "{") depth += 1;
      else if (c === "}") { if (inTemplate && depth === 0) return i + 1; depth -= 1; }
      last = c === ")" || c === "]" ? "value" : c === "." && text[i + 1] !== "." && text[i - 1] !== "." ? "." : "";
      i += 1;
    }
    return i;
  }
  code(0, false);
  return found;
}

const ENTITIES = { amp: "&", lt: "<", gt: ">", quot: '"', apos: "'", nbsp: " " };
const decode = (s) => s.replace(/&(#x[0-9a-fA-F]+|#\d+|\w+);/g, (all, e) => (e[0] === "#" ? String.fromCodePoint(e[1] === "x" ? parseInt(e.slice(2), 16) : Number(e.slice(1))) : ENTITIES[e] ?? all));
/** What a page translates of an element it marks: these of its attributes, and its text (i18n.js translateDocument). */
export const HTML_ATTRS = ["title", "aria-label", "placeholder", "data-tip-title"];
const VOID = new Set(["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track", "wbr"]);

/** The messages a page's text marks with data-i18n: [{ context: null, text, line }], in its order. */
export function scanHtml(text) {
  const found = [], n = text.length;
  // the opening tag at i, or null: { name, attrs, end (after its >), closed (nothing in it) }
  const tagAt = (i) => {
    const name = /^<([A-Za-z][\w-]*)/.exec(text.slice(i, i + 40));
    if (!name) return null;
    const attrs = new Map();
    i += name[0].length;
    for (;;) {   // its attributes, to the > that ends the tag (one inside a quoted value does not)
      while (i < n && /[\s/]/.test(text[i])) i += 1;
      if (i >= n || text[i] === ">") break;
      const a = /^[^\s=>/]+/.exec(text.slice(i, i + 200));
      if (!a) { i += 1; continue; }
      i += a[0].length;
      let value = "";
      if (text[i] === "=") {
        const q = text[i + 1];
        if (q === '"' || q === "'") { const end = text.indexOf(q, i + 2); value = text.slice(i + 2, end); i = end + 1; }
        else { const v = /^[^\s>]*/.exec(text.slice(i + 1, i + 400))[0]; value = v; i += 1 + v.length; }
      }
      attrs.set(a[0].toLowerCase(), value);
    }
    const tag = name[1].toLowerCase();
    return { name: tag, attrs, end: i + 1, closed: VOID.has(tag) || text[i - 1] === "/" };
  };
  // what an element says, from after its opening tag: its text, an element in it as %1, %2 ...; "" where it has only elements
  const saysFrom = (i) => {
    let said = "", depth = 0, at = 0;
    for (;;) {
      const next = text.indexOf("<", i);
      if (next === -1) break;
      if (depth === 0) said += text.slice(i, next);
      if (text.startsWith("<!--", next)) { const end = text.indexOf("-->", next); if (end === -1) break; i = end + 3; continue; }
      if (text[next + 1] === "/") { if (depth === 0) break; depth -= 1; i = text.indexOf(">", next) + 1; continue; }
      const tag = tagAt(next);
      if (!tag) { if (depth === 0) said += "<"; i = next + 1; continue; }
      if (depth === 0) said += `%${(at += 1)}`;
      if (!tag.closed) depth += 1;
      i = tag.end;
    }
    said = decode(said).replace(/\s+/g, " ").trim();
    return /[^\s%\d]/.test(said) ? said : "";
  };
  let i = 0;
  while ((i = text.indexOf("<", i)) !== -1) {
    if (text.startsWith("<!--", i)) { const end = text.indexOf("-->", i); if (end === -1) break; i = end + 3; continue; }
    const tag = tagAt(i), line = lineAt(text, i);
    if (!tag) { i += 1; continue; }
    i = tag.end;
    if (tag.name === "script" || tag.name === "style") { const end = text.toLowerCase().indexOf(`</${tag.name}`, i); if (end === -1) break; i = end; continue; }
    if (!tag.attrs.has("data-i18n")) continue;
    for (const a of HTML_ATTRS) { const v = decode(tag.attrs.get(a) ?? ""); if (v) found.push({ context: null, text: v, line }); }
    const said = tag.closed ? "" : saysFrom(i);
    if (said) found.push({ context: null, text: said, line });
  }
  return found;
}
