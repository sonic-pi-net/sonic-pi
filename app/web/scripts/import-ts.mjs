#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// Native Sonic Pi v5's translations brought to the app: each of the Qt GUI's files (app/gui/lang/sonic-pi_<code>.ts)
// read, and what it has for a text the app also has, word for word, put in the app's own file for that language
// (lang/sonic-pi-<code>.po). One that differs only in its capitals, spacing or last full stop is brought too, to be looked at. A translation v5 had as finished is one here; one it had as unfinished (the ones made by
// machine, August 2026, waiting for a person to check them) needs a look here too ("fuzzy"). A translation the app's
// file already has is kept: this fills gaps only, so it can be run again as more of the app's texts are marked.
//
//   node scripts/import-ts.mjs [the .ts files' folder]     # ../gui/lang unless said
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { mergePo, isDone } from "./lib/po.mjs";
import { potFile, poFile, readPo, writePo, languageHeader, LANGUAGE_COMMENTS } from "./lib/lang.mjs";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const FROM = path.resolve(process.argv[2] ?? path.join(ROOT, "../gui/lang"));

// v5's names for its languages as the app's (a browser's): the two Chinese by how they are written. Its "zh" is
// Simplified, and fills what zh-Hans lacks. en_US is the English the texts are already in.
const CODES = { zh_TW: "zh-Hant", zh_HK: "zh-Hant-HK", zh: "zh-Hans", "ca@valencia": "ca-valencia", en_US: null };
const codeOf = (name) => (name in CODES ? CODES[name] : name.replace(/_/g, "-"));

const ENT = { amp: "&", lt: "<", gt: ">", quot: '"', apos: "'" };
const decode = (s) => s.replace(/&(#x[0-9a-fA-F]+|#\d+|\w+);/g, (all, e) => (e[0] === "#" ? String.fromCodePoint(e[1] === "x" ? parseInt(e.slice(2), 16) : Number(e.slice(1))) : ENT[e] ?? all));
const values = (s) => (s.match(/%\d/g) ?? []).sort().join();
const plain = (s) => s.toLowerCase().replace(/\s+/g, " ").replace(/[.…:]+$/, "").trim();
/** A .ts file's translations: source text -> { text, finished }, a finished one kept over an unfinished of the same text. */
export function readTs(xml) {
  const out = new Map();
  for (const m of xml.matchAll(/<message[^>]*>([\s\S]*?)<\/message>/g)) {
    const source = /<source>([\s\S]*?)<\/source>/.exec(m[1]), tr = /<translation([^>]*)>([\s\S]*?)<\/translation>/.exec(m[1]);
    if (!source || !tr || !tr[2] || /type="(obsolete|vanished)"/.test(tr[1])) continue;
    const got = { text: decode(tr[2]), finished: !/type="unfinished"/.test(tr[1]) }, had = out.get(decode(source[1]));
    if (!had || (got.finished && !had.finished)) out.set(decode(source[1]), got);
  }
  return out;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const pot = readPo(potFile(ROOT));
  const byCode = new Map();
  for (const f of fs.readdirSync(FROM).filter((f) => /^sonic-pi_.+\.ts$/.test(f)).sort()) {
    const code = codeOf(f.replace(/^sonic-pi_|\.ts$/g, ""));
    if (!code) continue;
    const got = readTs(fs.readFileSync(path.join(FROM, f), "utf8"));
    const into = byCode.get(code) ?? new Map();
    // two of v5's files for one language (zh and zh-Hans): the one named as the app names it first, the other for what it lacks
    const own = f === `sonic-pi_${code}.ts`;
    for (const [k, v] of got) { const had = into.get(k); if (!had || own || (v.finished && !had.finished)) into.set(k, v); }
    byCode.set(code, into);
  }
  let total = 0;
  for (const [code, ts] of [...byCode].sort()) {
    const file = poFile(ROOT, code);
    const po = mergePo(fs.existsSync(file) ? readPo(file) : { header: languageHeader(code), headerComments: LANGUAGE_COMMENTS, entries: [] }, pot);
    let filled = 0;
    const loose = new Map([...ts].map(([k, v]) => [plain(k), v]));
    for (const e of po.entries) {
      if (e.msgstr || e.msgctxt || e.plural) continue;   // a text with a context, or with forms for a count, is the app's own: v5 had no such
      // word for word, or else the same words but for their capitals, spacing and last full stop: that one needs a look
      const t = ts.get(e.msgid), near = t ? null : loose.get(plain(e.msgid));
      if (!t && !near) continue;
      if (values((t ?? near).text) !== values(e.msgid)) continue;   // its %1 written some other way: the value would not go in
      e.msgstr = (t ?? near).text; e.fuzzy = !t || !t.finished; filled += 1;
    }
    const have = po.entries.filter(isDone).length;
    if (!have) continue;   // nothing of this language's carries over: no file until someone translates into it
    fs.writeFileSync(file, writePo(po));
    total += filled;
    console.log(`${code.padEnd(12)} ${String(have).padStart(4)} of ${po.entries.length} (${po.entries.filter((e) => isDone(e) && !e.fuzzy).length} finished)${filled ? `, ${filled} from v5 now` : ""}`);
  }
  console.log(`${total} translations brought from ${path.relative(ROOT, FROM)}`);
}
