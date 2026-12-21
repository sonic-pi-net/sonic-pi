// SPDX-License-Identifier: AGPL-3.0-or-later
// The app's translations as files (lang/): the template every language starts from, sonic-pi.pot, and a language's
// own, sonic-pi-<code>.po, its code as a browser gives it (pt-BR, zh-Hans). Read by Weblate, where the translating is
// done (TRANSLATION.md), and by the build (scripts/build-lang.mjs).
import fs from "node:fs";
import path from "node:path";
import { parsePo, writePo, keyOf } from "./po.mjs";
import { scanJs, scanHtml } from "./tr-scan.mjs";

export const langDir = (root) => path.join(root, "lang");
export const potFile = (root) => path.join(langDir(root), "sonic-pi.pot");
const NAME = /^sonic-pi-([A-Za-z0-9-]+)\.po$/;

/** The languages there are files for: [{ code, file }], by code. */
export const languageFiles = (root) => (fs.existsSync(langDir(root)) ? fs.readdirSync(langDir(root)) : [])
  .map((f) => ({ code: NAME.exec(f)?.[1], file: path.join(langDir(root), f) })).filter((l) => l.code).sort((a, b) => a.code.localeCompare(b.code));
export const poFile = (root, code) => path.join(langDir(root), `sonic-pi-${code}.po`);
export const readPo = (file) => parsePo(fs.readFileSync(file, "utf8"));

const walk = (dir) => fs.readdirSync(dir, { withFileTypes: true }).sort((a, b) => a.name.localeCompare(b.name))
  .flatMap((e) => (e.isDirectory() ? walk(path.join(dir, e.name)) : [path.join(dir, e.name)]));

/** The template, from the app's source as it is: every marked text once, in the order met (the page, then the modules by name), with the files it is in. */
export function template(root) {
  const src = path.join(root, "app/src"), byKey = new Map();
  const add = (file, found) => {
    const ref = path.relative(root, file).split(path.sep).join("/");
    for (const m of found) {
      const key = keyOf(m.context, m.text);
      const e = byKey.get(key) ?? { msgctxt: m.context, msgid: m.text, plural: null, msgstr: "", msgstrs: [], fuzzy: false, refs: [], notes: [], comments: [], flags: [] };
      if (!e.refs.includes(ref)) e.refs.push(ref);
      if (m.plural) e.plural = m.plural;
      byKey.set(key, e);
    }
  };
  const files = walk(src);
  for (const f of files.filter((f) => f.endsWith(".html"))) add(f, scanHtml(fs.readFileSync(f, "utf8")));
  for (const f of files.filter((f) => f.endsWith(".js"))) add(f, scanJs(fs.readFileSync(f, "utf8"), path.relative(root, f)));
  const header = ["Project-Id-Version: Sonic Pi", "Report-Msgid-Bugs-To: https://github.com/sonic-pi-net/sonic-pi/issues", "MIME-Version: 1.0", "Content-Type: text/plain; charset=UTF-8", "Content-Transfer-Encoding: 8bit", ""].join("\n");
  const headerComments = ["# The Sonic Pi app's texts, to translate.", "# This file is distributed under the same license as the Sonic Pi package.", "# Written by scripts/gen-pot.mjs from app/src: do not edit it.", "# Read TRANSLATION.md for more information."];
  return { header, headerComments, entries: [...byKey.values()] };
}

// How many forms of a counted text a language has, and which a count takes, as gettext's own list and Weblate have them
const RULES = {
  one: "nplurals=1; plural=0;",
  two: "nplurals=2; plural=n != 1;",
  french: "nplurals=2; plural=n > 1;",
  slavic: "nplurals=3; plural=n%10==1 && n%100!=11 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2;",
  czech: "nplurals=3; plural=(n==1) ? 0 : (n>=2 && n<=4) ? 1 : 2;",
  polish: "nplurals=3; plural=n==1 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2;",
  romanian: "nplurals=3; plural=n==1 ? 0 : (n==0 || (n%100 > 0 && n%100 < 20)) ? 1 : 2;",
  latvian: "nplurals=3; plural=n%10==0 || (n%100>=11 && n%100<=19) ? 0 : n%10==1 && n%100!=11 ? 1 : 2;",
  slovenian: "nplurals=4; plural=n%100==1 ? 0 : n%100==2 ? 1 : n%100==3 || n%100==4 ? 2 : 3;",
  irish: "nplurals=5; plural=n==1 ? 0 : n==2 ? 1 : (n>2 && n<7) ? 2 : (n>6 && n<11) ? 3 : 4;",
  gaelic: "nplurals=4; plural=(n==1 || n==11) ? 0 : (n==2 || n==12) ? 1 : (n > 2 && n < 20) ? 2 : 3;",
  arabic: "nplurals=6; plural=n==0 ? 0 : n==1 ? 1 : n==2 ? 2 : n%100>=3 && n%100<=10 ? 3 : n%100>=11 ? 4 : 5;",
  icelandic: "nplurals=2; plural=n % 10 != 1 || n % 100 == 11;",
};
const RULE_OF = { id: "one", ja: "one", ko: "one", th: "one", vi: "one", zh: "one", fr: "french", "pt-BR": "french", hy: "french", hi: "french", bn: "french", fa: "french", si: "french", bs: "slavic", hr: "slavic", ru: "slavic", uk: "slavic", cs: "czech", sk: "czech", pl: "polish", ro: "romanian", lv: "latvian", sl: "slovenian", ga: "irish", gd: "gaelic", ar: "arabic", is: "icelandic" };
const pluralForms = (code) => RULES[RULE_OF[code] ?? RULE_OF[code.split("-")[0]] ?? "two"];

/** A new language's header. */
export const languageHeader = (code) => ["Project-Id-Version: Sonic Pi", `Language: ${code.replace(/-/g, "_")}`, `Plural-Forms: ${pluralForms(code)}`, "MIME-Version: 1.0", "Content-Type: text/plain; charset=UTF-8", "Content-Transfer-Encoding: 8bit", ""].join("\n");
export const LANGUAGE_COMMENTS = ["# This file is distributed under the same license as the Sonic Pi package.", "# Do not edit this file, use Weblate instead.", "# Read TRANSLATION.md for more information."];
export { writePo };
