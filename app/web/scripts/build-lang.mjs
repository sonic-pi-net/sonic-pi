#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The app's languages for the page: each lang/sonic-pi-<code>.po as web/data/lang/<code>.json, its translated texts
// by the English they are for (app/src/i18n.js fetches the one in use). A language with nothing translated has no
// file. Run by scripts/build-app.mjs, which also tells the app which languages there are (languagesBuilt).
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { catalogue, isDone } from "./lib/po.mjs";
import { languageFiles, readPo } from "./lib/lang.mjs";

/** Write the languages' files under `root`/web/data/lang and give [{ code, translated }]: translated the share of the app's texts the language has, 0 to 1. */
export function buildLanguages(root) {
  const out = path.join(root, "web/data/lang");
  fs.rmSync(out, { recursive: true, force: true });
  fs.mkdirSync(out, { recursive: true });
  const built = [];
  for (const { code, file } of languageFiles(root)) {
    const po = readPo(file), table = catalogue(po), have = po.entries.filter(isDone).length;
    if (!have) continue;
    fs.writeFileSync(path.join(out, `${code}.json`), JSON.stringify(table));
    built.push({ code, translated: Math.round((have / po.entries.length) * 100) / 100 });
  }
  return built;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const built = buildLanguages(path.resolve(path.dirname(fileURLToPath(import.meta.url)), ".."));
  console.log(`web/data/lang: ${built.length} languages`);
}
