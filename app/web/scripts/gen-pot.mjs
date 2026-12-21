#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The app's texts to translate, collected from its source (app/src/i18n.js: tr, trc and a page's data-i18n) into
// lang/sonic-pi.pot, the template the translators' files are made from. What Qt's lupdate did for native's .ts files.
//
//   node scripts/gen-pot.mjs            # write lang/sonic-pi.pot
//   node scripts/gen-pot.mjs --check    # fail if it is not what the source says
//   node scripts/gen-pot.mjs --update   # and bring every lang/sonic-pi-<code>.po up to it (as msgmerge: lock
//                                       # the project on Weblate first, TRANSLATION-WORKFLOW.md)
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { mergePo, isDone } from "./lib/po.mjs";
import { template, potFile, languageFiles, readPo, writePo, langDir } from "./lib/lang.mjs";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const pot = template(ROOT), text = writePo(pot), file = potFile(ROOT);

if (process.argv.includes("--check")) {
  const had = fs.existsSync(file) ? fs.readFileSync(file, "utf8") : "";
  if (had !== text) { console.error("lang/sonic-pi.pot is not what app/src says: run node scripts/gen-pot.mjs"); process.exit(1); }
  console.log(`lang/sonic-pi.pot: ${pot.entries.length} texts, as the source has them`);
} else {
  fs.mkdirSync(langDir(ROOT), { recursive: true });
  fs.writeFileSync(file, text);
  console.log(`lang/sonic-pi.pot: ${pot.entries.length} texts`);
  if (process.argv.includes("--update")) {
    for (const { code, file: po } of languageFiles(ROOT)) {
      const merged = mergePo(readPo(po), pot);
      fs.writeFileSync(po, writePo(merged));
      console.log(`  ${code}: ${merged.entries.filter(isDone).length} of ${merged.entries.length}`);
    }
  }
}
