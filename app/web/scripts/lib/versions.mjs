// SPDX-License-Identifier: AGPL-3.0-or-later
// Reads what the build passes to the page to say which web build it is: the version in package.json, of which the
// page shows the major (the generation of Sonic Pi: the same number as the plugin's), and the date and short hash
// of the commit it was built from, which is what tells one publish of the site from another. app/src/versions.js
// formats them. The repository's VERSION file is the desktop app's and is not read here.
import fs from "node:fs";
import path from "node:path";
import { execFileSync } from "node:child_process";

/** Returns { version, build } for the app under ROOT (app/web). Throws when package.json's version is not of the
 * form 6.0.0. `build` is "" when ROOT is not in a git checkout. */
export function pageVersions(ROOT) {
  const file = path.join(ROOT, "package.json");
  const version = JSON.parse(fs.readFileSync(file, "utf8")).version;
  if (!/^\d+\.\d+\.\d+$/.test(version ?? "")) throw new Error(`"version" in ${file} is ${JSON.stringify(version)}: expecting something of the form 6.0.0`);
  let build = "";
  try { build = execFileSync("git", ["-C", ROOT, "log", "-1", "--format=%cs %h"], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim(); } catch {}
  return { version, build };
}
