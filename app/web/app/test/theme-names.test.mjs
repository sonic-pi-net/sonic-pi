// SPDX-License-Identifier: AGPL-3.0-or-later
// The colour schemes come from native's source (scripts/gen-themes.mjs), and their names are shown in the language in
// use only where theme.js marks them: a scheme native gains must be marked there too.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { SCHEME_NAMES } from "../src/theme.js";

test("every colour scheme's name is one a translator is given", () => {
  const { schemes } = JSON.parse(fs.readFileSync(new URL("../../web/theme/themes.json", import.meta.url), "utf8"));
  assert.deepEqual(Object.keys(SCHEME_NAMES).sort(), Object.values(schemes).map((s) => s.name).sort());
});
