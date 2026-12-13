// SPDX-License-Identifier: AGPL-3.0-or-later
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { paths } from "../src/icons.js";

const read = (p) => fs.readFileSync(new URL(p, import.meta.url), "utf8");

// A preference's row names its icon (main.js toggle's glyph, and the rows like it). An icon icons.js lacks throws as
// the panel is built, and every row after it is left out: "Show block guides" did, 13 Dec 2026.
test("every icon the preferences name is one icons.js has", () => {
  const src = read("../src/main.js");
  const named = [...new Set([...src.matchAll(/"(pref-[\w-]+)"/g)].map((m) => m[1]))];
  const classes = new Set([...src.matchAll(/\bel\([^()]*,\s*"(pref-[\w-]+)"\)/g)].map((m) => m[1]));   // an element's class, not an icon
  const glyphs = named.filter((n) => !classes.has(n));
  assert.ok(glyphs.length > 20, `the preferences' icons were found: ${glyphs.length}`);
  const missing = glyphs.filter((n) => { try { paths(n); return false; } catch { return true; } });
  assert.deepEqual(missing, []);
});
