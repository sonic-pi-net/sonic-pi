// SPDX-License-Identifier: AGPL-3.0-or-later
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { paths } from "../src/icons.js";

const read = (p) => fs.readFileSync(new URL(p, import.meta.url), "utf8");

// The preferences' tabs (main.js PREF_TABS) and the theme menu's switches name their icons. An icon icons.js lacks
// throws as the panel is built, and everything after it is left out: "Show block guides" did, 13 Dec 2026.
test("every icon the preferences and the theme menu name is one icons.js has", () => {
  const src = read("../src/main.js");
  const tabs = [...(src.match(/^const PREF_TABS = (.*);$/m)?.[1] ?? "").matchAll(/\["\w+", tr\("[^"]+"\), "([\w-]+)"\]/g)].map((m) => m[1]);
  assert.equal(tabs.length, 7, `the tabs' icons were found: ${tabs}`);
  const rows = ["pref-monochrome", "pref-invert"];
  for (const n of rows) assert.ok(src.includes(`"${n}"`), `main.js names ${n}`);
  const missing = [...tabs, ...rows].filter((n) => { try { paths(n); return false; } catch { return true; } });
  assert.deepEqual(missing, []);
});
