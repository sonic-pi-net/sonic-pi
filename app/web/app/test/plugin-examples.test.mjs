// SPDX-License-Identifier: AGPL-3.0-or-later
// The plugin page's examples are programs a reader runs as they are.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const WEB = path.join(path.dirname(fileURLToPath(import.meta.url)), "../..");
const plugin = fs.readFileSync(path.join(WEB, "site/pages/plugin.html"), "utf8");
const card = (title) => new RegExp(`<pre class="sp-card" data-title="${title}"><code>([\\s\\S]*?)</code></pre>`).exec(plugin)?.[1];

test("the Cyberpunk example's neon loop plays its notes (#3631)", () => {
  const code = card("Cyberpunk");
  assert.ok(code, "the Cyberpunk example is on the plugin page");
  assert.match(code, /play notes\[[^\n]*\], release: 0\.25, cutoff: \(line 70, 120, steps: 32\)\.mirror\.look, amp: 0\.4, on: spread\(11, 16\)\.look/, "play takes the condition as its on: opt");
  assert.doesNotMatch(code, /\bplay\b[^\n]*\bif spread\(11, 16\)\.look/, "no trailing if modifier on play");
});
