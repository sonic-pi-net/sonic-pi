// SPDX-License-Identifier: AGPL-3.0-or-later
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { setsOwnTempo } from "../src/daw-examples.js";

const WEB = path.join(path.dirname(fileURLToPath(import.meta.url)), "../.."), EXAMPLES = path.join(WEB, "../../etc/examples");

test("setsOwnTempo() is true for a tempo the program names, and false for the host's", () => {
  assert.equal(setsOwnTempo("use_bpm 120\nplay 60\n"), true);
  assert.equal(setsOwnTempo("live_loop :a do\n  use_bpm(90)\n  sleep 1\nend\n"), true);
  assert.equal(setsOwnTempo("use_sample_bpm :loop_amen\n"), true);
  assert.equal(setsOwnTempo("with_bpm 60 do\n  play 60\nend\n"), true);
  assert.equal(setsOwnTempo("use_bpm :link\nplay 60\n"), false);
  assert.equal(setsOwnTempo("# use_bpm 120 would fight the host\nplay 60   # not use_bpm 90\n"), false);
  assert.equal(setsOwnTempo("puts current_bpm\nuse_bpm_mul 2\nlive_loop :a do\n  play 60\n  sleep 0.5\nend\n"), false);
});

test("every example on the site takes the tempo it is played at", () => {
  const { own, sets } = JSON.parse(fs.readFileSync(path.join(WEB, "site/data/example-cards.json"), "utf8"));
  const examples = [...own, ...sets.flatMap((s) => s.examples)];   // own: the home page's card
  assert.ok(examples.length > 0, "there are examples");
  for (const e of examples) assert.equal(setsOwnTempo(e.code), false, `${e.title} sets no tempo`);
});
