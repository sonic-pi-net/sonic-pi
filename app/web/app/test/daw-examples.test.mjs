// SPDX-License-Identifier: AGPL-3.0-or-later
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { setsOwnTempo } from "../src/daw-examples.js";
import { siteExamples } from "../../scripts/lib/examples.mjs";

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
  const { own, sets } = siteExamples(WEB);
  const examples = [...own, ...sets.flatMap((s) => s.examples)];   // own: the home page's card
  assert.ok(examples.length > 0, "there are examples");
  for (const e of examples) assert.equal(setsOwnTempo(e.code), false, `${e.title} sets no tempo`);
});

test("a piece of Sonic Pi's own is on the site by name, read from etc/examples: there is no second copy to fall behind", () => {
  const pieces = new Map(fs.readdirSync(EXAMPLES, { recursive: true }).filter((f) => f.endsWith(".rb")).map((f) => [path.basename(f, ".rb"), fs.readFileSync(path.join(EXAMPLES, f), "utf8")]));
  const { sets } = JSON.parse(fs.readFileSync(path.join(WEB, "site/data/example-cards.json"), "utf8")), named = sets.flatMap((s) => s.examples);
  assert.ok(named.some((e) => typeof e === "string"), "some are named");
  for (const e of named) if (typeof e !== "string") assert.ok(!pieces.has(e.key), `${e.key} is in etc/examples: name it, and leave its code there`);
  for (const e of siteExamples(WEB).sets.flatMap((s) => s.examples)) if (pieces.has(e.key)) assert.equal(e.code, pieces.get(e.key));
});

// A piece that sets its tempo part way in leaves the rest of it at the tempo code starts at: Sonic Dreams' drums and
// synths played at twice their speed from the day that went from 60 bpm to 120 (desktop 5.1)
test("a piece in etc/examples that sets a tempo sets it for the whole of itself, before anything plays", () => {
  for (const f of fs.readdirSync(EXAMPLES, { recursive: true }).filter((f) => f.endsWith(".rb"))) {
    const code = fs.readFileSync(path.join(EXAMPLES, f), "utf8");
    if (setsOwnTempo(code)) assert.match(code, /^(?:(?:#.*|use_debug .*|use_random_seed .*|load_samples? .*|)\n)*use_(?:sample_)?bpm /, f);
  }
});
