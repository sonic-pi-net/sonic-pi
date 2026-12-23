// SPDX-License-Identifier: AGPL-3.0-or-later
// How a line of code wraps in a card (src/hang.js): the column its later rows start at, and what stays on one row.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { hangColumn, keepSpans } from "../src/hang.js";
import { siteExamples } from "../../scripts/lib/examples.mjs";

test("a call's rows start under its first argument", () => {
  assert.equal(hangColumn("sample :loop_amen, onset: 2, rate: 0.5"), 7);
  assert.equal(hangColumn("    s = synth [:bnoise, :cnoise].choose, amp: 1"), 14);
  assert.equal(hangColumn("  play (knit :c2, 2).look, release: 0"), 7);
  assert.equal(hangColumn("with_fx :echo, phase: 0.75 do"), 8);
  assert.equal(hangColumn('    note, velocity = sync "/midi:daw:1/note_on"'), 26);
  assert.equal(hangColumn("  midi notes.choose, sustain: 0.1 if spread(5, 16).tick"), 7);
  assert.equal(hangColumn("    play -12, amp: 1"), 9);
});

test("a bracketed call's rows start inside its bracket", () => {
  assert.equal(hangColumn("  kicks = spread((ring 3, 5, 4), 16)"), 17);
  assert.equal(hangColumn("notes = (ring :d4, :a4, :f4)"), 14);
});

test("a list's rows start under its first element", () => {
  assert.equal(hangColumn("kick  = [1,0,0,0, 1,0,0,0, 1,0,0,0, 1,0,0,0]"), 9);
  assert.equal(hangColumn("  [:e1, :e2, :g1].each do |n|"), 3);
  assert.equal(hangColumn("    x = (1 + 2) * 3"), 9);
});

test("a comment's rows start under its first word", () => {
  assert.equal(hangColumn("# a new bar every time"), 2);
  assert.equal(hangColumn("    # two players"), 6);
  assert.equal(hangColumn("##   spaced"), 5);
});

test("a line with no argument to start under hangs two columns in from its start", () => {
  assert.equal(hangColumn("    fill = bar % 4 == 3"), 6);
  assert.equal(hangColumn("  8.times do |i|"), 4);
  assert.equal(hangColumn("in_thread do"), 2);
  assert.equal(hangColumn("      cutoff: rrand(60, 125), res: 0.9"), 8);
  assert.equal(hangColumn("  bar = tick"), 4);
  assert.equal(hangColumn("x = a + b"), 2);
  assert.equal(hangColumn("x = a - 1"), 2);
  assert.equal(hangColumn("  sample_name if playing"), 4);
  assert.equal(hangColumn("  a == b"), 4);
  assert.equal(hangColumn("end"), 2);
  assert.equal(hangColumn(""), 2);
});

test("a tab in the indent counts to the next tab stop", () => {
  assert.equal(hangColumn("\tplay 60, amp: 1"), 9);
  assert.equal(hangColumn(" \tplay 60, amp: 1"), 9);
  assert.equal(hangColumn("\tplay 60, amp: 1", 8), 13);
});

// The site's programs (its examples, scripts/lib/examples.mjs, and the pages' cards) are written the way a card wraps them: a
// call carried over lines (a line ending in a comma) goes on under its first argument.
test("every program on the site carries a call over lines under its first argument", () => {
  const WEB = path.join(path.dirname(fileURLToPath(import.meta.url)), "../..");
  const cards = siteExamples(WEB);
  const programs = [...(cards.own ?? []), ...(cards.sets ?? []).flatMap((s) => s.examples)].map((c) => [c.title, c.code]);
  const decode = (s) => s.replace(/&lt;/g, "<").replace(/&gt;/g, ">").replace(/&quot;/g, '"').replace(/&amp;/g, "&");
  for (const page of fs.readdirSync(path.join(WEB, "site/pages"))) {
    const html = fs.readFileSync(path.join(WEB, "site/pages", page), "utf8");
    for (const m of html.matchAll(/<pre class="sp-card"[^>]*data-title="([^"]*)"[^>]*><code>([\s\S]*?)<\/code><\/pre>/g)) programs.push([`${page}: ${m[1]}`, decode(m[2])]);
  }
  const code = (line) => line.replace(/\s+#.*$/, "").trimEnd();
  let carried = 0;
  for (const [title, program] of programs) {
    const lines = program.split("\n");
    for (let i = 0; i + 1 < lines.length; i++) {
      if (/^\s*#/.test(lines[i]) || !code(lines[i]).endsWith(",")) continue;
      let first = i;
      while (first > 0 && code(lines[first - 1]).endsWith(",")) first--;
      carried++;
      assert.equal(lines[i + 1].length - lines[i + 1].trimStart().length, hangColumn(lines[first]), `${title}: "${lines[i + 1].trim()}" starts under the first argument of "${lines[first].trim()}"`);
    }
  }
  assert.ok(carried > 0, "there are carried lines to hold to it");
});

const kept = (text) => keepSpans(text).map(([from, to]) => text.slice(from, to));

test("an option stays with its value, and takes its comma", () => {
  assert.deepEqual(kept("    s = synth [:bnoise, :cnoise].choose, amp: rrand(0.5, 1.5), cutoff: rrand(60, 100), pan: 0"),
    ["amp: rrand(0.5, 1.5),", "cutoff: rrand(60, 100),", "pan: 0"]);
  assert.deepEqual(kept("sample :loop_amen, onset: 2, release: 0.01"), ["onset: 2,", "release: 0.01"]);
  assert.deepEqual(kept("      cutoff: rrand(60, 125), res: 0.9"), ["cutoff: rrand(60, 125),", "res: 0.9"]);
});

test("an option inside another's value is kept too, before the one it is in", () => {
  assert.deepEqual(kept("synth :tb303, note: (scale :e1, :minor, num_octaves: 3).choose, res: 0.9"),
    ["num_octaves: 3", "note: (scale :e1, :minor, num_octaves: 3).choose,", "res: 0.9"]);
  assert.deepEqual(kept("play scale(:c4, :major, num_octaves: 2).choose"), ["num_octaves: 2"]);
});

test("a line's last option ends before a block's opening, a condition or a comment", () => {
  assert.deepEqual(kept("with_fx :wobble, phase: 2, cutoff_max: 110 do"), ["phase: 2,", "cutoff_max: 110"]);
  assert.deepEqual(kept("sample :bd_tek, amp: 2 if kicks[i]"), ["amp: 2"]);
  assert.deepEqual(kept("play 60, amp: rrand(0.3, 0.7) * 2   # louder"), ["amp: rrand(0.3, 0.7) * 2"]);
});

test("what is no option is no stretch: symbols, a key in a string or a comment, a sum", () => {
  assert.deepEqual(kept("play :e1, :e2"), []);
  assert.deepEqual(kept('puts "amp: 2, pan: 1"'), []);
  assert.deepEqual(kept("# amp: 2 would be louder"), []);
  assert.deepEqual(kept("x = a ? b : c"), []);
  assert.deepEqual(kept("live_loop :drums do"), []);
  assert.deepEqual(kept(""), []);
});
