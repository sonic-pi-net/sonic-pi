// SPDX-License-Identifier: AGPL-3.0-or-later
// Errors as Sonic Pi explains them (src/friendly.js): the block a missing end belongs to.
import { test } from "node:test";
import assert from "node:assert/strict";
import { explainRecord } from "../src/friendly.js";

const missingEnd = (firstLine) => {
  const code = `${firstLine}\n  live_loop :bleeps do\n    play 60\n    sleep 0.25\n  end\n`;
  const r = { kind: "error", class: "SyntaxError", line: -1, message: "file run-1 line 6:1: syntax error, unexpected end-of-input" };
  return explainRecord(r, { code });
};

test("a block with no end is named, with the end to add", () => {
  const e = missingEnd("with_fx :reverb, mix: 0.24 do");
  assert.equal(e.headline, "`with_fx :reverb, mix: 0.24` on line 1 has no `end` to finish it.");
  assert.deepEqual([e.line, e.from, e.to], [1, 27, 29]);
  assert.deepEqual(e.fix, { line: 5, from: 5, to: 5, insert: "\nend", label: "Add `end` after line 5" });
});

test("a do straight after a number is a block's do, as Ruby reads it", () => {
  const e = missingEnd("with_fx :reverb, mix: 0.24do");
  assert.equal(e.headline, "`with_fx :reverb, mix: 0.24` on line 1 has no `end` to finish it.");
  assert.deepEqual([e.line, e.from, e.to], [1, 26, 28]);
  assert.deepEqual(e.fix, { line: 5, from: 5, to: 5, insert: "\nend", label: "Add `end` after line 5" });
});

test("when the ends are counted, a do straight after a number counts as one with a space before it", () => {
  const explain = (d) => {
    const code = `with_fx :reverb, mix: 0.24${d}\n  live_loop :bleeps do\n    play 60\nend\n`;
    const r = { kind: "error", class: "SyntaxError", line: -1, message: "file run-1 line 5:1: syntax error, unexpected end-of-input" };
    return explainRecord(r, { code });
  };
  const spaced = explain(" do"), joined = explain("do");
  assert.equal(spaced.headline, "`with_fx :reverb, mix: 0.24` on line 1 has no `end` to finish it.");
  assert.equal(joined.headline, spaced.headline);
  assert.deepEqual(joined.fix, spaced.fix);
});
