// SPDX-License-Identifier: AGPL-3.0-or-later
// The editor's block depths (src/indent.js): the indent level Enter and Align give each line.
import { test } from "node:test";
import assert from "node:assert/strict";
import { blockIndents, dedents, outdentOf } from "../src/indent.js";

const indentsOf = (code) => blockIndents(code.split("\n")).indents;

test("a do block indents its lines", () => {
  assert.deepEqual(indentsOf("live_loop :bleeps do\n  play 60\n  sleep 1\nend"), [0, 1, 1, 0]);
});

test("a do straight after a number opens a block, as Ruby reads it", () => {
  const code = [
    "with_fx :reverb, mix: 0.24do",
    "live_loop :bleeps do",
    "play 60",
    "end",
    "end",
  ].join("\n");
  assert.deepEqual(indentsOf(code), [0, 1, 2, 1, 0]);
  assert.deepEqual(indentsOf("4.times do\nplay 60\nend"), [0, 1, 0]);
  assert.deepEqual(indentsOf("with_fx :echo, phase: 1do\nplay 60\nend"), [0, 1, 0]);
  assert.deepEqual(indentsOf("with_fx :echo, phase: 1e-1do |fx|\nplay 60\nend"), [0, 1, 0]);
  assert.deepEqual(indentsOf("with_fx :echo, max_phase: 1_000do\nplay 60\nend"), [0, 1, 0]);
});

test("a name that ends in do opens nothing", () => {
  assert.deepEqual(indentsOf("x = undo\nplay 60"), [0, 0]);
  assert.deepEqual(indentsOf("x = step2do\nplay 60"), [0, 0]);
});

test("do inside a string or a comment opens nothing", () => {
  assert.deepEqual(indentsOf('puts "what to do"\nplay 60'), [0, 0]);
  assert.deepEqual(indentsOf("play 60 # then do\nplay 62"), [0, 0]);
});

test("a line that leaves a block is told from one that does not", () => {
  assert.equal(dedents("  end"), true);
  assert.equal(dedents("else"), true);
  assert.equal(dedents("play 60"), false);
});

test("a line that ends its block loses a level when it is at the depth of the lines in it, and only then", () => {
  assert.equal(outdentOf(["live_loop :foo do", "  sleep 1", "  end"]), 2);
  assert.equal(outdentOf(["live_loop :foo do", "  sleep 1", "end"]), 0);
  assert.equal(outdentOf(["live_loop :foo do", "  sleep 1"]), 0);
  assert.equal(outdentOf(["live_loop :foo do", "      sleep 1", "      end"]), 0);
  assert.equal(outdentOf(["  end"]), 0);
});
