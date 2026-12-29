// SPDX-License-Identifier: AGPL-3.0-or-later
// A line that ends its block moved out as it is typed (src/typed-outdent.js).
import { test } from "node:test";
import assert from "node:assert/strict";
import { EditorState } from "@codemirror/state";
import { history, undo } from "@codemirror/commands";
import { typedOutdent } from "../src/typed-outdent.js";

const open = (doc) => EditorState.create({ doc, selection: { anchor: doc.length }, extensions: [typedOutdent, history()] });
/** `text` typed a letter at a time, as a keyboard's input is told. */
const type = (state, text, userEvent = "input.type") => [...text].reduce((s, c) => s.update({ ...s.replaceSelection(c), userEvent }).state, state);
const code = (state) => state.doc.toString();
const LOOP = "live_loop :foo do\n  sleep 1\n  ";

test("end goes out to its block's depth as its last letter is typed, the caret after it", () => {
  assert.equal(code(type(open(LOOP), "en")), LOOP + "en");
  const state = type(open(LOOP), "end");
  assert.equal(code(state), "live_loop :foo do\n  sleep 1\nend");
  assert.equal(state.selection.main.head, state.doc.length);
});

test("a phone's keyboard, and a completion, do the same", () => {
  assert.equal(code(type(open(LOOP), "end", "input.type.compose")), "live_loop :foo do\n  sleep 1\nend");
  const s = open(LOOP);
  assert.equal(code(s.update({ ...s.replaceSelection("end"), userEvent: "input.complete" }).state), "live_loop :foo do\n  sleep 1\nend");
});

test("an inner end goes to the inner block's depth, and else to its if's", () => {
  assert.equal(code(type(open("live_loop :a do\n  4.times do\n    play 60\n    "), "end")), "live_loop :a do\n  4.times do\n    play 60\n  end");
  assert.equal(code(type(open("if one_in(2)\n  play 60\n  "), "else")), "if one_in(2)\n  play 60\nelse");
  assert.equal(code(type(open("4.times {\n  play 60\n  "), "}")), "4.times {\n  play 60\n}");
});

test("a longer word that starts with one of them ends up where it was", () => {
  for (const word of ["end_note = 60", "elsewhere", "whenever", "in_thread do"]) assert.equal(code(type(open(LOOP), word)), LOOP + word);
  assert.equal(code(type(open("play 60\n"), "end_note = 60")), "play 60\nend_note = 60");
});

test("code laid out by hand, a paste and a word inside another are left as they are", () => {
  const by = "live_loop :foo do\n      sleep 1\n      ";
  assert.equal(code(type(open(by), "end")), by + "end");
  const s = open(LOOP);
  assert.equal(code(s.update({ ...s.replaceSelection("end"), userEvent: "input.paste" }).state), LOOP + "end");
  const mid = EditorState.create({ doc: LOOP + "ending", selection: { anchor: LOOP.length + 2 }, extensions: [typedOutdent] });
  assert.equal(code(mid.update({ changes: { from: LOOP.length + 2, insert: "d" }, selection: { anchor: LOOP.length + 3 }, userEvent: "input.type" }).state), LOOP + "endding");
});

test("an undo takes the move back with the word", () => {
  let state = type(open(LOOP), "end");
  undo({ state, dispatch: (tr) => { state = tr.state; } });
  assert.equal(code(state), LOOP);
});

/** `state` with the caret at the `|` in `text`. */
const at = (text) => EditorState.create({ doc: text.replace("|", ""), selection: { anchor: text.indexOf("|") }, extensions: [typedOutdent, history()] });
const shown = (state) => { const d = code(state), h = state.selection.main.head; return `${d.slice(0, h)}|${d.slice(h)}`; };

test("an end typed over the block's own takes its place, the blank lines between them gone", () => {
  assert.equal(shown(type(at("live_loop :foo do\n  sleep 1\n  |\nend\nplay 60"), "end")), "live_loop :foo do\n  sleep 1\nend|\nplay 60");
  assert.equal(shown(type(at("live_loop :foo do\n  sleep 1\n  |\n\nend"), "end")), "live_loop :foo do\n  sleep 1\nend|");
  assert.equal(shown(type(at("4.times {\n  play 60\n  |\n}"), "}")), "4.times {\n  play 60\n}|");
});

test("an inner end leaves the outer block's, wherever they are laid out", () => {
  assert.equal(shown(type(at("live_loop :a do\n  4.times do\n    play 60\n    |\nend"), "end")), "live_loop :a do\n  4.times do\n    play 60\n  end|\nend");
  assert.equal(shown(type(at("live_loop :a do\n4.times do\nplay 60\n|\nend"), "end")), "live_loop :a do\n4.times do\nplay 60\nend|\nend");
});

test("a longer word gives the block's own end back", () => {
  assert.equal(shown(type(at("live_loop :foo do\n  |\nend\nplay 60"), "end_note = 60")), "live_loop :foo do\n  end_note = 60|\nend\nplay 60");
});

test("an undo gives the block's own end back too", () => {
  let state = type(at("live_loop :foo do\n  |\nend"), "end");
  undo({ state, dispatch: (tr) => { state = tr.state; } });
  assert.equal(code(state), "live_loop :foo do\n  \nend");
});
