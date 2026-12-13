// SPDX-License-Identifier: AGPL-3.0-or-later
// scopeLineAfter (app/src/loop-scope-place.js): the line a live loop's scope goes on after an edit. It stays on its
// line as the code is typed around it, and where the edit took its place away (the whole buffer pasted over: Sam,
// 13 Dec 2026, every scope had gone to line 1, which wrapped) it goes to its loop's header in the new code, or none.
import test from "node:test";
import assert from "node:assert/strict";
import { EditorState } from "@codemirror/state";
import { scopeLineAfter } from "../src/loop-scope-place.js";

const CODE = "live_loop :drums do\n  sleep 1\nend\n\nwith_fx :reverb do\n  live_loop :bass do\n    sleep 1\n  end\nend\n";
// where each loop's scope sits: its header line's end
const scopes = (doc) => ["drums", "bass"].map((name) => ({ name, from: doc.line(doc.toString().split("\n").findIndex((l) => l.includes(`live_loop :${name}`)) + 1).to }));
const after = (code, change) => {
  const state = EditorState.create({ doc: code }), tr = state.update({ changes: change(state) }), doc = tr.state.doc;
  return scopes(state.doc).map(({ name, from }) => ({ name, line: scopeLineAfter(tr.changes, doc, from, name)?.number ?? null }));
};

test("typing elsewhere keeps each scope on its loop's line", () => {
  assert.deepEqual(after(CODE, () => ({ from: 0, insert: "use_bpm 120\n\n" })), [{ name: "drums", line: 3 }, { name: "bass", line: 8 }]);
});

test("typing on a scope's own line keeps it there", () => {
  const at = CODE.indexOf(" do");
  assert.deepEqual(after(CODE, () => ({ from: at, insert: ", sync: :bar" })), [{ name: "drums", line: 1 }, { name: "bass", line: 6 }]);
});

test("the whole buffer pasted over: each scope goes to its loop's header in the pasted code", () => {
  const pasted = "# drums\nlive_loop :drums do\n  sample :bd_haus\n  sleep 0.5\nend\n\nwith_fx :reverb, room: 1 do\n  live_loop :bass do\n    play :e1\n    sleep 0.25\n  end\nend\n";
  assert.deepEqual(after(CODE, (s) => ({ from: 0, to: s.doc.length, insert: pasted })), [{ name: "drums", line: 2 }, { name: "bass", line: 8 }]);
});

test("pasted over with code that has no such loop: no line for its scope", () => {
  const pasted = "live_loop :drums do\n  sleep 1\nend\n";
  assert.deepEqual(after(CODE, (s) => ({ from: 0, to: s.doc.length, insert: pasted })), [{ name: "drums", line: 1 }, { name: "bass", line: null }]);
});

test("a scope's header line deleted and the loop written again lower down: it follows the loop", () => {
  const head = CODE.indexOf("live_loop :drums"), headEnd = CODE.indexOf("\n", head) + 1;
  assert.deepEqual(after(CODE, () => [{ from: head, to: headEnd }, { from: CODE.length, insert: "live_loop :drums do\n  sleep 2\nend\n" }]).find((s) => s.name === "drums"), { name: "drums", line: 9 });
});
