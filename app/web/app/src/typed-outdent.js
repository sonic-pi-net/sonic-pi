// SPDX-License-Identifier: AGPL-3.0-or-later
// A line that leaves its block (end, else, }, …) moved out to the block's own depth as its word is typed, whatever typed it:
// a keyboard, a phone's, the code keyboard (keyboard.js), a completion. The editor's and the cards'.
import { EditorState } from "@codemirror/state";
import { outdentOf, UNIT } from "./indent.js";

// The line up to the caret: one of the words just finished, or one with a letter more, which is another word (end_note).
// Not `in`: it is far more often the start of in_thread. Return moves that one (editor.js newlineAndIndent)
const WORD = String.raw`^\s*(?:end|else|elsif|when|rescue|ensure`;
const FINISHED = new RegExp(String.raw`${WORD}|\})$`), GONE_ON = new RegExp(String.raw`${WORD})\w$`);

const above = (doc, line) => (line.number === 1 ? [] : doc.sliceString(0, line.from - 1).split("\n"));

export const typedOutdent = EditorState.transactionFilter.of((tr) => {
  if (!tr.docChanged || !(tr.isUserEvent("input.type") || tr.isUserEvent("input.complete"))) return tr;
  const { head, empty } = tr.newSelection.main;
  if (!empty) return tr;
  const line = tr.newDoc.lineAt(head), typed = line.text.slice(0, head - line.from);
  if (/^\w/.test(line.text.slice(head - line.from))) return tr;   // in the middle of a word
  if (FINISHED.test(typed)) {
    const by = outdentOf([...above(tr.newDoc, line), typed]);
    return by ? [tr, { changes: { from: line.from, to: line.from + by }, sequential: true }] : tr;
  }
  if (!GONE_ON.test(typed)) return tr;
  // back where it was, if it is where the word before this letter had it: that far further in, it would be moved out
  const was = typed.slice(0, -1);
  return outdentOf([...above(tr.newDoc, line), UNIT + was]) ? [tr, { changes: { from: line.from, insert: UNIT }, sequential: true }] : tr;
});
