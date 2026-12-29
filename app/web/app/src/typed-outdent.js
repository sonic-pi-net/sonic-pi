// SPDX-License-Identifier: AGPL-3.0-or-later
// A line that leaves its block (end, else, }, …) moved out to the block's own depth as its word is typed, whatever typed it:
// a keyboard, a phone's, the code keyboard (keyboard.js), a completion. And an end typed where the block's own is next (the
// one Return wrote, editor.js newlineAndIndent) takes that one's place. The editor's and the cards'.
import { EditorState, StateEffect, StateField } from "@codemirror/state";
import { outdentOf, unended, UNIT } from "./indent.js";

// The line up to the caret: one of the words just finished, or one with a letter more, which is another word (end_note).
// Not `in`: it is far more often the start of in_thread. Return moves that one (editor.js newlineAndIndent)
const WORD = String.raw`^\s*(?:end|else|elsif|when|rescue|ensure`;
const FINISHED = new RegExp(String.raw`${WORD}|\})$`), GONE_ON = new RegExp(String.raw`${WORD})\w$`);

// The end a typed one has just replaced: { at, text }, the caret then and what was taken out after it. It is put back if the
// next letter makes the typed one another word, and forgotten at any other change
const replaced = StateEffect.define();
const replacedField = StateField.define({
  create: () => null,
  update: (was, tr) => tr.effects.find((e) => e.is(replaced))?.value ?? (tr.docChanged || tr.selection ? null : was),
});

/** The room from the end of `line`, an end just typed to sit `lead` in, to the end of the block's own, when that is the next
 *  line of code: null when there is no end too many, or the next is another block's. */
function ownEnd(doc, line, lead) {
  const word = line.text.trim();
  if ((word !== "end" && word !== "}") || unended(doc.toString().split("\n")) >= 0) return null;
  for (let n = line.number + 1; n <= doc.lines; n++) {
    const next = doc.line(n);
    if (next.text.trim() === "") continue;
    return next.text.trimEnd() === lead + word ? { from: line.to, to: next.to } : null;
  }
  return null;
}

const outdent = EditorState.transactionFilter.of((tr) => {
  if (!tr.docChanged || !(tr.isUserEvent("input.type") || tr.isUserEvent("input.complete"))) return tr;
  const { head, empty } = tr.newSelection.main;
  if (!empty) return tr;
  const doc = tr.newDoc, line = doc.lineAt(head), typed = line.text.slice(0, head - line.from);
  if (/^\w/.test(line.text.slice(head - line.from))) return tr;   // in the middle of a word
  const above = () => (line.number === 1 ? [] : doc.sliceString(0, line.from - 1).split("\n"));
  if (FINISHED.test(typed)) {
    const by = outdentOf([...above(), typed]), own = ownEnd(doc, line, typed.match(/^\s*/)[0].slice(by));
    if (!by && !own) return tr;
    return [tr, { changes: [{ from: line.from, to: line.from + by }, ...(own ? [own] : [])], effects: own ? replaced.of({ at: head - by, text: doc.sliceString(own.from, own.to) }) : [], sequential: true }];
  }
  if (!GONE_ON.test(typed)) return tr;
  // back where it was, if it is where the word before this letter had it: that far further in, it would be moved out
  const back = outdentOf([...above(), UNIT + typed.slice(0, -1)]) > 0, own = tr.startState.field(replacedField);
  const changes = [...(back ? [{ from: line.from, insert: UNIT }] : []), ...(own?.at === head - 1 ? [{ from: line.to, insert: own.text }] : [])];
  // the caret before what is put back, not after it
  return changes.length ? [tr, { changes, selection: { anchor: head + (back ? UNIT.length : 0) }, sequential: true }] : tr;
});

export const typedOutdent = [replacedField, outdent];
