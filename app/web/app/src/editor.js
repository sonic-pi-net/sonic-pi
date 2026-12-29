// SPDX-License-Identifier: AGPL-3.0-or-later
// The editor: CodeMirror 6, buffers kept in the browser, Tab accepting a
// completion — with native Sonic Pi's ten buffers, its
// highlighting (./highlight.js), its autocomplete (./completion), its Alt+M
// re-indent and its editing commands, which native's shortcuts run in
// whichever keymap the player picked (./shortcuts.js; main.js presses them
// through command()).
import { tr, trn } from "./i18n.js";
import { EditorState, Compartment, StateField, StateEffect, RangeSet, ChangeSet, MapMode } from "@codemirror/state";
import { icon, inner, paths } from "./icons.js";
import { EditorView, ViewPlugin, layer, keymap, lineNumbers, highlightActiveLine, highlightActiveLineGutter, drawSelection, Decoration, WidgetType, GutterMarker, gutterLineClass } from "@codemirror/view";
import {
  history, historyKeymap, isolateHistory, defaultKeymap, indentMore, indentLess, undo, redo, selectAll, transposeChars, moveLineUp, moveLineDown,
  cursorCharForward, cursorCharBackward, cursorLineDown, cursorLineUp, cursorLineBoundaryForward, cursorLineBoundaryBackward, cursorDocStart, cursorDocEnd, cursorGroupForward, cursorGroupBackward,
  selectCharForward, selectCharBackward, selectLineDown, selectLineUp, selectLineBoundaryForward, selectLineBoundaryBackward, selectDocStart, selectDocEnd, selectGroupForward, selectGroupBackward,
  deleteCharForward, deleteCharBackward, deleteGroupForward, deleteGroupBackward,
} from "@codemirror/commands";
import { bracketMatching, indentUnit } from "@codemirror/language";
import { blockIndents, dedents, missingEnd, outdentOf } from "./indent.js";
import { typedOutdent } from "./typed-outdent.js";
import { search, searchKeymap, highlightSelectionMatches, openSearchPanel, closeSearchPanel, findNext, findPrevious, SearchQuery, setSearchQuery, getSearchQuery } from "@codemirror/search";
import { acceptCompletion, closeCompletion, completionKeymap, completionStatus, startCompletion, selectedCompletion } from "@codemirror/autocomplete";
import { highlighting } from "./highlight.js";
import { FLASH_HOLD_MS, FLASH_FADE, codeSpan } from "./flash.js";
import { runKick } from "./run-kick.js";
import { flashFade, editorRow, blockGuides, guideBox, LINE_REF } from "./flash-fade.js";
import { selectionShapes } from "./selection-shapes.js";
import { createDueQueue } from "./due-queue.js";
import { createLitLines } from "./lit-lines.js";
import { lookSpan, lookHold, lookLight } from "./look-spans.js";
import { LOOK_TRAIL, lookLevel, lookFadeIn, lookFadeOut, newLookPatch, fillLookPatch, placeLookPatch } from "./look-fade.js";
import { completionExtensions, completionDocText, hideSlider, moveCompletion, toggleCompletionDocs, setDocsKey } from "./completion/cm.js";
import { announce, Announcement } from "./announce.js";
import { LoopScopeState, drawLoopScope, sayHeard, SWEEP_WINDOW, SWEEP_SEARCH, SCROLL_WINDOW, LOOP_SCOPE_TINT } from "./loopscope.js";
import { animateWhileShown } from "./ui/shown.js";
import { shadowFor } from "./shadow.js";
import { dropPreview } from "./drop-preview.js";
import { loopHeaderLine, scopeLineAfter } from "./loop-scope-place.js";

export const NUM_BUFFERS = 10;   // the most a set can have (workspace.js MAX_BUFFERS); each set its own number
// the first buffer on a first visit (workspace.js puts it there): a few lines that sound good and go on until they are
// stopped. Only code: what to do with it is said beside it (welcome.js), not in comments, which confuse a beginner
export const STARTER = `live_loop :dnb do
  sample :bass_dnb_f
  sample :loop_amen, beat_stretch: 4
  sleep 4
end
`;
// the starter before it said what to do in comments, in the person's language
const starter = (words) => `${words.split("\n").map((l) => `# ${l}`.trim()).join("\n")}

use_synth :pluck
play 48
play 52
play 72
`;
const FONT_KEY = "sp-font-size";
const LOG_KEY = "sp-log-smaller";
/** The log and the cues are the code's size less this many px, chosen in Preferences, never under `least`. Native's
 *  SonicPiLog has the same three (kDefaultSmaller, kMaxSmaller, kMinPointSize) at 3, 8 and 6 points, against its own
 *  code size: here the log sits further under the code by default, and can go further (28 November 2026). */
export const LOG_SMALLER = { initial: 7, max: 12, least: 6 };
/** Whether a buffer's text is free for code arriving: nothing in it, or the first visit's starter as it came. */
// (and a starter an earlier version gave, still untouched in a buffer: as free as today's; the one with comments in
// English too, from before the person chose a language)
export const FORMER_STARTERS = [starter(tr("Welcome to Sonic Pi!\n\nPress ▶ to run and hear this code.\n\nTry changing the notes\nand press ▶ again.\n\nStuck? Press Δ for help.\nHave fun!")), starter("Welcome to Sonic Pi!\n\nPress ▶ to run and hear this code.\n\nTry changing the notes\nand press ▶ again.\n\nStuck? Press Δ for help.\nHave fun!"), `# Welcome to Sonic Pi!
#
# Press ▶ to run and hear this code.
#
# Try changing cutoff to 70
# and press ▶ again.
#
# Stuck? Press Δ for help.
# Have fun!

use_synth :prophet
play 40, release: 8, cutoff: 95
`];
export const isBlankBuffer = (text) => !text.trim() || text === STARTER || FORMER_STARTERS.includes(text);


const store = {
  get: (k) => { try { return localStorage.getItem(k); } catch { return null; } },
  set: (k, v) => { try { localStorage.setItem(k, v); } catch {} },
  remove: (k) => { try { localStorage.removeItem(k); } catch {} },
};

// The caret's line's guide: a rule under the line from the code's left edge to the caret, so the eye goes from the
// line's number's block along the rule to the caret, and nothing is behind the words. One element, moved when the
// caret or the layout does; none while there is a selection.
// TRIAL: ?lead=b and ?lead=c show the other looks being weighed (style.css .sp-caret-lead); to go once one is chosen.
const LEAD_LOOK = new URLSearchParams(globalThis.location?.search ?? "").get("lead") ?? "d";
class CaretLead {
  constructor(left, top, width, height) { this.left = left; this.top = top; this.width = width; this.height = height; }
  eq(o) { return o.left === this.left && o.top === this.top && o.width === this.width && o.height === this.height; }
  draw() { const el = document.createElement("div"); el.className = "sp-caret-lead"; el.dataset.look = LEAD_LOOK; el.setAttribute("aria-hidden", "true"); return this.place(el); }
  update(el) { this.place(el); return true; }
  place(el) { Object.assign(el.style, { left: `${this.left}px`, top: `${this.top}px`, width: `${this.width}px`, height: `${this.height}px` }); return el; }
}
const caretLead = layer({
  above: false,
  class: "sp-caret-lead-layer",
  update: (u) => u.selectionSet || u.docChanged || u.geometryChanged || u.viewportChanged,
  markers(view) {
    const sel = view.state.selection.main;
    if (!sel.empty) return [];
    const at = view.coordsAtPos(sel.head, 1), block = view.lineBlockAt(sel.head);
    if (!at) return [];
    // the layer's own pixels: from the scroller's corner, scrolled with it, over the editor's scale (a pane's zoom)
    const box = view.scrollDOM.getBoundingClientRect(), code = view.contentDOM.getBoundingClientRect();
    const x = (c) => (c.left - box.left) / view.scaleX + view.scrollDOM.scrollLeft;
    const top = Math.round(block.top + view.documentPadding.top), caret = x(at);
    if (LEAD_LOOK === "d") {
      // the line's code, boxed as a lit line's is (flash-fade.js: 11px off the code each side, 3px inside the line's
      // top and bottom), and reaching to the caret where that is past the code. The place given is the box's inside,
      // 2px in from that: its edge is drawn outwards from there (style.css), so its width leaves the code's room, and
      // over a lit line it covers the lit shape's edge, corners and all, with none of it showing inside or out. The
      // caret is measured by the character before it: at a header's end, after it comes the loop scope's widget, whose
      // margin the caret's own side would count. With the caret at the line's end the box leaves a character's room
      // after it, where the next one goes: an empty line's box hugged the caret (Sam, 13 Dec 2026, "a bit
      // claustrophobic"; of none, one and two characters' room, and no box on an empty line, he chose one).
      const line = view.state.doc.lineAt(sel.head), span = codeSpan(line.text);
      const before = sel.head > line.from ? view.coordsAtPos(sel.head, -1) : null, here = before ? x(before) : caret;
      const a = span && view.coordsAtPos(line.from + span[0], 1), z = span && view.coordsAtPos(line.from + span[1], -1);
      const from = Math.min(here, a ? x(a) : here), to = Math.max(here, z ? x(z) : here);
      const atEnd = !z || here >= x(z) - 0.5, room = atEnd ? view.defaultCharacterWidth : 0;
      return [new CaretLead(Math.round(from) - 9, top + 5, Math.round(to - from + room) + 18, Math.round(block.height) - 10)];
    }
    const left = (code.left - box.left) / view.scaleX + view.scrollDOM.scrollLeft;
    return [new CaretLead(Math.round(left), top, Math.max(0, Math.round(caret - left) + 3), Math.round(block.height))];   // 3: the caret's own width (.cm-cursor)
  },
});

/** Return: a new line at its block's depth. The line it leaves is moved out if it ends the block and has not been (indent.js
 *  outdentOf); if it opens one with no end, that is written under the new line, an undo of its own (indent.js missingEnd).
 *  Typing the end takes that one's place (typed-outdent.js). */
export function newlineAndIndent(view) {
  const { state } = view;
  const pos = state.selection.main.head;
  const line = state.doc.lineAt(pos);
  const lines = [];
  for (let i = 1; i < line.number; i++) lines.push(state.doc.line(i).text);
  lines.push(line.text.slice(0, pos - line.from));
  const { depth } = blockIndents(lines);
  const after = line.text.slice(pos - line.from);
  const level = dedents(after) ? Math.max(0, depth - 1) : depth;
  const indent = "  ".repeat(level), out = outdentOf(lines);
  view.dispatch({
    changes: [{ from: line.from, to: line.from + out }, { from: pos, to: pos + (after.match(/^\s*/)[0].length), insert: "\n" + indent }],
    selection: { anchor: pos - out + 1 + indent.length },
    scrollIntoView: true,
    userEvent: "input",
  });
  const end = after.trim() === "" && state.selection.main.empty ? missingEnd(state.doc.toString().split("\n"), line.number - 1) : null;
  if (end) view.dispatch({ changes: { from: view.state.selection.main.head, insert: `\n${line.text.match(/^\s*/)[0]}${end}` }, selection: view.state.selection, annotations: isolateHistory.of("full"), userEvent: "input" });
  return true;
}

/** Native's Alt+M: every line re-indented by its block depth. */
export function reindentBuffer(view) {
  const { doc } = view.state;
  const lines = doc.toString().split("\n");
  const { indents } = blockIndents(lines);
  const changes = [];
  lines.forEach((text, i) => {
    const line = doc.line(i + 1);
    const lead = text.match(/^\s*/)[0].length;
    const want = text.trim() === "" ? "" : "  ".repeat(indents[i]);
    if (text.slice(0, lead) !== want) changes.push({ from: line.from, to: line.from + lead, insert: want });
  });
  if (changes.length) view.dispatch({ changes, userEvent: "input.indent" });
  return true;
}

/** Tab, as native's: the current line (or every line the selection touches) put at its block depth, not a tab added.
 * A caret in the line's leading space goes to the start of its code; a line already right opens the completions. */
export function indentLinesToDepth(view) {
  const { state } = view, { doc } = state;
  const { indents } = blockIndents(doc.toString().split("\n"));
  const changes = [];
  const seen = new Set();
  for (const r of state.selection.ranges) {
    for (let n = doc.lineAt(r.from).number; n <= doc.lineAt(r.to).number; n++) {
      if (seen.has(n)) continue;
      seen.add(n);
      const line = doc.line(n), lead = line.text.match(/^\s*/)[0].length;
      const want = "  ".repeat(indents[n - 1]);
      if (line.text.slice(0, lead) !== want) changes.push({ from: line.from, to: line.from + lead, insert: want });
    }
  }
  // nothing to put right (the line already at its depth), a caret and no selection: Tab asks for the completions
  // instead, as Ctrl+Space does — a key no OS or input method takes for itself
  if (!changes.length && state.selection.ranges.length === 1 && state.selection.main.empty) {
    const line = doc.lineAt(state.selection.main.head), lead = line.text.match(/^\s*/)[0].length;
    if (state.selection.main.head - line.from >= lead) return startCompletion(view);
  }
  // the caret, if it sat in the leading space of its line, to the start of the line's code (in the re-indented doc)
  const after = state.update({ changes }).state, sel = after.selection.main;
  let selection;
  if (sel.empty) {
    const line = after.doc.lineAt(sel.head), lead = line.text.match(/^\s*/)[0].length;
    if (sel.head - line.from <= lead) selection = { anchor: line.from + lead };
  }
  view.dispatch({ changes, selection, userEvent: "input.indent" });
  return true;
}

export function toggleComment(view) {
  const { state } = view;
  const sel = state.selection.main;
  const first = state.doc.lineAt(sel.from).number, last = state.doc.lineAt(sel.to).number;
  const lines = [];
  for (let i = first; i <= last; i++) lines.push(state.doc.line(i));
  const all = lines.every((l) => l.text.trim() === "" || /^\s*#/.test(l.text));
  const changes = [];
  for (const l of lines) {
    if (l.text.trim() === "") continue;
    const lead = l.text.match(/^\s*/)[0].length;
    if (all) {
      const m = l.text.slice(lead).match(/^#\s?/);
      changes.push({ from: l.from + lead, to: l.from + lead + m[0].length });
    } else {
      changes.push({ from: l.from + lead, insert: "# " });
    }
  }
  if (changes.length) view.dispatch({ changes, userEvent: "input" });
  return true;
}

// ── Errors: the line an error names ────────────────────────────────────────

const setErrorLine = StateEffect.define();
class ErrorCaret extends WidgetType {
  toDOM() { return Object.assign(document.createElement("span"), { className: "cm-sp-error-caret", ariaHidden: "true" }); }
  eq() { return true; }
}
const errorLineField = StateField.define({
  create: () => Decoration.none,
  update(deco, tr) {
    deco = deco.map(tr.changes);
    for (const e of tr.effects) {
      if (!e.is(setErrorLine)) continue;
      if (e.value == null) { deco = Decoration.none; continue; }
      // a line, or { line, from, to }: the words the error is about (columns) get a wavy underline, a point a caret
      const { line: at, from, to } = typeof e.value === "number" ? { line: e.value } : e.value;
      const l = tr.state.doc.line(Math.min(Math.max(1, at), tr.state.doc.lines));
      const marks = [Decoration.line({ class: "cm-sp-error-line" }).range(l.from)];
      if (from != null) {
        const a = l.from + Math.min(from, l.length), b = l.from + Math.min(Math.max(from, to ?? from), l.length);
        // as native marks it: a word or more gets the zigzag under it, a single character (or a point) a ^ beneath
        marks.push(b - a > 1 ? Decoration.mark({ class: "cm-sp-error-span" }).range(a, b)
          : b > a ? Decoration.mark({ class: "cm-sp-error-point" }).range(a, b)
          : Decoration.widget({ widget: new ErrorCaret(), side: 1 }).range(a));
      }
      deco = Decoration.set(marks, true);
    }
    return deco;
  },
  provide: (f) => [
    EditorView.decorations.from(f),
    // the error's line number too, in the error's colour with an arrow into the line (native's marker)
    gutterLineClass.compute([f], (state) => {
      const lines = [];
      state.field(f).between(0, state.doc.length, (from, _to, d) => { if (d.spec.class === "cm-sp-error-line") lines.push(errorGutter.range(from)); });
      return RangeSet.of(lines);
    }),
  ],
});
const errorGutter = new (class extends GutterMarker { elementClass = "cm-sp-error-gutter"; })();

// ── Live: the lines a sound came from ────────────────────────────────────
// Each lit behind its code, as native's code flash (./flash.js): a flash on a line already lit holds it on from then
// (lit-lines.js). A lit line's wash fades after each of its sounds, without this field (flash-fade.js): it hears only
// of a line lighting and going out.

export const addFlash = StateEffect.define();   // { line, id }
export const dropFlash = StateEffect.define();  // { line, id }: the line goes out, unless a later flash lit it again

export const flashField = StateField.define({
  create: () => ({ lines: new Map() }),
  update(value, tr) {
    let lines = value.lines;
    let changed = false;
    const edit = () => { if (!changed) { lines = new Map(lines); changed = true; } };
    if (tr.docChanged && lines.size) { lines = new Map(); changed = true; }   // an edit moves lines: what flashed no longer lines up
    for (const e of tr.effects) {
      if (e.is(addFlash)) { edit(); lines.set(e.value.line, e.value); }
      else if (e.is(dropFlash) && lines.get(e.value.line)?.id === e.value.id) { edit(); lines.delete(e.value.line); }
    }
    if (!changed) return value;
    const doc = tr.state.doc, lit = [];
    for (const n of lines.keys()) if (n >= 1 && n <= doc.lines) lit.push(litLine.range(doc.line(n).from));
    return { lines, lit: Decoration.set(lit, true) };
  },
  provide: (f) => EditorView.decorations.from(f, (value) => value.lit ?? Decoration.none),   // a lit line's code in its lit colours (style.css .sp-lit)
});
const litLine = Decoration.line({ class: "sp-lit" });

// ── Looks: the element a list last gave, lit where the list is written ────
// A written list says which element it gave and where it is written (scheduler.rb record_look), and that element
// is lit in the code (look-spans.js) until the list gives that thread another: a step sequencer's running light. One light
// for each thread reading a list (lookLight), the list known by where it opens. An edit puts them all out, as it does the lines' flashes: the next look lights again.
// A list no longer looked at goes out too (lookHold): its light lasts a step and a half of the pace it was read at.
const addLookPlace = StateEffect.define();   // { id, from, to, text }
const redrawLooks = StateEffect.define();
const clearLooks = StateEffect.define();
// A list's light does not snap from one element to the next: the element it leaves fades out over the trail's time
// (lookTrailMs) while the next comes up. A hard switch, on a list read several times a second, strobed (Sam, 12 Dec 2026).
//
// Made to be near free at each read, so that it runs smoothly on a slow machine (a Raspberry Pi 3: Sam, 12 Dec 2026):
// - The lights are not marks in the text but patches in a layer over it (lookLayer), as the lit lines' shapes are in
//   theirs. A mark's coming and going had CodeMirror make its line's elements again at every read, and the browser
//   restyle and lay the line out.
// - A patch is made once for each place a list is read at (a "place": one element of a written list), the first time
//   it is lit, and then stays, unseen, while the run goes on. The editor's state holds the places, not which is lit:
//   so a list going round its elements changes nothing in the editor's state and nothing on the page.
// - Lighting a place and leaving it are each one animation of its patch's opacity, which the browser runs on its
//   compositor: no style, layout or paint, however many are fading (look-fade.js, a card's lights too). Each is
//   started from the moment it happened, so a patch drawn again (the layout moved under it) carries on where it was.
const LOOK_PLACES_MOST = 96;  // past this many, the places no light is on or fading from are forgotten (lookAt)
let lookTrailMs = LOOK_TRAIL.ms;   // the preference (setLookTrail)
let lookIds = 0;
const lookFades = new Map();   // a place's id -> its light: { on: true, at } lit since `at`; { on: false, level, at, until } left at `at`, fading from `level` (0 to 1) to nothing by `until`
const lookEls = new Map();     // a place's id -> its patches on the page (one, unless its element wraps)
const lookInks = new Map();    // a place's id -> the colour its element is written in, read from the page once
const lookBoxes = new Map();   // a place's id -> [{ box, text }], measured once and kept until the text or the layout changes
// a patch shown as its place's light has it now
const lookShow = (el, fade, now = performance.now()) => {
  el.sp_fade?.cancel();
  el.sp_fade = null;
  if (!fade || (!fade.on && fade.until <= now)) return;   // unlit: at rest a patch is unseen (style.css .sp-look)
  el.sp_fade = fade.on ? lookFadeIn(el, fade.at) : lookFadeOut(el, fade.level, fade.at, fade.trail);
};
const lookPaint = (id) => {
  const els = lookEls.get(id), fade = lookFades.get(id);
  if (els) for (const el of els) { if (el.isConnected) lookShow(el, fade); else els.delete(el); }
};
/** A place lit at `at`. */
const lookOn = (id, at) => { lookFades.set(id, { on: true, at }); lookPaint(id); };
/** A place its list has left at `at`: it fades from as lit as it had come to be, at the trail's rate, so one left
 *  half lit (a list read faster than a place comes up) does not jump to full first. */
const lookOff = (id, at) => {
  const lit = lookFades.get(id);
  if (!lit?.on) return;
  const level = lookLevel(lit.at, at);
  lookFades.set(id, { on: false, level, at, trail: lookTrailMs, until: at + lookTrailMs * level });
  lookPaint(id);
};
const NO_PLACES = [];
const lookField = StateField.define({
  create: () => NO_PLACES,
  update(places, tr) {
    // an edit: each place follows its element, and one whose element was edited or deleted goes
    if (tr.docChanged && places.length) places = places.flatMap((p) => {
      if (tr.changes.touchesRange(p.from, p.to)) return [];
      const from = tr.changes.mapPos(p.from, 1), to = tr.changes.mapPos(p.to, -1);
      return from === p.from && to === p.to ? [p] : [{ ...p, from, to }];
    });
    for (const e of tr.effects) {
      if (e.is(clearLooks)) places = NO_PLACES;
      else if (e.is(redrawLooks)) places = [...places];
      else if (e.is(addLookPlace)) places = [...(places.length < LOOK_PLACES_MOST ? places : places.filter((p) => { const f = lookFades.get(p.id); return f && (f.on || f.until > performance.now()); })), e.value];
    }
    return places.length ? places : NO_PLACES;
  },
});
// A place's patch (style.css .sp-look): over its element's letters, with the element's own text in it for the inverted
// look (Invert list elements), which shows it in the editor's ground on the colour the element is written in (`ink`).
// A patch no longer wanted is made over as another (update), not thrown away and made again.
class LookPatch {
  constructor(id, box, ink, text, caret) { this.id = id; this.box = box; this.ink = ink; this.text = text; this.caret = caret; }
  eq(o) { return o.id === this.id && o.ink === this.ink && o.text === this.text && o.caret === this.caret && o.box.left === this.box.left && o.box.top === this.box.top && o.box.width === this.box.width && o.box.height === this.box.height; }
  draw() { return this.fill(newLookPatch()); }   // a card's patches are the same (ui/card.js look)
  update(el) { this.fill(el); return true; }
  fill(el) {
    const { box } = this;
    if (el.sp_id !== this.id) { lookEls.get(el.sp_id)?.delete(el); el.sp_id = this.id; if (!lookEls.has(this.id)) lookEls.set(this.id, new Set()); lookEls.get(this.id).add(el); }
    placeLookPatch(fillLookPatch(el, this.text, this.ink), box);
    el.classList.toggle("sp-look-at-caret", this.caret);   // its outline left off (style.css)
    lookShow(el, lookFades.get(this.id));
    return el;
  }
}
const lookLayer = layer({
  above: true,
  class: "sp-look-layer",
  update(u) {
    if (u.docChanged) lookInks.clear();
    if (u.docChanged || u.geometryChanged || u.viewportChanged) lookBoxes.clear();
    return u.state.field(lookField) !== u.startState.field(lookField) || u.docChanged || u.geometryChanged || u.viewportChanged || (u.selectionSet && u.state.field(lookField).length > 0);
  },
  markers(view) {
    const places = view.state.field(lookField);
    if (!places.length) { lookEls.clear(); return []; }
    // a place the caret is at the start or end of: its patch's outline, on the caret's own edge and in its colour,
    // hid the caret (Sam, 13 Dec 2026: "it's pretty much impossible to find the cursor in this situation")
    const carets = view.state.selection.ranges.filter((r) => r.empty).map((r) => r.head);
    const atCaret = (p) => carets.some((h) => h === p.from || h === p.to);
    const out = [];
    let frame = null, track = 0;   // the scroller's box and the code's letter-spacing, asked for only if a place has to be measured
    // the layer's own pixels: from the scroller's corner, scrolled with it, over the editor's scale (a pane's zoom)
    const boxOf = (a, b) => ({
      left: Math.round((a.left - frame.left) / view.scaleX + view.scrollDOM.scrollLeft), top: Math.round((a.top - frame.top) / view.scaleY + view.scrollDOM.scrollTop),
      width: Math.round((b.right - a.left) / view.scaleX), height: Math.round((a.bottom - a.top) / view.scaleY), track });
    const measure = (p) => {
      const a = view.coordsAtPos(p.from, 1), b = view.coordsAtPos(p.to, -1), rows = [];
      if (!a || !b) return rows;
      if (!frame) { frame = view.scrollDOM.getBoundingClientRect(); track = parseFloat(getComputedStyle(view.contentDOM).letterSpacing) || 0; }
      if (Math.abs(a.top - b.top) <= 1) return [{ box: boxOf(a, b), text: p.text }];
      // wrapped: a patch a row, each with the letters on its row
      let from = p.from, first = a;
      for (let pos = p.from + 1; pos <= p.to; pos++) {
        const c = pos < p.to ? view.coordsAtPos(pos, 1) : null;
        if (c && Math.abs(c.top - first.top) <= 1) continue;
        const last = view.coordsAtPos(pos, -1);
        if (last && Math.abs(last.top - first.top) <= 1) rows.push({ box: boxOf(first, last), text: p.text.slice(from - p.from, pos - p.from) });
        from = pos; first = c;
      }
      return rows;
    };
    for (const p of places) {
      if (p.to < view.viewport.from || p.from > view.viewport.to) continue;
      if (!lookBoxes.has(p.id)) lookBoxes.set(p.id, measure(p));
      if (!lookInks.has(p.id)) {
        const { node, offset } = view.domAtPos(p.from), at = node.nodeType === 1 ? node.childNodes[offset] ?? node : node;
        lookInks.set(p.id, getComputedStyle(at.nodeType === 1 ? at : at.parentElement).color);
      }
      for (const { box, text } of lookBoxes.get(p.id)) out.push(new LookPatch(p.id, box, lookInks.get(p.id), text, atCaret(p)));
    }
    return out;
  },
});

// ── Run: the code it ran flashes ─────────────────────────────────────────
// While Run's kick lasts (flash, below), the code drawn is lit: each line's code on a block of the accent and a border
// round it all, in a layer behind the text (run-kick.js).
const kickCode = StateEffect.define();   // id
const dropKick = StateEffect.define();   // id
const kickField = StateField.define({
  create: () => 0,   // the lit kick's id, 0 for none
  update(value, tr) {
    for (const e of tr.effects) {
      if (e.is(kickCode)) value = e.value;
      else if (e.is(dropKick) && e.value === value) value = 0;
    }
    return tr.docChanged ? 0 : value;   // an edit: it lets go
  },
});

// ── Waits: a thread held on a sync, marked at the line it waits on ────────
// main.js says which lines of the buffer have a thread parked on a sync
// ({line, key, who}); a small "waiting" after the line says so, its tooltip
// which threads and on what. The mark goes with the cue.
const setWaits = StateEffect.define();

/** A sync key as the code spells it: the Time State path /cue/tick is :tick; any other path is itself. */
const syncKey = (k) => (k.startsWith("/cue/") ? `:${k.slice(5)}` : /^[A-Za-z_]\w*$/.test(k) ? `:${k}` : k);

class WaitWidget extends WidgetType {
  constructor(key, who) { super(); this.key = key; this.who = who; }
  eq(other) { return other.key === this.key && other.who === this.who; }
  toDOM() {
    const el = document.createElement("span");
    el.className = "sp-wait";
    el.title = tr("%1: waiting on sync %2", this.who, this.key);
    el.append(document.createElement("i"), document.createTextNode(tr("waiting")));
    return el;
  }
  ignoreEvent() { return true; }
}

// The mark belongs to the line of code a thread is parked on, so it is held by a position inside that line and
// drawn at whatever the end of that line is now. Holding the end itself would not do: type Return there and the
// mark goes with the new line, leaving the code it belongs to behind.
const waitField = StateField.define({
  create: () => ({ at: [], deco: Decoration.none }),
  update(value, tr) {
    let at = value.at;
    for (const e of tr.effects) {
      if (!e.is(setWaits)) continue;
      at = [...e.value]
        .sort((a, b) => a.line - b.line)
        .filter(({ line }) => line >= 1 && line <= tr.state.doc.lines)
        .map(({ line, key, who }) => ({ pos: tr.state.doc.line(line).from, key, who }));   // the line's start, which
    }                                                                                      // typing at its end cannot move
    if (tr.docChanged) at = at.map((w) => ({ ...w, pos: tr.changes.mapPos(w.pos, -1) }));
    if (at === value.at && !tr.docChanged) return value;
    const doc = tr.state.doc;
    const ranges = at
      .filter((w) => w.pos <= doc.length)
      .map((w) => Decoration.widget({ widget: new WaitWidget(syncKey(w.key), w.who), side: 1 }).range(doc.lineAt(w.pos).to));
    return { at, deco: Decoration.set(ranges, true) };
  },
  provide: (f) => EditorView.decorations.from(f, (v) => v.deco),
});

// ── Live loop scopes: native's inline scope after each live_loop's header line ──
// main.js says which loops have a scope stream ({name, slot}); the widget sits
// after the loop's header line, and the plugin reads and draws every one each
// frame through hooks.scopeFrame (the engine's getScope) — see ./loopscope.js.

export const setLoopScopes = StateEffect.define();

/** A loop's scope canvas: the editor's widget draws one; a card's still block puts one on its loop's line (ui/card.js). */
export function loopScopeCanvas(name, slot) {
  const c = document.createElement("canvas");
  c.className = "sp-loop-scope";
  c.dataset.slot = String(slot);
  c.title = tr("%1's scope", name);
  c.setAttribute("aria-hidden", "true");
  sayHeard(c);   // silent until it hears its loop: a loop that starts quiet never shows a flat line
  return c;
}
class LoopScopeWidget extends WidgetType {
  constructor(name, slot) { super(); this.name = name; this.slot = slot; }
  eq(other) { return other.name === this.name && other.slot === this.slot; }
  // in a slot with no height, so it takes no room in its line (style.css .sp-loop-scope-slot)
  toDOM() {
    const slot = document.createElement("span");
    slot.className = "sp-loop-scope-slot";
    slot.append(loopScopeCanvas(this.name, this.slot));
    return slot;
  }
  ignoreEvent() { return true; }
}

export const loopScopeField = StateField.define({
  create: () => Decoration.none,
  update(deco, tr) {
    // An edit keeps each scope on its own line, at its end: mapped as a widget after its line's last character is, a
    // Return there would take it to the new line, and anything typed there would go in before it. An edit that takes
    // its place away puts it on its loop's header in the new code, or nowhere (loop-scope-place.js).
    if (tr.docChanged && deco.size) {
      const kept = [], doc = tr.state.doc;
      for (const it = deco.iter(); it.value; it.next()) {
        const line = scopeLineAfter(tr.changes, doc, it.from, it.value.spec.widget.name);
        if (line) kept.push(it.value.range(line.to));
      }
      deco = Decoration.set(kept, true);
    }
    for (const e of tr.effects) {
      if (!e.is(setLoopScopes)) continue;
      const ranges = [];
      for (const { name, slot } of e.value) {
        const line = loopHeaderLine(tr.state.doc, name);
        if (line) ranges.push(Decoration.widget({ widget: new LoopScopeWidget(name, slot), side: 1 }).range(line.to));
      }
      deco = Decoration.set(ranges, true);
    }
    return deco;
  },
  provide: (f) => EditorView.decorations.from(f),
});

function loopScopePlugin(hooks) {
  return ViewPlugin.fromClass(class {
    constructor(view) {
      this.view = view;
      this.states = new Map();      // slot → LoopScopeState
      // frames only while there are loops' scopes to draw and the editor is on screen: none behind the site's pages
      this.loop = animateWhileShown(view.scrollDOM, () => this.frame());
    }
    update(u) { if (u.state.field(loopScopeField, false)?.size) this.loop.wake(); }
    frame() {
      const canvases = this.view.dom.querySelectorAll(".sp-loop-scope");
      if (!canvases.length) { if (this.states.size) this.states.clear(); this.loop.rest(); return; }
      const scroll = !!hooks.loopScopeScroll?.();
      const seen = new Set();
      for (const c of canvases) {
        const slot = Number(c.dataset.slot);
        seen.add(slot);
        let st = this.states.get(slot);
        if (!st) this.states.set(slot, (st = new LoopScopeState()));
        const frame = hooks.scopeFrame?.(slot, scroll ? SCROLL_WINDOW : SWEEP_WINDOW + SWEEP_SEARCH) ?? null;
        if (st.feed(frame, scroll) || !c.dataset.painted) { drawLoopScope(c, st, { scroll, tint: LOOP_SCOPE_TINT }); c.dataset.painted ||= "1"; }   // said once: a write is a change to the page, even of the same value
      }
      for (const k of this.states.keys()) if (!seen.has(k)) this.states.delete(k);
    }
    destroy() { this.loop.stop(); }
  });
}

// The blocks' guides (flash-fade.js blockGuides): each block's line from its do to its end, the line its lit shape
// draws, in a layer behind the code and under the lit shapes' layer, whose ground covers a guide under a lit block's
// line. A do or an end out of the lines CodeMirror has drawn (a long block, scrolled) has no boxes to measure: its row
// is the height map's, its code's left its indent from a drawn line's column 0. Hidden with the preference off
// (style.css .no-guides).
class Guide {
  constructor(box) { this.box = box; }
  eq(o) { return ["left", "top", "width", "height"].every((p) => o.box[p] === this.box[p]); }
  draw() { const el = document.createElement("div"); el.className = "sp-block-guide"; el.setAttribute("aria-hidden", "true"); return this.place(el); }
  update(el) { this.place(el); return true; }
  place(el) { const { left, top, width, height } = this.box; Object.assign(el.style, { left: `${left}px`, top: `${top}px`, width: `${width}px`, height: `${height}px` }); return el; }
}
const blockGuideLayer = layer({
  above: false,
  class: "sp-block-guides",
  update: (u) => u.docChanged || u.viewportChanged || u.geometryChanged,
  markers(view) {
    const { doc } = view.state, first = doc.lineAt(view.viewport.from).number, last = doc.lineAt(view.viewport.to).number;
    const ch = view.defaultCharacterWidth, indent = (n) => /^\s*/.exec(doc.line(n).text)[0].length;
    let x0 = null;   // column 0's left, from the first drawn line of code
    const rowOf = (n) => {
      if (n >= first && n <= last) return editorRow(view, n);
      for (let m = first; m <= last && x0 == null; m++) { const row = editorRow(view, m); if (row?.boxes.length) x0 = row.boxes[0].left - indent(m) * ch; }
      if (x0 == null) return null;
      const block = view.lineBlockAt(doc.line(n).from), top = block.top + view.documentPadding.top, code = doc.line(n).text.trim().length;
      return { boxes: [{ left: x0 + indent(n) * ch, top, width: Math.max(1, code) * ch, height: block.height }], top, bottom: top + block.height };
    };
    return blockGuides({ doc, from: first, to: last, rowsOf: rowOf, k: view.defaultLineHeight / LINE_REF }).map((g) => new Guide(guideBox(g)));
  },
});

// ── The editor's own toolbar, floating over the code as native's does ─────

// Toolbar icons come from icons.js: undo, redo, cut, copy, paste and search, the same six as native's editortoolbar.cpp.
// inner() adds the solid drawing, shown on hover by style.css .sp-edit-btn.

const COMMAND_OF = { undo: "Undo", redo: "Redo", cut: "Cut", copy: "Copy", paste: "Paste", search: "Find" };   // each button's command in the keymap
function editToolbar(view) {
  const bar = document.createElement("div");
  bar.className = "sp-edit-toolbar";
  const selected = () => { const { from, to } = view.state.selection.main; return view.state.sliceDoc(from, to); };
  const write = (text) => { try { navigator.clipboard.writeText(text).catch(() => {}); } catch {} };
  const actions = [
    ["undo", tr("Undo (Cmd/Ctrl+Z)"), () => undo(view)],
    ["redo", tr("Redo (Cmd/Ctrl+Shift+Z)"), () => redo(view)],
    null,
    ["cut", tr("Cut"), () => { const t = selected(); if (!t) return; write(t); view.dispatch({ ...view.state.replaceSelection(""), userEvent: "delete.cut" }); }],
    ["copy", tr("Copy"), () => { const t = selected(); if (t) write(t); }],
    ["paste", tr("Paste"), async () => {
      try {
        const t = await navigator.clipboard.readText();
        if (t) view.dispatch({ ...view.state.replaceSelection(t), userEvent: "input.paste", scrollIntoView: true });
      } catch { /* the browser said no: Cmd/Ctrl+V still pastes */ }
    }],
    ["search", tr("Find (Cmd/Ctrl+F)"), () => openSearchPanel(view)],
  ];
  for (const action of actions) {
    if (!action) { bar.appendChild(Object.assign(document.createElement("span"), { className: "sp-edit-gap" })); continue; }
    const [id, title, run] = action;
    const b = document.createElement("button");
    b.type = "button";
    b.className = `sp-edit-btn sp-edit-${id}`;
    b.title = title;
    b.setAttribute("aria-label", title);
    // what titleKeys() puts the shortcut after: the button's words and native's command
    b.dataset.text = title.replace(/ \(.*\)$/, "");
    b.dataset.command = COMMAND_OF[id];
    b.innerHTML = `<svg viewBox="0 0 24 24" aria-hidden="true">${inner(id)}</svg>`;
    b.addEventListener("mousedown", (e) => e.preventDefault());   // the editor keeps its selection
    b.addEventListener("click", async () => { await run(); if (id !== "search") view.focus(); });
    bar.appendChild(b);
  }
  return bar;
}

// Native's ghosting: while a visible line of code reaches under the toolbar it fades right back and lets the pointer
// through to the code, so a big font or a long line can still be read and clicked. Resting the pointer on it a moment
// (native's 450 ms dwell) brings it back until the pointer leaves.
function ghostToolbar(view, bar) {
  let occluded = false, awake = false, dwell = null, queued = false;
  const set = () => {
    const ghost = occluded && !awake;
    bar.classList.toggle("ghost", ghost);
    if (!ghost) clearTimeout(dwell), dwell = null;
  };
  const measure = () => {
    queued = false;
    if (!bar.isConnected || !bar.offsetParent) return;
    const r = bar.getBoundingClientRect(), left = r.left - 8;   // a line that merely kisses the corner counts
    let hit = false;
    for (let y = r.top; y <= r.bottom && !hit; ) {
      const block = view.lineBlockAtHeight(y - view.documentTop);
      if (block.top + view.documentTop > r.bottom) break;
      const end = view.coordsAtPos(block.to, -1);
      if (end && end.right >= left && end.bottom > r.top && end.top < r.bottom) hit = true;
      if (block.to >= view.state.doc.length) break;
      y = view.documentTop + block.bottom + 1;
    }
    if (hit !== occluded) {
      occluded = hit;
      // text arriving under a pointer already resting on the toolbar leaves it awake, as native does
      awake = hit && bar.matches(":hover");
      set();
    }
  };
  const check = () => { if (!queued) { queued = true; requestAnimationFrame(measure); } };
  view.scrollDOM.addEventListener("scroll", check, { passive: true });
  new ResizeObserver(check).observe(view.scrollDOM);
  // a ghosted toolbar is skipped by the pointer, so the dwell is watched from the page (the pointer may leave the
  // editor, not only the toolbar)
  document.addEventListener("pointermove", (e) => {
    if (!occluded) return;
    const r = bar.getBoundingClientRect();
    const over = e.clientX >= r.left && e.clientX <= r.right && e.clientY >= r.top && e.clientY <= r.bottom;
    // woken, it ghosts again once the pointer leaves it (the toolbar may never have seen it arrive)
    if (awake) { if (!over) { awake = false; set(); } return; }
    if (!over) { clearTimeout(dwell); dwell = null; return; }
    dwell ??= setTimeout(() => { awake = true; set(); }, 450);
  });
  check();
  return check;
}

// ── Find: native's FindPopup, a pill at the editor's top right ─────────────
// A Find field with a current/total counter, an Aa toggle (off: smart case, a
// lowercase query matches any case and a capital makes it exact), Enter and
// Shift+Enter for the next and previous match, Escape to close. No replace
// row, as native has none. CodeMirror's search state does the matching.
let forceCase = false;   // the Aa toggle, shared across buffers and openings as native's is
// what a screen reader hears after a find: native's "3 of 12", else how many, else none
function findSpeech(state) {
  const q = getSearchQuery(state);
  if (!q.valid) return "";
  const sel = state.selection.main;
  let total = 0, current = 0;
  for (let c = q.getCursor(state); !c.next().done;) { total++; if (c.value.from === sel.from && c.value.to === sel.to) current = total; }
  return current ? tr("%1 of %2", current, total) : total ? trn("%1 match", "%1 matches", total) : tr("No results");
}
const sayFind = (view) => announce(findSpeech(view.state), true, Announcement.Navigation);
const findNextSaid = (view) => { const r = findNext(view); sayFind(view); return r; };
const findPreviousSaid = (view) => { const r = findPrevious(view); sayFind(view); return r; };
function findPanel(view) {
  const make = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };
  const dom = make("div", "cm-search sp-find");
  const glass = make("span", "sp-find-icon");
  glass.innerHTML = `<svg viewBox="0 0 24 24" aria-hidden="true">${paths("search")}</svg>`;
  const input = make("input", "sp-find-input");
  Object.assign(input, { type: "text", placeholder: tr("Find"), spellcheck: false, autocomplete: "off" });
  input.setAttribute("aria-label", tr("Find"));
  const count = make("span", "sp-find-count");
  const aa = make("button", "sp-find-aa", tr("Aa"));
  aa.type = "button";
  aa.title = tr("Match case");
  aa.setAttribute("aria-pressed", String(forceCase));
  const prev = make("button", "sp-find-nav"), next = make("button", "sp-find-nav"), close = make("button", "sp-find-close");
  prev.innerHTML = icon("chevron-up"); next.innerHTML = icon("chevron-down"); close.innerHTML = icon("x");   // native's: up for the previous match, down for the next
  for (const [b, t] of [[prev, tr("Previous match (Shift+Enter)")], [next, tr("Next match (Enter)")], [close, tr("Close find (Escape)")]]) { b.type = "button"; b.title = t; b.setAttribute("aria-label", t); }
  dom.append(glass, input, count, aa, prev, next, close);

  const query = () => new SearchQuery({ search: input.value, caseSensitive: forceCase || /[A-Z]/.test(input.value) });
  // the match at or after the selection's start, or the first, so the query selects as it is typed
  const select = () => {
    const q = query();
    view.dispatch({ effects: setSearchQuery.of(q) });
    if (!q.valid) return;
    const { state } = view;
    let m = q.getCursor(state, state.selection.main.from).next();
    if (m.done) m = q.getCursor(state, 0).next();
    if (!m.done) view.dispatch({ selection: { anchor: m.value.from, head: m.value.to }, scrollIntoView: true, userEvent: "select.search" });
  };
  const paintCount = () => {
    const q = query();
    if (!q.valid) { count.textContent = ""; return; }
    const { state } = view, sel = state.selection.main;
    let total = 0, current = 0;
    for (let c = q.getCursor(state); !c.next().done;) { total++; if (c.value.from === sel.from && c.value.to === sel.to) current = total; }
    count.textContent = total ? (current ? `${current}/${total}` : String(total)) : tr("No results");
    count.classList.toggle("none", !total);   // native's no-results state: the count in the accent
  };
  input.addEventListener("input", () => { select(); paintCount(); sayFind(view); });
  input.addEventListener("keydown", (e) => {
    if (e.key === "Enter") { e.preventDefault(); (e.shiftKey ? findPreviousSaid : findNextSaid)(view); }
    else if (e.key === "Escape") { e.preventDefault(); closeSearchPanel(view); view.focus(); }
  });
  aa.addEventListener("click", () => { forceCase = !forceCase; aa.setAttribute("aria-pressed", String(forceCase)); aa.classList.toggle("on", forceCase); select(); paintCount(); input.focus(); });
  prev.addEventListener("click", () => { findPreviousSaid(view); input.focus(); });
  next.addEventListener("click", () => { findNextSaid(view); input.focus(); });
  close.addEventListener("click", () => { closeSearchPanel(view); view.focus(); });
  aa.classList.toggle("on", forceCase);
  return {
    dom,
    top: true,
    mount() {
      // seeded from the selection by openSearchPanel; otherwise the last query, as native keeps it
      input.value = getSearchQuery(view.state).search;
      input.focus();
      input.select();
      paintCount();
    },
    update(u) { if (u.docChanged || u.selectionSet) paintCount(); },
  };
}

const v = (k) => `var(--${k})`;
// The caret's line, the editor's and a card's being edited (ui/card.js): not CodeMirror's own pale blue, but behind its
// words a faint even band in the text's own colour, edge to edge — never the accent, which is a sounding line's. The
// band is most of the way to solid, and over the lit shapes (flash-fade.js): a lit line's border, or a block's bar,
// crossing the caret's line shows through it muted, not at full strength over the code being typed. The editor marks
// the line by its number's block and its guide too (caretLead).
export const caretLine = [highlightActiveLine(), EditorView.theme({
  ".cm-activeLine": { backgroundColor: `color-mix(in srgb, color-mix(in srgb, ${v("WindowForeground")} 6%, ${v("Background")}) 62%, transparent)` },
})];
const editorTheme = EditorView.theme({
  "&": { color: v("DefaultForeground"), backgroundColor: v("Background"), height: "100%", fontSize: "var(--editor-font-size, 18px)" },
  ".cm-scroller": { fontFamily: "var(--code-font)", lineHeight: "2" },   // room between lines for a lit line's border to stand off its code (kick-shape.js PAD_Y) clear of the next line's
  ".cm-content": { caretColor: v("CaretForeground"), paddingBottom: "40vh", paddingTop: "8px", letterSpacing: "var(--code-tracking)" },
  ".cm-cursor, .cm-dropCursor": { borderLeft: `3px solid ${v("CaretForeground")}` },
  "&.cm-focused > .cm-scroller > .cm-selectionLayer .cm-selectionBackground, .cm-selectionBackground": { backgroundColor: v("selectionWash") },
  // --sp-number-gap: the room before a line's number. --sp-slant: the room after it, where the caret's line's block
  // ends in a point, an arrow into the line: two edges at 45 degrees as the app's cut corners are, meeting at half
  // the line's height (so 1em deep, the scroller's line-height being 2em). The room's last --sp-band is left
  // empty, and the line's beam starts after it, at the code's edge.
  // --sp-mark: a marked line number's shape (the caret's line's, an error's: style.css .cm-sp-error-gutter), across the
  // gutter, its right end that point and its bottom left corner cut off as the strip's controls are (style.css
  // --lk-cut). --sp-mark-in: the same shape 2px inside it, its edges parallel, for a mark drawn as an outline (the
  // offsets: 2px across a 45 degree edge).
  ".cm-gutters": { backgroundColor: v("MarginBackground"), color: v("gutterText"), border: "none", "--sp-number-gap": "0.7em", "--sp-slant": "1.5em", "--sp-band": "0.5em",
    "--sp-mark": "polygon(0 0, calc(100% - var(--sp-slant)) 0, calc(100% - var(--sp-band)) 50%, calc(100% - var(--sp-slant)) 100%, 0.45em 100%, 0 calc(100% - 0.45em))",
    "--sp-mark-in": "polygon(0 0, calc(100% - var(--sp-slant) + 1.17px) 0, calc(100% - var(--sp-band) - 0.83px) 50%, calc(100% - var(--sp-slant) + 1.17px) 100%, calc(0.45em - 1.17px) 100%, 0 calc(100% - 0.45em + 1.17px))" },   // native's MarginForeground, legible (theme.js)
  ".cm-lineNumbers .cm-gutterElement": { padding: "0 calc(var(--sp-slant) + 0.1em) 0 var(--sp-number-gap)", fontStyle: "italic" },
  // The caret's line's number: a block in the accent in the mark's shape, the number heavy in the accent's text colour.
  ".cm-lineNumbers .cm-activeLineGutter": { backgroundColor: v("HighlightedBackground"), color: v("accentContrastText"), fontWeight: "800", clipPath: "var(--sp-mark)" },
  "&.cm-focused .cm-matchingBracket": { color: v("MatchedBraceForeground"), backgroundColor: v("MatchedBraceBackground") },
  ".cm-searchMatch": { backgroundColor: v("accentTintStrong"), outline: `1px solid ${v("FindMatchBackground")}` },
  // the match the count says (3/5), where Enter goes on from: filled in the accent, the others only outlined
  ".cm-searchMatch.cm-searchMatch-selected": { backgroundColor: v("HighlightedBackground"), outline: `2px solid ${v("HighlightedBackground")}`, borderRadius: "2px" },
  ".cm-searchMatch.cm-searchMatch-selected, .cm-searchMatch.cm-searchMatch-selected *": { color: `${v("accentContrastText")} !important` },
  ".cm-selectionMatch": { backgroundColor: v("accentTint") },
  ".cm-panels": { backgroundColor: v("PaneBackground"), color: v("WindowForeground") },
});

// ── The editor ────────────────────────────────────────────────────────────

/**
 * @param mount element to mount in
 * @param api CompletionAPI
 * @param hooks { run, stop, showDocs(word), onBuffer(i), onCaret(line, position), playNote, playChord, playSample }
 * @param workspace the buffers (workspace.js): the editor shows the one it says, and hands its edits back to it
 */
export function createEditor(mount, { api, hooks, workspace }) {
  let toolbarCheck = null;   // the toolbar's ghosting re-measured (ghostToolbar), once it is mounted
  // each buffer's editor state (its undo with it), by set and buffer: the workspace has the text, this how it was edited
  const states = new Map();
  const keyOf = () => `${workspace.set().id}:${workspace.active}`;
  let shownKey = keyOf(), shownBuffer = workspace.active;
  let killRing = "";
  let flashTimer = 0, kickSeq = 0;
  // Line flashes (flashLine). litLines merges overlapping flashes on a line into one and gathers the lines lit and
  // put out in the same task, so they go to the editor in one transaction (lit-lines.js). Its waits share one timer.
  const flashWaits = createDueQueue();
  const lookReads = new Map();   // a light (look-spans.js lookLight) -> its latest read (lookHold)
  const reduceQuery = matchMedia("(prefers-reduced-motion: reduce)");   // asked once: read at each flash (flash-fade.js)
  const still = () => document.body.classList.contains("reduce-motion") || reduceQuery.matches;
  const litLines = createLitLines({
    hold: () => (still() ? FLASH_HOLD_MS : fadeMs),
    after: (ms, fn) => flashWaits.after(ms, fn),
    apply: (adds, drops) => view.dispatch({ effects: [...adds.map((a) => addFlash.of(a)), ...drops.map((d) => dropFlash.of(d))] }),
  });
  // The code as each Run ran it, and the edits made to it since: a flash names a line of the code as it ran, which
  // an edit since (a line put in above it, one taken out) has moved, so each is followed to where that line is now,
  // and one whose line has gone lights nothing. The last RUNS_KEPT runs of any buffer: an older one's lines as named.
  const RUNS_KEPT = 8;
  const runs = [];   // { id, key, doc, changes }, the newest last
  let runIds = 0;
  const lineNow = (ran, n) => {
    if (n < 1 || n > ran.doc.lines) return null;
    const line = ran.doc.line(n), span = codeSpan(line.text);
    // its code's first character, which an edit that takes the whole line out takes with it
    const at = ran.changes.mapPos(line.from + (span ? span[0] : 0), 1, MapMode.TrackDel);
    return at == null ? null : view.state.doc.lineAt(at).number;
  };

  // each lit line's wash, fading after its sound (flash-fade.js)
  let fadeMs = FLASH_FADE.ms;   // Flash fade: a hit's fade, from as it sounds to gone
  let glow = false;   // Flash glow on code (main.js flashPrefs.rings)
  const fades = flashFade({ lit: (state) => state.field(flashField).lines, still, fadeMs: () => fadeMs, litLines, glow: () => glow });
  let runFlash = { border: true, glow: false, plain: false };   // Flash border on run, Flash glow on run, Bright flash on run (off: plain)
  const selection = selectionShapes();
  const kicks = runKick({ active: (state) => state.field(kickField), look: () => runFlash, outlines: (view) => fades.outlines(view), changed: (u) => fades.shapesChanged(u) });   // Run's flash on the code (run-kick.js)
  const lookLit = new Map();   // a light (a list's) -> the place it is on (lookAt)
  const flash = (lines, joined) => {
    for (const n of lines.keys()) litLines.flash(n);
    if (fades.hit(lines, performance.now(), joined)) view.dispatch({ effects: fades.regroup.of(null) });   // lines that sounded apart: a shape each
  };

  // native's "Line: 20,  Position: 11": the caret's line, and its column from 1
  const reportCaret = (state) => {
    const head = state.selection.main.head, line = state.doc.lineAt(head);
    hooks.onCaret?.(line.number, head - line.from + 1);
  };

  const wordAtCaret = (state) => {
    const pos = state.selection.main.head;
    const line = state.doc.lineAt(pos);
    const col = pos - line.from;
    const left = /[\w?!]*$/.exec(line.text.slice(0, col))[0];
    const right = /^[\w?!]*/.exec(line.text.slice(col))[0];
    return left + right;
  };

  let nudgeSlider = () => false;   // slider mode's keyboard step (completion/cm.js), once the completion is set up
  // CodeMirror measures its lines again when its content's height changes, or its theme. Code shorter than the editor
  // is always the editor's height, whatever its size: so a new size is said as a change of theme, between two that
  // style nothing (remeasure, below)
  const sizeTheme = new Compartment(), sizeThemes = [EditorView.theme({}), EditorView.theme({})];
  const extensions = [
    sizeTheme.of(sizeThemes[0]),
    // The foot floats over the code's last lines (style.css #editor-foot, its height in --editor-foot-h on the
    // column): the caret is kept above it, and below the toolbar the code runs up under
    // (--editor-top-h), when the editor scrolls it into view
    EditorView.scrollMargins.of(() => { const h = (v) => parseFloat(getComputedStyle(mount).getPropertyValue(v)) || 0; return { top: h("--editor-top-h") + 6, bottom: h("--editor-foot-h") }; }),
    // Native's shortcuts, in whichever keymap the player picked, are main.js's
    // (shortcuts.js), and run the editor's commands through command() below.
    // These are the keys every keymap leaves to the editor.
    keymap.of([
      // Tab accepts the completion. CodeMirror ignores an accept within 75ms
      // of the list changing, so a fast Tab while the popup is open or on its
      // way retries the accept rather than falling through to indent.
      { key: "Tab", run: (view) => {
        if (acceptCompletion(view)) return true;
        if (completionStatus(view.state)) {
          const retry = (tries) => {
            if (acceptCompletion(view) || !completionStatus(view.state) || tries === 0) return;
            setTimeout(() => retry(tries - 1), 50);
          };
          setTimeout(() => retry(6), 50);
          return true;
        }
        return indentLinesToDepth(view);   // native's: the line to its right depth, never a tab inserted
      } },
      { key: "Shift-Tab", run: indentLess },
      { key: "Enter", run: newlineAndIndent },
      // the list's moves are completion/cm.js's (held at the ends, as native's, and spoken): CodeMirror's wrap
      ...completionKeymap.filter((k) => !["ArrowUp", "ArrowDown", "PageUp", "PageDown"].includes(k.key)),
      // Escape puts away the value's slider, or lets go of the mark (native's SetMark), once the completion popup has
      // had it; Ctrl-G, Emacs's "get out", puts away whatever is up: the completion, the search, the slider, the mark
      { key: "Escape", run: (v) => hideSlider(v) || (marking ? (collapse(), true) : false) },
      { key: "Ctrl-g", run: (v) => { closeCompletion(v); closeSearchPanel(v); hideSlider(v); if (marking) collapse(); return true; } },
      ...searchKeymap,
      ...historyKeymap,
      ...defaultKeymap,
    ]),
    history(),
    // What is dragged onto the code, a card or files, is shown where it will land and goes in there when it is let
    // go: a set among the files opens as a set, a Sonic Pi link (#code=) opens as the link does (./drop-preview.js)
    dropPreview(hooks),
    kicks.extension,   // Run's flash on the code (run-kick.js), under the line flashes' washes
    caretLead,   // over the lit shapes: its edge covers a lit line's (CodeMirror's layers stack as they are listed)
    selection.edge,   // the selection's edge, over the lit shapes'
    fades.washes,   // listed before the selection's fill, so laid over it
    blockGuideLayer,   // after the lit shapes' layer, so under it: a lit block's line covers its guide
    selection.fill,   // the selection as shapes (selection-shapes.js), under the lit shapes
    drawSelection(),   // the caret, and the browser's own selection kept hidden: its rectangles are not shown (style.css)
    loopScopeField,
    loopScopePlugin(hooks),
    waitField,
    lineNumbers(),
    caretLine,
    highlightActiveLineGutter(),
    search({ createPanel: findPanel, top: true }),
    highlightSelectionMatches(),
    bracketMatching(),
    indentUnit.of("  "),
    typedOutdent,
    EditorState.tabSize.of(2),
    highlighting,
    editorTheme,
    errorLineField,
    flashField,
    lookField,
    lookLayer,   // each lit element's patch, over the text
    kickField,
    completionExtensions(api, { ...hooks, registerNudge: (f) => { nudgeSlider = f; } }),
    EditorView.updateListener.of((u) => {
      if (u.docChanged) litLines.clear();   // flashField has removed its lit lines for this edit (above), so empty litLines to match (the lit shapes forget what was held: flash-fade.js)
      if (u.docChanged) { const key = keyOf(); for (const r of runs) if (r.key === key) r.changes = r.changes.compose(u.changes); }
      if (u.docChanged || u.viewportChanged || u.geometryChanged) toolbarCheck?.();
      if (u.docChanged || u.transactions.some((t) => t.isUserEvent("select.pointer"))) marking = false;   // an edit or a click lets go of the mark
      if (u.selectionSet || u.docChanged) {
        reportCaret(u.state);
        u.view.dom.classList.toggle("sp-has-selection", !u.state.selection.main.empty);
      }
      if (u.docChanged) workspace.edit(shownBuffer, u.state.doc.toString());   // the workspace keeps it
    }),
  ];

  // the editor's name for a screen reader, as native's "Code Editor Buffer 0", and how to leave it (Tab indents here, as in native)
  const named = (i) => EditorView.contentAttributes.of({ "aria-label": tr("Code Editor Buffer %1", i), "aria-description": tr("Tab indents. F6 moves to the next pane, Shift+F6 to the previous.") });
  const makeState = (doc, i) => EditorState.create({ doc, extensions: [extensions, named(i)] });
  // the editor lives in a shadow root on its mount (./shadow.js): its flashes and scopes, changing as a program
  // plays, are out of sight of a page-wide watcher (an ad blocker's), whose scans of the page otherwise freeze it
  const root = shadowFor(mount);
  const view = new EditorView({ state: makeState(workspace.text(shownBuffer), shownBuffer), parent: root, root });
  // the line numbers are laid out from line heights the editor measured: whatever changes them without the editor
  // hearing of it (a font arriving late, the page's zoom, a text size set while the editor was out of sight) would
  // leave the numbers drifting from their lines, so any change in the code's own size has it measure again
  new ResizeObserver(() => view.requestMeasure()).observe(view.contentDOM);
  const remeasure = () => view.dispatch({ effects: sizeTheme.reconfigure(sizeThemes[sizeTheme.get(view.state) === sizeThemes[0] ? 1 : 0]) });
  document.fonts?.addEventListener?.("loadingdone", () => view.requestMeasure());
  const toolbar = editToolbar(view);
  root.appendChild(toolbar);
  toolbarCheck = ghostToolbar(view, toolbar);
  reportCaret(view.state);

  // the buffer the workspace says, shown: its own state if it has been shown before (its undo kept), and its text as
  // the workspace has it; code put in the buffer showing from outside (a link, a file) is one undoable change
  function show() {
    const key = keyOf(), i = workspace.active, text = workspace.text(i);
    if (key !== shownKey) {
      states.set(shownKey, view.state);
      view.setState(states.get(key) ?? makeState(text, i));
      const moved = i !== shownBuffer;
      shownKey = key; shownBuffer = i;
      hooks.onBuffer?.(i);
      if (moved) announce(tr("Buffer %1", i), false, Announcement.Navigation);
      reportCaret(view.state);
      view.focus();
    }
    if (view.state.doc.toString() !== text) view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text }, userEvent: "input.replace" });
  }
  workspace.subscribe((e) => { if (e.kind === "buffer" || e.kind === "set") show(); });
  const switchBuffer = (i) => workspace.showBuffer(i);

  const rootPx = (name) => parseInt(getComputedStyle(document.documentElement).getPropertyValue(name), 10);
  const fontSize = () => rootPx("--editor-font-size") || 18;
  const clampSmaller = (n) => (Number.isFinite(n) ? Math.max(0, Math.min(LOG_SMALLER.max, Math.round(n))) : LOG_SMALLER.initial);
  let smaller = clampSmaller(parseInt(store.get(LOG_KEY) ?? "", 10));
  // the log and the cues at the code's size less the chosen px: a zoom of what the stylesheet draws at --log-font-base,
  // so all of a line grows with its text. A phone's stylesheet draws both at sizes of its own, so it is redone there
  function applyLogSize() {
    const px = Math.max(LOG_SMALLER.least, fontSize() - smaller);
    document.documentElement.style.setProperty("--log-scale", String(px / (rootPx("--log-font-base") || 13)));
  }
  // whoever shows the code's size (Preferences), told when it changes
  const sizeShown = new Set();
  function sized() {
    applyLogSize();
    remeasure();
    for (const show of sizeShown) show();
  }
  function setFontSize(px) {
    px = Math.max(8, Math.min(40, Math.round(px)));
    document.documentElement.style.setProperty("--editor-font-size", `${px}px`);
    store.set(FONT_KEY, String(px));
    sized();
  }
  // back to the stylesheet's own size, a phone's or a desktop's, and nothing kept
  function resetFontSize() {
    document.documentElement.style.removeProperty("--editor-font-size");
    store.remove(FONT_KEY);
    sized();
  }
  function setLogSmaller(n) {
    smaller = clampSmaller(n);
    store.set(LOG_KEY, String(smaller));
    applyLogSize();
  }
  // the code's size is the editor's alone: none kept, the stylesheet's, whatever a page's head put on the root before
  const saved = parseInt(store.get(FONT_KEY) ?? "", 10);
  if (saved) setFontSize(saved);
  else { document.documentElement.style.removeProperty("--editor-font-size"); applyLogSize(); }
  globalThis.matchMedia?.("(max-width: 760px)").addEventListener("change", applyLogSize);

  // ── Native's editing commands, by their shortcut ids (./shortcuts.js) ──

  // Emacs's mark, as native's SetMark: the caret's moves select from where it
  // was set, until an edit, a click, Escape, Copy or Cut lets it go
  let marking = false;
  const collapse = () => {
    marking = false;
    view.dispatch({ selection: { anchor: view.state.selection.main.head } });
  };
  const moving = (plain, extend) => (v) => (marking ? extend : plain)(v);
  const lines = (n, plain, extend) => (v) => {
    for (let i = 0; i < n; i++) (marking ? extend : plain)(v);
    return true;
  };
  const selectedText = () => { const { from, to } = view.state.selection.main; return view.state.sliceDoc(from, to); };
  // Cut and Copy go to the clipboard and the kill ring, which Paste falls back on when the browser keeps the clipboard to itself
  const toClipboard = (text) => {
    killRing = text;
    try { navigator.clipboard.writeText(text).catch(() => {}); } catch {}
  };
  const docsWord = () => selectedText().trim() || wordAtCaret(view.state);

  // native's cutLineFromPoint: to the end of the line, or with only space left, the line break too
  function cutToEnd(v) {
    const pos = v.state.selection.main.head, line = v.state.doc.lineAt(pos);
    const to = /^\s*$/.test(v.state.sliceDoc(pos, line.to)) && line.to < v.state.doc.length ? line.to + 1 : line.to;
    if (to > pos) {
      toClipboard(v.state.sliceDoc(pos, to));
      v.dispatch({ changes: { from: pos, to }, userEvent: "delete.cut" });
    }
    return true;
  }

  // native's upcaseWordOrSelection and downcaseWordOrSelection: the selection, or to the end of the word with the caret after it
  function changeCase(v, upper) {
    const range = v.state.selection.main;
    const from = range.from, to = range.empty ? v.moveByGroup(range, true).head : range.to;
    const text = v.state.sliceDoc(from, to);
    const insert = upper ? text.toUpperCase() : text.toLowerCase();
    v.dispatch({ changes: { from, to, insert }, ...(range.empty ? { selection: { anchor: from + insert.length } } : {}), userEvent: "input" });
    marking = false;
    return true;
  }

  async function paste(v) {
    let text = "";
    try { text = await navigator.clipboard.readText(); } catch { /* the browser said no */ }
    text ||= killRing;
    if (text) v.dispatch({ ...v.state.replaceSelection(text), userEvent: "input.paste", scrollIntoView: true });
    marking = false;
  }

  const COMMANDS = {
    Align: reindentBuffer,
    Comment: toggleComment,
    // in the find bar Find searches again, as native's emacs Ctrl+S does there
    Find: (v, { inSearch }) => (inSearch ? findNextSaid(v) : openSearchPanel(v)),
    FindNext: findNextSaid,
    FindPrev: findPreviousSaid,
    Transpose: transposeChars,
    ShiftUp: moveLineUp,
    ShiftDown: moveLineDown,
    SetMark: (v) => {
      marking = true;
      v.dispatch({ selection: { anchor: v.state.selection.main.head } });
      return true;
    },
    TriggerAutocomplete: (v) => toggleCompletionDocs(v) || startCompletion(v),   // again, with the small popup up: its docs, or the list back
    // native's showCompletionDocs: the docs for the completion chosen, or else for the word;
    // a screen reader hears the chosen row's doc (native's announceCompletionDetails)
    // With no list up it is opened at the caret first, as native's does, so the doc read is the one for here.
    ReadCompletionDetails: (v) => {
      const read = () => {
        const c = selectedCompletion(v.state);
        hooks.showDocs?.(c ? c.label.replace(/:$/, "") : docsWord());
        const said = c && completionDocText(c);
        if (said) announce(said, true, Announcement.Navigation);
      };
      if (completionStatus(v.state) === "active") { read(); return true; }
      startCompletion(v);
      // the list comes a moment later (its source runs): read once it is there, or the word's docs if none comes
      let tries = 0;
      const wait = () => (completionStatus(v.state) === "active" || ++tries > 20 ? read() : requestAnimationFrame(wait));
      requestAnimationFrame(wait);
      return true;
    },
    ContextualDocs: () => (hooks.showDocs?.(docsWord()), true),
    // while the completion popup is up, Down and Up move through it
    // (a slider over the value: Down and Up step it, as the arrows do)
    Down: (v) => nudgeSlider(v, -1) || moveCompletion(v, 1) || moving(cursorLineDown, selectLineDown)(v),
    Up: (v) => nudgeSlider(v, 1) || moveCompletion(v, -1) || moving(cursorLineUp, selectLineUp)(v),
    DownTen: lines(10, cursorLineDown, selectLineDown),
    UpTen: lines(10, cursorLineUp, selectLineUp),
    CutToEnd: cutToEnd,
    Copy: () => {
      const t = selectedText();
      if (t) toClipboard(t);
      collapse();
      return true;
    },
    Cut: (v) => {
      const t = selectedText();
      if (t) {
        toClipboard(t);
        v.dispatch({ ...v.state.replaceSelection(""), userEvent: "delete.cut" });
      }
      marking = false;
      return true;
    },
    Paste: (v) => (paste(v), true),
    Right: moving(cursorCharForward, selectCharForward),
    Left: moving(cursorCharBackward, selectCharBackward),
    DeleteForward: deleteCharForward,
    DeleteBackward: deleteCharBackward,
    LineStart: moving(cursorLineBoundaryBackward, selectLineBoundaryBackward),
    LineEnd: moving(cursorLineBoundaryForward, selectLineBoundaryForward),
    DocStart: moving(cursorDocStart, selectDocStart),
    DocEnd: moving(cursorDocEnd, selectDocEnd),
    WordRight: moving(cursorGroupForward, selectGroupForward),
    WordLeft: moving(cursorGroupBackward, selectGroupBackward),
    SelectLineStart: selectLineBoundaryBackward,
    SelectLineEnd: selectLineBoundaryForward,
    SelectWordRight: selectGroupForward,
    SelectWordLeft: selectGroupBackward,
    SelectDocStart: selectDocStart,
    SelectDocEnd: selectDocEnd,
    CenterVertically: (v) => (v.dispatch({ effects: EditorView.scrollIntoView(v.state.selection.main.head, { y: "center" }) }), true),
    Undo: undo,
    Redo: redo,
    SelectAll: selectAll,
    DeleteWordRight: deleteGroupForward,
    DeleteWordLeft: deleteGroupBackward,
    UpcaseWord: (v) => changeCase(v, true),
    DowncaseWord: (v) => changeCase(v, false),
  };

  return {
    view,
    /** Where the completion list is ("active", "pending" while its source answers, or null with none): read by the
     *  browser checks, which wait for it rather than for an amount of time. */
    completionStatus() { return completionStatus(view.state); },
    /** The editor steps aside (a page over it): its completion and its focus go, so nothing of it floats over what covers it. */
    aside() { closeCompletion(view); view.contentDOM.blur(); },
    /** Runs one of native's editing commands by its shortcut id (./shortcuts.js); false when it is not the editor's. */
    command(id, context = {}) {
      const run = COMMANDS[id];
      if (!run) return false;
      run(view, context);
      return true;
    },
    /** The edit toolbar's titles with their shortcuts: title(text, command) gives each one. */
    titleKeys(title) {
      for (const b of root.querySelectorAll(".sp-edit-btn")) {
        b.title = title(b.dataset.text, b.dataset.command);
        b.setAttribute("aria-label", b.title);
      }
      setDocsKey(title("", "TriggerAutocomplete").trim().replace(/^\((.*)\)$/, "$1"));   // the completion popup's List | Docs key: the trigger's, bare
    },
    get active() { return workspace.active; },
    get size() { return workspace.size; },
    switchBuffer,
    /** Buffer i's text, the current one's live, the others' as last left. */
    bufferText: (i) => workspace.text(i),
    getCode: () => view.state.doc.toString(),
    /** Replaces the buffer's text as one undoable change. */
    setCode(code) {
      view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: code }, userEvent: "input.replace" });
    },
    /** Code put in as lines of its own: at the caret when it is at a line's start, else under the caret's line, which
     *  is never split in two. The caret ends after it, the view goes there, and the new lines flash. */
    insertAtCursor(code) {
      const { state } = view;
      const pos = state.selection.main.head, line = state.doc.lineAt(pos), body = code.replace(/\n$/, "");
      const here = pos === line.from;
      const change = here ? { from: pos, insert: body + "\n" } : { from: line.to, insert: "\n" + body };
      const first = here ? line.number : line.number + 1, count = body.split("\n").length;
      view.dispatch({ changes: change, selection: { anchor: here ? pos + body.length + 1 : line.to + 1 + body.length }, scrollIntoView: true, userEvent: "input" });
      view.focus();
      flash(new Map(Array.from({ length: count }, (_, i) => [first + i, "sound"])));
    },
    /** The error's line lit, and where on it (from, to: columns) underlined; the view goes to it. */
    markError(line, from, to) {
      view.dispatch({ effects: setErrorLine.of(from != null ? { line, from, to } : line) });
      if (line) view.dispatch({ effects: EditorView.scrollIntoView(view.state.doc.line(Math.min(Math.max(1, line), view.state.doc.lines)).from, { y: "center" }) });
    },
    /** The code scrolled so `line` (1-based) is its first line on show; the caret stays where it is. */
    showFrom(line) {
      view.dispatch({ effects: EditorView.scrollIntoView(view.state.doc.line(Math.min(Math.max(1, line), view.state.doc.lines)).from, { y: "start" }) });
    },
    /** The caret to line, column (1-based line, 0-based column), the editor focused. */
    goTo(line, col = 0) {
      const l = view.state.doc.line(Math.min(Math.max(1, line), view.state.doc.lines));
      view.dispatch({ selection: { anchor: l.from + Math.min(col, l.length) }, scrollIntoView: true });
      view.focus();
    },
    /** A line's text as it is now (1-based), or null past the end. */
    lineText: (line) => (line >= 1 && line <= view.state.doc.lines ? view.state.doc.line(line).text : null),
    /** An error card's fix: { line, from, to, insert } (columns in the line) as one undoable edit, the caret after it. */
    applyFix({ line, from, to, insert }) {
      const l = view.state.doc.line(line);
      const a = l.from + from, b = l.from + to;
      view.dispatch({ changes: { from: a, to: b, insert }, selection: { anchor: a + insert.length }, scrollIntoView: true, userEvent: "input" });
      view.focus();
    },
    clearError() { view.dispatch({ effects: setErrorLine.of(null) }); },
    /** The run's kick: the line numbers flare and thump like a beat (style.css), and the code it ran flashes
     * (run-kick.js): all of it, as one shape under the lit lines' own, since all of it was run. Each Run starts it
     * again, however fast they come. How the shape looks is the Flash style's (style.css). */
    /** Run's flash on the code; `edges`, the Clockwork style's: every lit shape's edge flashes with it (flash-fade.js runEdge). */
    flash({ edges = false } = {}) {
      if (edges) fades.runEdge(getComputedStyle(view.dom).getPropertyValue(runFlash.plain ? "--WindowForeground" : "--HighlightedBackground").trim());   // in Run's own colour (run-kick.js)
      clearTimeout(flashTimer);
      view.dom.classList.remove("sp-run-flash");
      view.dom.classList.toggle("sp-run-ink", !runFlash.plain);   // the letters recoloured to read on a bright wash (style.css sp-ink)
      void view.dom.offsetWidth;
      view.dom.classList.add("sp-run-flash");
      kicks.start();
      const id = ++kickSeq;
      view.dispatch({ effects: kickCode.of(id) });
      flashTimer = setTimeout(() => { view.dom.classList.remove("sp-run-flash"); view.dispatch({ effects: dropKick.of(id) }); }, kicks.ms());
    },
    /** Flash glow on code: a lit shape drawn with its glow, or without. The shapes lit now are drawn again. */
    setFlashGlow(on) {
      if (on === glow) return;
      glow = on;
      view.dispatch({ effects: fades.regroup.of(null) });
    },
    /** A line flashes, as native's code flash (./flash.js): its code washed, fading after the hit (flashField). */
    flashLine(line, by = "sound") { flash(new Map([[line, by]])); },
    /** Lines that sounded at one moment (main.js flashLine), line -> what lit it: lit together and fading as one.
     *  `ran`: the run they are from, so lines moved by an edit since are followed (lineNow). */
    flashLines(lines, ran = null, joined = new Set()) {
      const run = ran != null ? runs.find((r) => r.id === ran && r.key === keyOf()) : null;
      if (run && !run.changes.empty) {   // its lines where they are now (lineNow), the first kind kept where two meet
        const now = new Map(), still = new Set();
        for (const [n, by] of lines) { const m = lineNow(run, n); if (m != null && !now.has(m)) now.set(m, by); }
        // a line joined to the one before while the two are still neighbours
        for (const n of joined) { const m = lineNow(run, n); if (m != null && lineNow(run, n - 1) === m - 1) still.add(m); }
        lines = now;
        joined = still;
      }
      if (lines.size) flash(lines, joined);
    },
    /** The lines to keep lit between their flashes: what each started is still going (main.js paintHeld,
     *  alive-lines.js). `entries`: all of them, each time, [{ ran, line, by }], a line as its run's code had it; a
     *  block's header brings the line its block ends on. Lines newly held light, without a flash; lines no longer
     *  held fade out. */
    setHeld(entries) {
      const lines = new Map();
      for (const { ran, line, by } of entries) {
        const run = ran != null ? runs.find((r) => r.id === ran && r.key === keyOf()) : null;
        const n = run && !run.changes.empty ? lineNow(run, line) : line;
        if (n != null && !lines.has(n)) lines.set(n, by);
      }
      fades.keep(lines, view.state.doc);   // a card's are kept by the same (ui/card.js)
    },
    /** An element a written list gave (main.js lookAt), lit where it is written in the code as it ran, followed to
     *  where that is now. `look`: the record's places (look-spans.js lookSpan). */
    lookAt(look, ran = null) {
      const run = ran != null ? runs.find((r) => r.id === ran && r.key === keyOf()) : null;
      const code = run ? (run.code ??= run.doc.toString()) : view.state.doc.toString();
      const now = (pos, side) => (run && !run.changes.empty ? run.changes.mapPos(pos, side, MapMode.TrackDel) : pos);
      const s = lookSpan(code, look);
      if (!s) return;
      const list = now(s.list, 1), from = now(s.from, 1), to = now(s.to, -1);
      if (list == null || from == null || to == null || from >= to || to > view.state.doc.length) return;
      const light = lookLight(list, look), at = performance.now();
      // the place: known already, or made now (the one change to the editor's state a place ever asks for)
      let place = view.state.field(lookField).find((p) => p.from === from && p.to === to);
      if (!place) view.dispatch({ effects: addLookPlace.of((place = { id: ++lookIds, from, to, text: view.state.sliceDoc(from, to) })) });
      const was = lookLit.get(light);
      if (was !== place.id) {
        if (was != null) lookOff(was, at);
        lookOn(place.id, at);
        lookLit.set(light, place.id);
      }
      const read = lookHold(lookReads.get(light), at);
      lookReads.set(light, read);
      flashWaits.after(read.hold, () => {
        if (lookReads.get(light) !== read) return;   // read again since: that look holds it
        lookReads.delete(light);
        lookOff(lookLit.get(light), performance.now());
        lookLit.delete(light);
      });
    },
    /** Every list's light out: the runs have stopped. */
    clearLooks() { lookReads.clear(); lookLit.clear(); lookFades.clear(); lookInks.clear(); lookBoxes.clear(); if (view.state.field(lookField).length) view.dispatch({ effects: clearLooks.of(null) }); },
    /** The theme has changed: the colours the lit elements are written in are read again. */
    lookColoursChanged() { lookInks.clear(); if (view.state.field(lookField).length) view.dispatch({ effects: redrawLooks.of(null) }); },
    /** A Run of the code as it is now (main.js play): its id, for the flashes of what it runs (flashLines). */
    ranCode() {
      runs.push({ id: ++runIds, key: keyOf(), doc: view.state.doc, changes: ChangeSet.empty(view.state.doc.length) });
      if (runs.length > RUNS_KEPT) runs.shift();
      return runIds;
    },
    /** Flash fade (main.js flashPrefs): how long a line's flash takes to fade after each sound, in ms. */
    setFlashFade(ms) { fadeMs = Math.max(FLASH_FADE.least, Number(ms) || FLASH_FADE.ms); },
    /** List element trail (main.js flashPrefs): how long the element a list's light leaves takes to fade out, in ms. */
    setLookTrail(ms) { const n = Number(ms); lookTrailMs = Number.isFinite(n) ? Math.min(LOOK_TRAIL.most, Math.max(LOOK_TRAIL.least, n)) : LOOK_TRAIL.ms; },
    /** Run's flash on the code (run-kick.js): with a border round it, and the border glowing. */
    setRunFlash({ border, glow, bright = true }) { runFlash = { border: !!border, glow: !!glow, plain: !bright }; },
    /** The live loops with a scope stream, drawn after their header lines: [{ name, slot }] (./loopscope.js). */
    setLoopScopes(list) { view.dispatch({ effects: setLoopScopes.of(list) }); },
    /** The buffer's lines with a thread held on a sync: [{line, key, who}]. */
    setWaits(list) { view.dispatch({ effects: setWaits.of(list) }); },
    goToLine(line) {
      const n = Math.min(Math.max(1, line), view.state.doc.lines);
      const l = view.state.doc.line(n);
      view.dispatch({ selection: { anchor: l.from, head: l.to }, effects: EditorView.scrollIntoView(l.from, { y: "center" }) });
      view.focus();
    },
    fontSize,
    setFontSize,
    resetFontSize,
    onFontSize: (show) => { sizeShown.add(show); return () => sizeShown.delete(show); },
    logSmaller: () => smaller,
    setLogSmaller,
    focus: () => view.focus(),
  };
}
