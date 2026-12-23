// SPDX-License-Identifier: AGPL-3.0-or-later
// Native Sonic Pi's completion popup (app/gui/widgets/completion_popup.cpp),
// on CodeMirror's autocomplete: what to offer comes from ./api.js; the popup
// ranks it with native's fuzzy tiers and shows native's detail pane — the
// summary, a usage card, the doc — with its modes: notes on a piano, chords
// and scales lit on it, synths and FX to audition, samples to play. Native's
// slider mode is a slider over the value under the caret, which edits the
// buffer as it moves.
import { tr } from "../i18n.js";
import { autocompletion, startCompletion, completionStatus, currentCompletions, selectedCompletion, selectedCompletionIndex, setSelectedCompletion, acceptCompletion, closeCompletion } from "@codemirror/autocomplete";
import { announce, Announcement } from "../announce.js";
import { EditorView, ViewPlugin, showTooltip, tooltips, keymap, repositionTooltips } from "@codemirror/view";
import { StateField, StateEffect, Prec } from "@codemirror/state";
import { scanLineToCaret, caretAfterClosedValue, fuzzyMatch, tokenEndAtCaret, lineToContext, isCompleteWord, keepsRestOfWord } from "./context.js";
import { synthAt } from "./api.js";
import { renderCode } from "../highlight.js";

import { piano, noteName, BLACK } from "../ui/piano.js";   // the one keyboard, swept as well as pressed
import { pitchClock, stepPattern, grandStaff, frequencyWave, pianoRange } from "../ui/theory.js";
import { icon } from "../icons.js";
export { piano, noteName };

// Slider mode's slider put away (Escape, Ctrl-G): gone while the caret stays on the value it was over
const dismissSlider = StateEffect.define();
// Tab takes hold of the slider (the keys step it) and lets go again: until it is held it rests faded, and the arrows
// are the code's
const holdSlider = StateEffect.define();
/** The slider put away, if one is up: true when it was (the key is taken), false when there was none. */
export function hideSlider(view) {
  if (!view.dom.querySelector(".sp-slider")) return false;
  view.dispatch({ effects: dismissSlider.of(null) });
  return true;
}

// The popup has two shapes, by the room the editor has (popupShape, below, says which on the editor: data-ac):
//
//   roomy   the editor at least ROOMY wide: the chosen word's docs beside the list, as native's one box — no taller
//           than half the window, so it has room on one side of its line or the other, whatever the editor's height
//           (over a panel open under a short editor: Sam, 13 Dec 2026), its docs no wider than 45% of the editor
//   small   a phone, a narrow editor, a window zoomed in: the list alone, five rows, with a head
//           over it — a List | Docs switch and the chosen word's summary. Docs shows the word's docs in the list's
//           place; they never cover the code unasked. Kept to the editor's own box, so it runs under neither the
//           docked keyboard (keyboard.js) nor the panel below.
const ROOMY = { width: 700 };
const windowHeight = (view) => view.dom.ownerDocument.documentElement.clientHeight;
const small = (view) => view.dom.dataset.ac === "small";
const INFO_MARGIN = 8;
const STACK_MIN = 160;   // the least room for docs joined to a list of a row or two, beyond it from the caret's line
const INFO_GAP = 4;      // between the caret's line and docs on the line's other side from their list
const PANE_MAX = 470;   // the tallest the docs are, where the editor has more than twice that
// A size the roomy popup has been dragged to by the corner of its docs (popupShape): the docs' width and the list's
// rows, kept from visit to visit. Within these bounds, whatever the editor's size has become since.
const SIZE_KEY = "sp-ac-size", GRIP = 16;
const SIZED = { rows: 3, width: 220, ofWidth: 0.6, ofHeight: 0.5 };
const keptSize = {
  get: () => { try { const s = JSON.parse(localStorage.getItem(SIZE_KEY)); return s && s.w > 0 && s.rows > 0 ? { w: s.w, rows: s.rows } : null; } catch { return null; } },
  set: (s) => { try { if (s) localStorage.setItem(SIZE_KEY, JSON.stringify(s)); else localStorage.removeItem(SIZE_KEY); } catch {} },
};

function tooltipSpace(view) {
  const doc = view.dom.ownerDocument.documentElement;
  if (!small(view)) return { top: 0, left: 0, bottom: doc.clientHeight, right: doc.clientWidth };
  const r = view.scrollDOM.getBoundingClientRect();
  const bar = parseFloat(getComputedStyle(view.dom).getPropertyValue("--editor-top-h")) || 0;   // the toolbar over the code's top (style.css #editor-column)
  return { top: r.top + bar, left: 0, bottom: r.bottom, right: doc.clientWidth };
}

function positionInfo(view, list, option, info, space, tooltip) {
  // small: the docs are a part of the box, in the list's place when asked for: laid out by the stylesheet, not placed
  if (small(view)) { tooltip.style.minWidth = tooltip.style.minHeight = ""; return { style: "", class: "sp-cinfo-inline" }; }
  const listH = list.bottom - list.top;
  // The editor's zoom, which CodeMirror reads off its content and snaps to 1 when there is none. Not the box's own
  // rect against its offsetWidth: offsetWidth is whole pixels, so at a fractional width that ratio came out just over 1,
  // then just under, the min-width set from it changed each time, and the box was placed again about 15 times a
  // second for as long as it was up, its docs a pixel taller each time.
  const { scaleX, scaleY } = view;
  const infoW = info.right - info.left, infoH = info.bottom - info.top;
  const paneMax = Math.min(PANE_MAX, windowHeight(view) / 2);
  const widest = view.dom.hasAttribute("data-ac-sized") ? parseFloat(view.dom.style.getPropertyValue("--ac-info-w")) || 400 : 400;
  // CodeMirror's own placement (autocomplete's defaultPositionInfo, which it does not export):
  // beside the list on whichever side has the room, else narrow, under or over the selected row
  let left = false, narrow = false, side = "top", offset, maxWidth;
  const spaceLeft = list.left - space.left, spaceRight = space.right - list.right;
  if (spaceRight < Math.min(infoW, spaceLeft)) left = true;
  if (infoW <= (left ? spaceLeft : spaceRight)) {
    offset = -2;   // native's: one box with the list — the pane's top on the list's top border, its height the list's (below), so the two tops are one line
    maxWidth = Math.min(widest, left ? spaceLeft : spaceRight);
  } else {
    narrow = true;
    maxWidth = Math.min(400, space.right - list.left - 30);
    const spaceBelow = space.bottom - list.bottom;
    if (spaceBelow >= infoH || spaceBelow > list.top) offset = option.bottom - list.top;
    else { side = "bottom"; offset = list.bottom - option.top; }
  }
  // the pane's own height from its content (not its box, which the last row's height set)
  const pane = tooltip.querySelector(".cm-completionInfo"), words = pane?.querySelector(".sp-cinfo-scroll"), acts = pane?.querySelector(".sp-cinfo-actions");
  const cs = pane && getComputedStyle(pane);
  const natural = words ? words.scrollHeight + (acts?.offsetHeight ?? 0) + parseFloat(cs.borderTopWidth) + parseFloat(cs.borderBottomWidth) : infoH;
  // a list of a row or two beside a tall pane would be stretched to an empty column: the pane goes under the list
  // instead, the two the same width, one box (over it when there is more room there)
  const rows = tooltip.querySelectorAll(":scope > ul > li").length;
  if (rows <= 2 && natural > listH * 1.5) {
    // the box widened to the pane's width first (its inside: min-width), then measured as it now is — list, the
    // box's outer edge from before, may be the last placement's width
    const bw = parseFloat(getComputedStyle(tooltip).borderLeftWidth) || 0;
    tooltip.style.minHeight = "";
    tooltip.style.minWidth = `${(Math.min(440, space.right - list.left - INFO_MARGIN) - 2 * bw) / scaleX}px`;
    const box = tooltip.getBoundingClientRect();
    // The docs never cover the caret's line (Sam, 14 Dec 2026: "the autocomplete hides my cursor"). They go beyond the
    // list, on its side away from the line: under a list that CodeMirror put under the line, over one it put over it.
    // With less than STACK_MIN there and more room on the line's other side, they go there instead, a box of their own.
    const listOver = tooltip.classList.contains("cm-tooltip-above");
    const beyond = listOver ? box.top - space.top : space.bottom - box.bottom;
    const caret = view.coordsAtPos(view.state.selection.main.head);
    const across = caret ? (listOver ? space.bottom - caret.bottom : caret.top - space.top) - INFO_GAP : 0;
    const apart = beyond < Math.min(natural, STACK_MIN) + INFO_MARGIN && across > beyond;
    const under = apart ? listOver : !listOver;
    const h = Math.min(natural, paneMax, (apart ? across : beyond) - INFO_MARGIN);
    // placed from the box's inside: its sides on the box's sides; joined, its top border lying on the box's bottom one
    // (or its bottom on the box's top); apart, INFO_GAP from the caret's line
    const offset = !apart ? box.height - 2 * bw : under ? caret.bottom + INFO_GAP - box.top - bw : box.bottom - bw - (caret.top - INFO_GAP);
    return {
      style: `${under ? "top" : "bottom"}: ${offset / scaleY}px; left: ${-bw / scaleX}px; width: ${box.width / scaleX}px; max-width: none; height: ${h / scaleY}px; max-height: none`,
      class: apart ? "sp-cinfo-apart" : under ? "sp-cinfo-under" : "sp-cinfo-over",
    };
  }
  tooltip.style.minWidth = "";
  tooltip.style.minHeight = "";
  // beside the list, as native's one box: the pane the box's own height, whichever row is chosen (the box has a least
  // height and the list a greatest, style.css: neither moves as the selection does), its words scrolling within it
  if (!narrow) return { style: `${side}: ${offset / scaleY}px; max-width: ${maxWidth / scaleX}px; height: ${listH / scaleY}px; max-height: none`, class: "cm-completionInfo-" + (left ? "left" : "right") };
  return {
    style: `${side}: ${offset / scaleY}px; max-width: ${maxWidth / scaleX}px`,
    class: "cm-completionInfo-" + (narrow ? "right-narrow" : left ? "left" : "right"),
  };
}

/** Native's slider grid: two decimal places finer than the range's magnitude. */
export const gridFor = (lo, hi) => Math.pow(10, Math.floor(Math.log10(hi - lo)) - 2);
export function formatValue(value, lo, hi) {
  const decimals = Math.max(0, -(Math.floor(Math.log10(hi - lo)) - 2));
  return String(Number(Number(value).toFixed(decimals)));
}

const el = (tag, cls, text) => {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text != null) e.textContent = text;
  return e;
};

const miniButton = (label, onClick, tip = null) => {
  const b = el("button", "sp-mini-btn", label);
  b.type = "button";
  if (tip) b.title = tip;   // native's completion popup's words on hover
  b.addEventListener("mousedown", (e) => { e.preventDefault(); onClick(); });
  return b;
};

/**
 * Native's detail pane for one row. CodeMirror names it as the row's
 * description, so everything in it is hidden from a screen reader (native
 * prunes its pane from the accessibility tree too): the row itself says the
 * name, kind and summary, and Ctrl+I reads the doc (completionDocText).
 */
// A row's title, over its docs and in the small popup's head: its summary in lower case (an acronym keeps its
// capitals: "MIDI note on"); a note's number and name; an opt's own name
const titleFor = (it) => (it.kind === "note" ? `${it.text}  ·  ${it.summary}` : it.kind === "opt" ? it.text : (it.summary || it.text).replace(/^(?:A\b|[A-Z](?=[a-z]+\b))/, (c) => c.toLowerCase()));   // its first word only: "a loop", not "A loop"; "use Ableton Link"; an acronym kept

function detailFor(it, hooks) {
  // A cue has no documentation: its name is already the row, and repeating it in the panel says nothing. What is
  // worth knowing is what it last carried, so that is the panel — and where there is nothing to say, there is no
  // panel at all.
  if (it.kind === "cue") {
    const last = hooks.cueValue?.(it.text);
    if (last == null || last === "") return null;
    const root = el("div", "sp-cinfo");
    root.appendChild(el("div", "sp-cinfo-title", tr("last carried")));
    root.appendChild(el("div", "sp-cinfo-cue-val", String(last)));
    return root;
  }
  const root = el("div", "sp-cinfo");
  // an opt's summary is its doc's first sentence (api.js optSummary), which the doc below says: its title is its name
  root.appendChild(el("div", "sp-cinfo-title", titleFor(it)));
  const web = hooks.webSupport?.(it.text);   // a function the web build does not have: said before anything else
  if (web) root.appendChild(el("p", "doc-unsupported sp-cinfo-web", web.kind === "never" ? tr("Never on the web: %1.", web.reason) : tr("Not on the web yet: %1.", web.reason)));
  if (it.usage) {
    const card = el("div", "sp-cinfo-usage");
    card.appendChild(renderCode(it.usage));
    root.appendChild(card);
  }
  const actions = el("div", "sp-cinfo-actions");
  if (it.kind === "note" && it.intervals?.every(Number.isInteger)) {   // a makam's notes are between the keys: the note's own docs
    const tonic = it.note;
    const notes = it.intervals.map((i) => tonic + i);
    root.appendChild(piano({ from: tonic - (tonic % 12), to: Math.max(tonic - (tonic % 12) + 23, Math.max(...notes) + (11 - (Math.max(...notes) % 12))), lit: new Set(notes), root: tonic, onKey: (n) => hooks.playNote?.(n) }));
  } else if (it.kind === "note") {
    // a note's pictures (ui/theory.js): written on the grand staff as its name spells it (a number's as its row names
    // it), its frequency and wave, its place on a piano; the keyboard to play it is the list's own (notePiano)
    const figure = el("div", "sp-note-figure"), staff = grandStaff((it.text.startsWith(":") ? it.text : it.summary).slice(1));
    if (staff) figure.append(staff);
    figure.append(el("div", "sp-docs-label", tr("Frequency")), frequencyWave(it.note), el("div", "sp-docs-label", tr("On a piano")), pianoRange(it.note));
    root.appendChild(figure);
  } else if ((it.kind === "chord" || it.kind === "scale") && it.intervals) {
    const tonic = it.note ?? 60;
    const notes = it.intervals.map((i) => tonic + i);
    const top = Math.max(...notes);
    // its pictures: the pitch-class clock first, its notes named from the tonic as the code gives it (a chord's by its
    // degrees), the step pattern beside it, the keyboard under them (ui/theory.js). A makam's notes fall between the
    // semitones: its steps are commas, which the docs say, and the keyboard, which has none of its notes, is left out.
    const figure = el("div", "sp-theory"), between = it.intervals.some((i) => i !== Math.round(i));
    figure.append(pitchClock(it.intervals, { size: 128, tonic, name: it.tonicName, chord: it.kind === "chord" ? it.chord ?? "" : null }), stepPattern(it.intervals, { width: 160, height: 128 }));
    root.appendChild(figure);
    if (between) root.appendChild(el("div", "sp-docs-label", tr("Steps in commas, 53 to an octave")));
    else root.appendChild(piano({ from: tonic - (tonic % 12), to: Math.max(tonic - (tonic % 12) + 23, top + (11 - (top % 12))), lit: new Set(notes), root: tonic, onKey: (n) => hooks.playNote?.(n), keyWidth: 20, keyHeight: 60 }));
    actions.appendChild(miniButton(it.kind === "chord" ? tr("▶ Play chord") : tr("▶ Play scale"), () => (it.kind === "chord" ? hooks.playChord : hooks.playScale)?.(notes)));
  } else if (it.kind === "synth") {
    // its keys are how it is heard: pressed, or swept across
    const name = it.text.replace(/^:/, "");
    root.appendChild(piano({ from: 48, to: 71, onKey: (n) => hooks.playNote?.(n, { synth: name }) }));
    actions.appendChild(miniButton(tr("Docs"), () => hooks.showDocs?.(it.text, "synths"), tr("Open the help pane for this entry")));
  } else if (it.kind === "fx") {
    // and an FX's, a note played through it
    const name = it.text.replace(/^:/, "");
    root.appendChild(piano({ from: 48, to: 71, onKey: (n) => hooks.playNote?.(n, { fx: name }) }));
    actions.appendChild(miniButton(tr("Docs"), () => hooks.showDocs?.(it.text, "fx"), tr("Open the help pane for this entry")));
  } else if (it.kind === "sample") {
    actions.classList.add("sp-cinfo-listen");   // kept under the small popup's list (style.css): each sample heard without leaving the list
    actions.appendChild(miniButton("▶ Play", () => hooks.playSample?.(it.text.replace(/^:/, "")), tr("Play this sample")));
  } else if (it.kind === "range") {
    const bar = el("div", "sp-rangebar");
    const mark = el("i");
    mark.style.left = `${((it.rdefault - it.rmin) / (it.rmax - it.rmin)) * 100}%`;
    bar.appendChild(mark);
    root.appendChild(el("div", "sp-cinfo-range", `${formatValue(it.rmin, it.rmin, it.rmax)} … ${formatValue(it.rmax, it.rmin, it.rmax)}`));
    root.appendChild(bar);
  } else if (it.kind === "fn") {
    actions.appendChild(miniButton(tr("Docs ↗"), () => hooks.showDocs?.(it.text, "lang"), tr("Open the help pane for this entry")));
  }
  if (it.doc) {
    const doc = el("div", "sp-doc sp-cinfo-doc");
    doc.innerHTML = it.doc;
    root.appendChild(doc);
  }
  // after the doc, as native's pane ends with its Docs button
  // the words scroll on their own; the actions stand in a row of their own under them, never over them (native's)
  const scroll = el("div", "sp-cinfo-scroll");
  scroll.append(...root.childNodes);
  root.appendChild(scroll);
  if (actions.childElementCount) root.appendChild(actions);
  for (const c of root.children) c.setAttribute("aria-hidden", "true");
  for (const b of root.querySelectorAll("button")) b.tabIndex = -1;
  return root;
}

/**
 * The doc behind one row as plain text, for a screen reader on demand (native's
 * CompletionPopup::currentDoc): the usage line first, then the doc's words.
 */
export function completionDocText(completion) {
  const it = completion?.data;
  if (!it) return "";
  let text = it.usage ? `${tr("Usage: %1.", it.usage)} ` : "";
  if (it.doc) {
    const div = document.createElement("div");
    // a pause where the doc breaks: its paragraphs, rows and headings, and each opt's name from its doc
    div.innerHTML = it.doc.replace(/<\/(p|li|tr|div|h[1-6]|dt|dd|pre)>/gi, ". $&").replace(/<\/(td|th)>|<br\s*\/?>/gi, ", $&");
    text += div.textContent.replace(/\s+/g, " ").replace(/(\s*[.,])+\s*\./g, ".").replace(/,\s*\./g, ".").replace(/^[\s.,]+/, "");
  }
  return text.trim();
}

/** The list's selection moved by `delta` rows, as native's moveSelection: held at the ends (it does not wrap), and
 * nothing changes there, so nothing is said. True when a list is up (the key is taken either way). */
// The trigger key as the chosen layout binds it ("⌃Space"; "" when it has none, or one the page cannot have), the
// shortcut in the small popup's switch's tips (tooltip.js: its chip; editor.js titleKeys sets it)
let docsKey = "";
export const setDocsKey = (label) => { docsKey = label; };
// The trigger key again, with the small popup up: its docs in the list's place, or the list back (VS Code's ⌃Space).
// A screen reader hears which. False with no small popup up, so the key opens one.
export function toggleCompletionDocs(view) {
  const shape = view.plugin(popupShape);
  if (!shape || !small(view) || completionStatus(view.state) !== "active") return false;
  shape.show(!shape.docs);
  const c = selectedCompletion(view.state);
  announce(shape.docs ? (c && completionDocText(c)) || tr("Docs") : tr("List"), true, Announcement.Navigation);
  return true;
}
export function moveCompletion(view, delta) {
  if (completionStatus(view.state) !== "active") return false;
  const n = currentCompletions(view.state).length, at = selectedCompletionIndex(view.state) ?? 0;
  const to = Math.max(0, Math.min(n - 1, at + delta));
  if (to !== at) view.dispatch({ effects: setSelectedCompletion(to) });
  return true;
}

/** What a screen reader hears for a row, as native's CompletionPopup::currentAnnouncement: "prophet, synth, The
 * Prophet, 1 of 5" — its name, kind, summary (the detail it cannot see in the docs pane) and its place in the list. */
export function rowAnnouncement(completion, at, total) {
  const it = completion.data;
  const parts = [completion.label, KIND_LABEL[completion.type] ?? ""];
  if (it?.summary && it.summary !== completion.label) parts.push(it.summary);
  parts.push(tr("%1 of %2", at + 1, total));
  return parts.filter(Boolean).join(", ");
}

// Each row's kind as native's icon: λ for a function, and one for each other kind
const KIND_ICON = { fn: "λ", opt: ":", optval: "=", range: "↔", note: "♪", synth: "∿", fx: "≈", sample: "▸", chord: "♫", scale: "♫", tuning: "♮", example: "✎", port: "⇄", cue: "⚑" };
const KIND_LABEL = { fn: tr("function"), opt: tr("opt"), optval: tr("value"), range: tr("range"), note: tr("note"), synth: tr("synth"), fx: tr("fx"), sample: tr("sample"), chord: tr("chord"), scale: tr("scale"), tuning: tr("tuning"), example: tr("example"), port: tr("MIDI port"), cue: tr("cue") };
// a scale's or a chord's badge is its own pitch-class clock (ui/theory.js), the shape its notes make, in place of a
// musical note (Sam, 13 Dec 2026, "swap out the awful music note glyph, and do something much more interesting in
// that space"); every other kind its character
const kindBadge = (c) => {
  const clock = (c.type === "scale" || c.type === "chord") && c.data?.intervals?.length;
  const badge = el("span", `sp-kind-icon k-${c.type}${clock ? " k-clock" : ""}`, clock ? null : KIND_ICON[c.type] ?? "·");
  if (clock) badge.append(pitchClock(c.data.intervals));
  return Object.assign(badge, { title: KIND_LABEL[c.type] ?? "", ariaHidden: "true" });
};

// Native's note list: a keyboard under the rows, in the popup itself (completionpopup.cpp NotePiano). An octave from a
// C to the next (native's is two: Sam, 13 Dec 2026, "maybe too many keys being displayed at once"; one has room for
// wider keys), labelled at each C, the selected note lit and the notes the list holds tinted; ‹ › and the wheel move it
// an octave; a key hovered selects its row, a key pressed puts its note in (a note the list has not got as well —
// the keyboard covers more than a filtered list). Only while the list is notes.
const PIANO_SPAN = 12, PIANO_KEY_HEIGHT = 58;
const notePiano = ViewPlugin.fromClass(class {
  constructor(view) { this.view = view; this.start = null; this.key = ""; this.foot = null; }
  update(u) { if (u.docChanged || u.selectionSet || u.transactions.length) this.view.requestMeasure({ read: () => null, write: () => this.sync() }); }
  destroy() { this.foot?.remove(); }
  notes() {
    const opts = currentCompletions(this.view.state);
    return opts.every((o) => o.type === "note" && Number.isFinite(o.data?.note) && !o.data?.intervals) && opts.length > 1 ? opts : null;
  }
  sync() {
    const view = this.view, tip = view.dom.querySelector(".cm-tooltip-autocomplete");
    const opts = tip && completionStatus(view.state) === "active" ? this.notes() : null;
    if (!opts) { this.foot?.remove(); this.foot = null; this.start = null; this.key = ""; return; }
    const sel = selectedCompletion(view.state)?.data?.note ?? 60;
    // the window keeps still while the lit note is in it, and moves by octaves to reach it
    if (this.start == null || sel < this.start || sel > this.start + PIANO_SPAN) this.start = Math.max(0, Math.min(127 - PIANO_SPAN, sel - (sel % 12)));
    const inList = new Set(opts.map((o) => o.data.note));
    const key = `${this.start}|${inList.size}|${[...inList][0]}|${tip.clientWidth}`;
    if (this.foot?.isConnected && key === this.key) return this.light(sel);   // the same keys: only the lit one moves, so the key under the pointer stays itself
    this.key = key;
    if (!this.foot || this.foot.parentNode !== tip) { this.foot?.remove(); this.foot = el("div", "sp-cpiano"); tip.appendChild(this.foot); }
    this.render(opts, sel, inList);
  }
  render(opts, sel, inList) {
    const view = this.view, foot = this.foot, from = this.start, to = from + PIANO_SPAN;
    foot.textContent = "";
    const shift = (by) => { this.start = Math.max(0, Math.min(127 - PIANO_SPAN, this.start + by)); this.key = ""; this.sync(); };
    const arrow = (dir) => {
      const b = el("button", "sp-cpiano-nav");
      b.innerHTML = icon(dir < 0 ? "chevron-left" : "chevron-right");
      b.type = "button"; b.tabIndex = -1; b.title = dir < 0 ? tr("An octave down") : tr("An octave up");
      b.disabled = dir < 0 ? from === 0 : to >= 127;
      b.addEventListener("mousedown", (e) => { e.preventDefault(); shift(12 * dir); });
      return b;
    };
    // the keys as wide as the popup allows: an octave from C to C is eight white keys, the arrows either side
    const tipW = foot.parentNode.clientWidth || 300, W = Math.max(14, Math.min(40, Math.floor((tipW - 64) / 8)));
    const keys = piano({ from, to, lit: new Set([sel]), root: sel, onKey: (n) => this.press(n, opts), keyWidth: W, keyHeight: PIANO_KEY_HEIGHT });
    // the list's notes washed — unless every key is one of them, when the wash says nothing (native skips it too)
    const all = [...keys.children].every((k) => inList.has(Number(k.dataset.note)));
    if (!all) for (const k of keys.children) if (inList.has(Number(k.dataset.note))) k.classList.add("in-list");
    keys.addEventListener("mouseover", (e) => {
      const n = Number(e.target.closest?.(".sp-key")?.dataset.note);
      const i = opts.findIndex((o) => o.data.note === n);
      if (i >= 0 && completionStatus(view.state) === "active" && selectedCompletion(view.state) !== opts[i]) view.dispatch({ effects: setSelectedCompletion(i) });   // never a list that has closed
    });
    const board = el("div", "sp-cpiano-board");
    const labels = el("div", "sp-cpiano-labels");
    let white = 0;
    for (let n = from; n <= to; n++) {
      if (BLACK.has(n % 12)) continue;
      if (n % 12 === 0) { const l = el("span", n === sel - (sel % 12) ? "here" : "", `C${n / 12 - 1}`); l.style.left = `${white * W + W / 2}px`; labels.appendChild(l); }
      white++;
    }
    labels.style.width = keys.style.width;   // the labels' row the keys' own width, so each C's label sits under its key
    board.append(keys, labels);
    foot.append(arrow(-1), board, arrow(1));
    foot.onwheel = (e) => { if (Math.abs(e.deltaY) < 4 && Math.abs(e.deltaX) < 4) return; e.preventDefault(); shift((e.deltaY || e.deltaX) > 0 ? 12 : -12); };
    foot.onmousedown = (e) => { e.preventDefault(); e.stopPropagation(); };   // the editor keeps its focus and its caret; the list's own mousedown (which reads a list a key may just have closed) never hears it
  }
  light(sel) {
    for (const k of this.foot.querySelectorAll(".sp-key")) { const on = Number(k.dataset.note) === sel; k.classList.toggle("lit", on); k.classList.toggle("root", on); }
    const c = sel - (sel % 12);
    for (const l of this.foot.querySelectorAll(".sp-cpiano-labels span")) l.classList.toggle("here", l.textContent === `C${c / 12 - 1}`);
  }
  // a key pressed: its row accepted, or — a note the list has not got — its number put in place of the word typed
  press(n, opts) {
    const view = this.view, i = opts.findIndex((o) => o.data.note === n);
    if (completionStatus(view.state) !== "active") return;
    if (i >= 0) { if (selectedCompletion(view.state) !== opts[i]) view.dispatch({ effects: setSelectedCompletion(i) }); acceptCompletion(view); return; }
    const head = view.state.selection.main.head, line = view.state.doc.lineAt(head);
    const word = /[\w:]*$/.exec(line.text.slice(0, head - line.from))[0];
    const insert = String(n);
    view.dispatch({ changes: { from: head - word.length, to: head, insert }, selection: { anchor: head - word.length + insert.length }, userEvent: "input.complete" });
    closeCompletion(view);
  }
});

// The popup's shape and what follows from it (the two shapes are described at the head of this file).
//
// Its shape is said on the editor (data-ac) from the editor's own width, with the greatest number of rows the roomy
// list shows (--ac-rows: half the window's height at most, whole rows) and the docs' greatest width (--ac-info-w).
//
// The small popup's head: a List | Docs switch and the chosen word's title. Docs puts the word's docs where the list
// was, as wide as there is room for to the right of where the box already stands and no taller than the room on the
// side of the line it is on, so the box, and the switch in it, stay where they were; a popup that opens over the line
// has its head at its foot, against the line. The change is eased (the box's size, the new part sliding in) unless
// motion is reduced. A list typed into again is the list.
//
// One highlight, the pointer's or the keys', whichever moved last (a menu's way, and a command palette's):
//   - a pointer that moves onto a row lights it at once; the selection, and so the docs, follow after INTENT ms on
//     that row, so a sweep down the list does not run through every row's docs
//   - only a pointer that moves counts: a list that opens under a resting one is as it would be with none
//   - heading for the docs across other rows (inside the triangle from where the pointer was to the pane's near
//     corners) does not take the highlight with it, unless the pointer then rests on a row for AIM ms
//   - an arrow key moves the highlight on from where it is, and the pointer is ignored until it moves again
//   - Return or Tab while a pointed row is still waiting selects it first: the row lit is the row taken
const INTENT = 90, AIM = 300, LIST_ROWS = 5;
const inTriangle = (p, a, b, c) => {
  const side = (u, v, w) => (u.x - w.x) * (v.y - w.y) - (v.x - w.x) * (u.y - w.y), d1 = side(p, a, b), d2 = side(p, b, c), d3 = side(p, c, a);
  return !((d1 < 0 || d2 < 0 || d3 < 0) && (d1 > 0 || d2 > 0 || d3 > 0));
};
const popupShape = ViewPlugin.fromClass(class {
  constructor(view) {
    this.view = view;
    this.foot = null; this.docs = false;                                         // the small popup's foot, and whether its docs are showing
    this.pointed = null; this.timer = 0; this.last = null; this.anchor = null;   // the row the pointer lit, its wait, where the pointer was, where it set off from
    this.size = keptSize.get(); this.drag = null;                                // a size the roomy popup was dragged to, and a drag of its grip under way
    this.fit = new ResizeObserver(() => this.measure());
    this.fit.observe(view.dom);
    this.measure();
    this.onMove = (e) => { if (this.drag) return; this.hot(e); this.moved(e); };
    this.onDown = (e) => { if (e.button === 0 && this.grip(e)) { e.preventDefault(); e.stopPropagation(); this.grab(e); } };   // the code keeps the keys
    this.onTwice = (e) => { if (this.grip(e)) { e.preventDefault(); e.stopPropagation(); this.resize(null); keptSize.set(null); } };
    this.onDrag = (e) => this.dragged(e);
    this.onDrop = () => this.drop();
    view.dom.addEventListener("mousedown", this.onDown, true);
    view.dom.addEventListener("dblclick", this.onTwice, true);
    this.onAway = (e) => { if (this.drag) return; if (!e.composedPath().includes(view.dom)) { this.last = { x: e.clientX, y: e.clientY }; this.anchor = null; this.unpoint(); } };
    this.onKey = (e) => { if (this.pointed && (e.key === "Enter" || e.key === "Tab")) this.follow(); else this.unpoint(); };
    view.dom.addEventListener("mousemove", this.onMove);
    view.dom.ownerDocument.addEventListener("mousemove", this.onAway, true);
    view.dom.addEventListener("keydown", this.onKey, true);   // before the list's own keys: Return takes the row the pointer lit
  }
  destroy() {
    this.fit.disconnect();
    clearTimeout(this.timer);
    this.view.dom.removeEventListener("mousemove", this.onMove);
    this.view.dom.ownerDocument.removeEventListener("mousemove", this.onAway, true);
    this.view.dom.removeEventListener("keydown", this.onKey, true);
    this.view.dom.removeEventListener("mousedown", this.onDown, true);
    this.view.dom.removeEventListener("dblclick", this.onTwice, true);
    this.drop();
    this.foot?.remove();
  }
  update(u) {
    if (u.geometryChanged) this.measure();   // the code's size changed: the rows are other heights
    if (u.docChanged && this.docs) this.show(false, false);
    if (u.docChanged || u.selectionSet || u.transactions.length) this.view.requestMeasure({ read: () => null, write: () => this.sync() });
  }
  tip() { return this.view.dom.querySelector(".cm-tooltip-autocomplete"); }
  measure() {
    const dom = this.view.dom, w = dom.clientWidth, h = windowHeight(this.view);
    if (!w || !dom.clientHeight) return;
    const shape = w >= ROOMY.width ? "roomy" : "small";
    const row = parseFloat(getComputedStyle(dom).fontSize) * 1.3 + 10;   // a roomy row: the code's line and its padding (style.css)
    const within = (n, lo, hi) => Math.max(lo, Math.min(n, Math.max(lo, hi))), kept = shape === "roomy" ? this.size : null;
    const rows = String(kept ? within(kept.rows, SIZED.rows, Math.floor(h * SIZED.ofHeight / row)) : Math.max(3, Math.floor(Math.min(PANE_MAX, h / 2) / row)));
    const width = `${Math.round(kept ? within(kept.w, SIZED.width, w * SIZED.ofWidth) : w * 0.45)}px`;
    this.row = row;
    if (dom.hasAttribute("data-ac-sized") !== !!kept) dom.toggleAttribute("data-ac-sized", !!kept);
    if (dom.dataset.ac !== shape) { dom.dataset.ac = shape; if (shape === "roomy" && this.docs) this.show(false, false); }
    if (dom.style.getPropertyValue("--ac-rows") !== rows) dom.style.setProperty("--ac-rows", rows);
    if (dom.style.getPropertyValue("--ac-info-w") !== width) dom.style.setProperty("--ac-info-w", width);
  }
  // The grip: the outer bottom corner of the docs, where they stand beside the list (style.css draws it). It is a
  // corner of the docs' own box and no element, so the docs CodeMirror makes anew for each row need nothing added.
  grip(e) {
    if (this.view.dom.dataset.ac !== "roomy") return null;
    const pane = this.tip()?.querySelector(":scope > .cm-completionInfo:is(.cm-completionInfo-right, .cm-completionInfo-left)");
    if (!pane) return null;
    const r = pane.getBoundingClientRect(), right = pane.classList.contains("cm-completionInfo-right");
    const near = e.clientY <= r.bottom && e.clientY >= r.bottom - GRIP && (right ? e.clientX <= r.right && e.clientX >= r.right - GRIP : e.clientX >= r.left && e.clientX <= r.left + GRIP);
    return near ? { pane, out: right ? 1 : -1 } : null;
  }
  hot(e) {
    const at = this.grip(e), was = this.hotPane;
    if (was && was !== at?.pane) was.classList.remove("sp-ac-grip-hot");
    if (at) at.pane.classList.add("sp-ac-grip-hot");
    this.hotPane = at?.pane ?? null;
  }
  grab(e) {
    const at = this.grip(e), tip = this.tip(), doc = this.view.dom.ownerDocument;
    this.unpoint();
    this.drag = { x: e.clientX, y: e.clientY, out: at.out, w: at.pane.getBoundingClientRect().width, h: tip.getBoundingClientRect().height };
    this.view.dom.classList.add("sp-ac-sizing");
    doc.addEventListener("mousemove", this.onDrag, true);
    doc.addEventListener("mouseup", this.onDrop, true);
  }
  dragged(e) {
    const d = this.drag;
    if (!d) return;
    e.preventDefault();
    this.resize({ w: Math.round(d.w + d.out * (e.clientX - d.x)), rows: Math.round((d.h + e.clientY - d.y) / this.row) });
  }
  drop() {
    if (!this.drag) return;
    const doc = this.view.dom.ownerDocument;
    doc.removeEventListener("mousemove", this.onDrag, true);
    doc.removeEventListener("mouseup", this.onDrop, true);
    this.view.dom.classList.remove("sp-ac-sizing");
    this.drag = null;
    // what is kept is what the popup took, within its bounds: not how far past them the pointer went
    if (this.size) keptSize.set(this.size = { w: parseFloat(this.view.dom.style.getPropertyValue("--ac-info-w")), rows: +this.view.dom.style.getPropertyValue("--ac-rows") });
  }
  // a size for the roomy popup (null: the one it works out for itself), and the popup laid out again to it
  resize(size) {
    this.size = size;
    this.measure();
    repositionTooltips(this.view);
  }
  // the foot, in the popup that is up: made when the popup is, the chosen word's summary and at its far end the
  // List | Docs switch
  sync() {
    const view = this.view, tip = this.tip();
    if (!tip) { this.foot = null; this.docs = false; return; }
    // between keys the list is being worked out again ("pending") with the popup still up: its foot stays as it is
    if (completionStatus(view.state) !== "active") return;
    if (!this.foot || this.foot.parentNode !== tip) {
      for (const old of tip.querySelectorAll(":scope > .sp-ac-foot")) old.remove();   // one foot, whatever came before
      this.docs = false;
      const foot = this.foot = el("div", "sp-ac-foot"), sw = el("div", "sp-ac-switch");
      sw.setAttribute("role", "group");   // two pressed-or-not buttons (not tabs: CodeMirror finds the chosen row as the popup's first [aria-selected])
      sw.append(el("i"));   // the thumb that slides under the chosen one
      for (const [id, label, says] of [["list", tr("List"), tr("Show the list of completions")], ["docs", tr("Docs"), tr("Show the docs for the chosen word")]]) {
        const b = el("button", null, label);
        b.type = "button"; b.tabIndex = -1; b.dataset.view = id;
        b.title = docsKey ? `${says} (${docsKey})` : says;
        b.setAttribute("aria-pressed", String(id === "list"));
        sw.append(b);
      }
      foot.append(el("span", "sp-ac-title"), sw);
      foot.addEventListener("mousedown", (e) => { e.preventDefault(); e.stopPropagation(); });   // the editor keeps its focus and its caret, and the popup stays
      foot.addEventListener("click", (e) => { const b = e.target.closest?.("button"); this.show(b ? b.dataset.view === "docs" : !this.docs); });   // a segment says which; anywhere else on the foot changes it
      tip.append(foot);   // the stylesheet keeps it last whatever CodeMirror adds after it (order)
    }
    const chosen = selectedCompletion(view.state), title = this.foot.firstChild, says = chosen?.data ? titleFor(chosen.data) : "";
    if (title.textContent !== says) title.textContent = says;
    const none = !chosen?.info;   // a word with no docs of its own: nothing for Docs to show
    if (this.foot.lastChild.hasAttribute("data-off") !== none) this.foot.lastChild.toggleAttribute("data-off", none);
    if (none && this.docs) this.show(false, false);
  }
  // the small popup's docs in the list's place, or the list back
  show(docs, eased = true) {
    const view = this.view, tip = this.tip();
    docs = !!(docs && tip && small(view) && !this.foot?.lastChild.hasAttribute("data-off"));
    if (docs === this.docs) return;
    this.docs = docs;
    if (!tip) return;
    const first = tip.getBoundingClientRect(), ul = tip.querySelector(":scope > ul"), list = ul.getBoundingClientRect();
    if (docs) {
      // the list's box, so nothing moves: the head, the foot and its switch stay where they are. A list of fewer than
      // five rows gives the docs five rows' room, no less.
      const rows = LIST_ROWS * (ul.firstElementChild?.getBoundingClientRect().height ?? 0);
      tip.style.setProperty("--ac-box-w", `${first.width}px`);
      tip.style.setProperty("--ac-box-h", `${first.height + Math.max(0, rows - list.height)}px`);
    }
    tip.classList.toggle("sp-ac-docs", docs);
    for (const b of tip.querySelectorAll(".sp-ac-switch button")) b.setAttribute("aria-pressed", String((b.dataset.view === "docs") === docs));
    const last = tip.getBoundingClientRect(), over = tip.classList.contains("cm-tooltip-above"), top = parseFloat(tip.style.top);
    // a popup over its line stays against the line: its top moved by what its height changed (CodeMirror places it
    // there itself at its next measure, a moment later)
    if (over && !Number.isNaN(top)) tip.style.top = `${top + first.height - last.height}px`;
    const page = view.dom.ownerDocument, still = page.body.classList.contains("reduce-motion") || page.defaultView.matchMedia("(prefers-reduced-motion: reduce)").matches;
    if (!eased || still) return;
    // the box's height is its contents', so it is eased by what bounds it: a growing box by its greatest height, a
    // shrinking one by room under its contents that closes up. (Not a popup over its line: CodeMirror moves that one
    // as its height changes, and the two would pull against each other.)
    const grows = last.height >= first.height, ease = "cubic-bezier(0.25, 1, 0.35, 1)";
    if (!over) tip.animate([
      { width: `${first.width}px`, ...(grows ? { maxHeight: `${first.height}px` } : { paddingBottom: `${first.height - last.height}px` }) },
      { width: `${last.width}px`, ...(grows ? { maxHeight: `${last.height}px` } : { paddingBottom: "0px" }) },
    ], { duration: 280, easing: ease });
    tip.querySelector(docs ? ":scope > .cm-completionInfo" : ":scope > ul")?.animate([{ opacity: 0, transform: `translateX(${docs ? 18 : -18}px)` }, { opacity: 1, transform: "none" }], { duration: 260, easing: ease });
  }
  // ── the pointer's highlight ──
  unpoint() {
    clearTimeout(this.timer); this.timer = 0;
    this.pointed?.classList.remove("sp-ac-point");
    this.pointed?.closest(".cm-tooltip-autocomplete")?.classList.remove("sp-ac-pointing");
    this.pointed = null;
  }
  // the selection follows the pointed row
  follow() {
    const li = this.pointed, view = this.view;
    if (!li) return;
    const index = Number(li.id.slice(li.id.lastIndexOf("-") + 1));   // CodeMirror's own name for the row: the list's id, then its place among the options
    if (li.isConnected && completionStatus(view.state) === "active" && index < currentCompletions(view.state).length) view.dispatch({ effects: setSelectedCompletion(index) });
    this.unpoint();
  }
  point(li, wait) {
    if (li === this.pointed) return;
    this.unpoint();
    if (li.hasAttribute("aria-selected")) return;
    this.pointed = li;
    li.classList.add("sp-ac-point");
    li.closest(".cm-tooltip-autocomplete").classList.add("sp-ac-pointing");
    this.timer = setTimeout(() => this.follow(), wait);
  }
  moved(e) {
    const at = { x: e.clientX, y: e.clientY }, was = this.last;
    this.last = at;
    if (was && at.x === was.x && at.y === was.y) return;   // the list came up, or scrolled, under a pointer that is still
    if (!was) return;                                      // the first place the pointer is known to be: not yet a move
    const li = e.target.closest?.(".cm-tooltip-autocomplete > ul > li[role=option]");
    if (!li) { if (e.target.closest?.(".cm-completionInfo")) this.unpoint(); return; }   // in the docs: they stay the row's they are
    const pane = li.closest(".cm-tooltip-autocomplete").querySelector(":scope > .cm-completionInfo:is(.cm-completionInfo-right, .cm-completionInfo-left)")?.getBoundingClientRect();
    if (pane && this.anchor && Math.abs(at.x - this.anchor.x) > 4) {
      const x = pane.left > at.x ? pane.left : pane.right;
      if (inTriangle(at, this.anchor, { x, y: pane.top - 40 }, { x, y: pane.bottom + 40 })) return this.point(li, AIM);
    }
    this.anchor = at;
    this.point(li, INTENT);
  }
});

export function completionExtensions(api, hooks = {}) {
  const resolveSynthAt = (state, pos) => api.setSynthResolver(() => synthAt(state.sliceDoc(0, pos), pos));

  const toOption = (it) => ({
    label: it.text,
    detail: it.kind === "note" || it.kind === "optval" ? it.summary : "",
    type: it.kind,
    data: it,
    info: () => detailFor(it, hooks),
    apply: (view, _completion, from, to) => {
      const chain = it.kind === "opt" || (it.kind === "fn" && it.text.endsWith(":"));
      const insert = chain ? `${it.text} ` : it.text;
      // the rest of the word after the caret stays, after the word taken (`sam|foo` and sample give samplefoo): the
      // list's span runs to the word's end so that a value is replaced whole (context.js keepsRestOfWord)
      const caret = view.state.selection.main.head;
      if (caret >= from && caret <= to && keepsRestOfWord(view.state.sliceDoc(from, caret), view.state.sliceDoc(caret, to), it.text)) to = caret;
      // a string taken over one being written (`sync "/mi|"`): the quote that closed it is the string's own now
      const quote = view.state.sliceDoc(from, from + 1);
      if ((quote === '"' || quote === "'") && insert.length > 1 && insert.startsWith(quote) && insert.endsWith(quote) && view.state.sliceDoc(to, to + 1) === quote) to += 1;
      view.dispatch({ changes: { from, to, insert }, selection: { anchor: from + insert.length }, userEvent: "input.complete" });
      if (chain) setTimeout(() => startCompletion(view), 0);
    },
  });

  // Native opens the popup as soon as a slot has something to offer: after `sample `, `use_synth `, `play `, an opt
  // key. Function names wait for typing.
  const openAtSlot = (view) => {
    const pos = view.state.selection.main.head, line = view.state.doc.lineAt(pos);
    resolveSynthAt(view.state, pos);
    const { items } = api.completionsAt(line.text, pos - line.from);
    if (items.length && items[0].kind !== "fn") setTimeout(() => startCompletion(view), 0);
  };
  // The data not loaded yet (api.loaded): hooks.needData fetches it (again, after a load that failed), and `open` runs
  // once it has loaded, if the code and the caret are unchanged.
  const whenData = (view, open) => {
    if (!view) return;
    const { doc, selection } = view.state;
    hooks.needData?.().then(() => { if (view.state.doc === doc && view.state.selection.eq(selection)) open(view); }, () => {});
  };

  const source = (ctx) => {
    const { state, pos } = ctx;
    const line = state.doc.lineAt(pos);
    const col = pos - line.from, text = line.text;
    const scan = scanLineToCaret(text, col);
    // after a closing bracket or quote the value is whole; an opening quote is not a closing one (native's rule too)
    if (scan.inComment || (!scan.inString && caretAfterClosedValue(text, col))) return null;
    if (!ctx.explicit && text[col - 1] === ",") return null;   // right after a comma nothing is offered yet: the space comes first, as native waits for a word to begin
    // Before the data has loaded there is nothing to offer. It is fetched on Tab, and on the space or bracket a slot
    // begins after (where a list would open unprompted), not on every letter; the list opens once it has loaded.
    if (!api.loaded) {
      if (ctx.explicit) whenData(ctx.view, startCompletion);
      else if (text[col - 1] === " " || text[col - 1] === "(") whenData(ctx.view, openAtSlot);
    }
    resolveSynthAt(state, pos);
    const { context, items } = api.completionsAt(text, col);
    if (!items.length) return null;
    const kind = items[0].kind;
    if (scan.inString && !["cue", "port", "sample"].includes(kind)) return null;
    let partial = context[context.length - 1] ?? "";
    if (isCompleteWord(partial)) return null;   // a Ruby keyword like `end`: no list, so Return is a new line (native's rule)
    const end = tokenEndAtCaret(text, col);
    let start = end - partial.length;
    if (start < 0 || start > col) start = col;
    // inside a string the partial carries the quote that opened it (`sync "/ao` gives `"/ao`). Names offered as the
    // strings they are (a cue path, a MIDI port) are matched and replaced from the quote, and only they are: a symbol
    // would land inside the quotes. Names offered bare (a sample's) are matched on what follows the quote.
    let pool = items;
    if (scan.inString && (partial.startsWith('"') || partial.startsWith("'"))) {
      const strings = items.filter((it) => it.text.length > 1 && it.text.startsWith(partial[0]));
      if (kind === "cue" || kind === "port") { if (!strings.length) return null; pool = strings; }
      else { start += 1; partial = partial.slice(1); }
    }
    const typed = text.slice(start, col);
    if (!ctx.explicit && kind === "fn" && typed.length < 2) return null;
    if (kind === "range") {
      // only when asked for (Tab): a value already written needs no completing, and a popup that arrives by itself
      // over the number being typed is in the way — on a phone especially, where there is no Escape to send it away
      if (!ctx.explicit) return null;
      const it = items[0];
      const value = formatValue(it.rdefault, it.rmin, it.rmax);
      return {
        from: line.from + start, to: line.from + end, filter: false,
        options: [{ label: value, detail: `${it.text} ${formatValue(it.rmin, it.rmin, it.rmax)} … ${formatValue(it.rmax, it.rmin, it.rmax)}`, type: "range", data: it, info: () => detailFor(it, hooks), apply: value }],
      };
    }
    const scored = [];
    const notes = new Set();   // a note matched by its number and by its name (53 and :f3) is offered once
    // a number typed where a note goes: the notes whose number begins with it, low to high, as a keyboard has them
    // (Sam, 13 Dec 2026: "digits should probably be in pitch order"), not every note with the digit somewhere in its
    // number or its name; a name typed is matched as any word is
    const byNumber = /^\d+$/.test(typed) && kind === "note";
    for (const it of pool) {
      if (byNumber && it.kind === "note") {
        if (/^\d+$/.test(it.text) && it.text.startsWith(typed)) scored.push([0, it]);
        continue;
      }
      const score = typed ? fuzzyMatch(typed, it.text) : 0;
      if (score === null) continue;
      if (it.kind === "note") {
        const n = /^\d+$/.test(it.text) ? it.text : it.summary;
        if (notes.has(n)) continue;
        notes.add(n);
      }
      scored.push([score, it]);
    }
    if (!scored.length) return null;
    // the one word offered is the one already written (play 42, only 42): taking it would change nothing, so the popup
    // is only in the way. Asked for (Tab), it still shows, for the name beside it.
    if (!ctx.explicit && scored.length === 1 && scored[0][1].text === text.slice(start, end)) return null;
    if (byNumber) scored.sort((a, b) => a[1].note - b[1].note);
    else if (typed) scored.sort((a, b) => b[0] - a[0]);
    return { from: line.from + start, to: line.from + end, filter: false, options: scored.slice(0, 400).map(([, it]) => toOption(it)) };
  };

  const trigger = EditorView.updateListener.of((u) => {
    if (!u.docChanged || !u.transactions.some((tr) => tr.isUserEvent("input.type"))) return;
    const pos = u.state.selection.main.head;
    const ch = u.state.sliceDoc(pos - 1, pos);
    if (ch !== " " && ch !== "," && ch !== "(") return;
    if (completionStatus(u.state)) return;
    const line = u.state.doc.lineAt(pos);
    const scan = scanLineToCaret(line.text, pos - line.from);
    if (scan.inComment || scan.inString) return;
    openAtSlot(u.view);
  });

  // ── A screen reader, as native has it (completionpopup.cpp) ──
  // The popup is not in the accessibility tree: focus, and the reader's attention, stay in the code, so every
  // character typed is still echoed, and the list never takes over as a "listbox" that re-reads itself on each
  // letter. What the reader hears instead is said, assertively, each time the selection is moved (Up, Down, Page
  // Up, Page Down, Ctrl-N, Ctrl-P): the row's name, kind, summary and place, and nothing at the ends of the list,
  // where the selection does not move. The list opening, or narrowing as you type, says nothing: the typing is what
  // is heard. Ctrl-I reads the chosen row's usage and doc (editor.js ReadCompletionDetails).
  // CodeMirror's own is the ARIA combobox (aria-activedescendant on the code), which a reader follows, or not,
  // as it will: Safari's VoiceOver on an editable area barely does.
  const COMBOBOX = ["aria-activedescendant", "aria-controls", "aria-haspopup", "aria-autocomplete", "aria-expanded"];
  const unlist = ViewPlugin.define((view) => {
    const strip = () => { for (const a of COMBOBOX) if (view.contentDOM.hasAttribute(a)) view.contentDOM.removeAttribute(a); };
    const mo = new MutationObserver(strip);
    mo.observe(view.contentDOM, { attributes: true, attributeFilter: COMBOBOX });
    strip();
    return { destroy: () => mo.disconnect() };
  });
  const speakSelection = EditorView.updateListener.of((u) => {
    const now = selectedCompletionIndex(u.state);
    if (now == null || completionStatus(u.state) !== "active") return;
    const list = currentCompletions(u.state);
    if (list !== currentCompletions(u.startState) || now === selectedCompletionIndex(u.startState)) return;   // narrowed by typing, or not moved
    announce(rowAnnouncement(list[now], now, list.length), true, Announcement.Navigation);
  });
  const hideList = EditorView.updateListener.of((u) => {
    if (!completionStatus(u.state)) return;
    u.view.requestMeasure({
      read: () => u.view.dom.querySelector(".cm-tooltip-autocomplete"),
      write: (t) => { if (t && t.getAttribute("aria-hidden") !== "true") t.setAttribute("aria-hidden", "true"); },
    });
  });

  /** Slider mode's value, a step at a time from the keyboard (Up/Right and Down/Left, Page Up and Page Down ten),
   * spoken as it moves as native's is — once Tab has taken hold of the slider; false otherwise, so the key does what
   * it would (the arrows move through the code while the slider only rests there, faded). */
  function nudge(view, steps) {
    const { slot, held } = view.state.field(sliderField, false) ?? {};
    if (!slot || !held) return false;
    const { lo, hi } = slot.range;
    const step = gridFor(lo, hi);
    const v = Math.min(hi, Math.max(lo, Math.round((slot.value + steps * step) / step) * step));
    const txt = formatValue(v, lo, hi);
    if (txt === formatValue(slot.value, lo, hi)) return true;   // at an end: taken, and nothing said
    view.dispatch({ changes: { from: slot.from, to: slot.to, insert: txt }, selection: { anchor: slot.from + txt.length }, userEvent: "input.slide" });
    announce(txt, true, Announcement.Navigation);
    return true;
  }
  hooks.registerNudge?.(nudge);   // Ctrl-N and Ctrl-P, the editor's own Down and Up (editor.js)
  // Tab on a slider's value takes hold of it, and Tab again lets go (a completion list up has Tab first: it accepts)
  function holdToggle(view) {
    const { slot, held } = view.state.field(sliderField, false) ?? {};
    if (!slot || completionStatus(view.state) === "active") return false;
    view.dispatch({ effects: holdSlider.of(!held) });
    const { lo, hi } = slot.range;
    announce(held ? tr("%1 slider released", slot.opt.replace(/:$/, "")) : tr("%1 slider, %2. Up and Down change it, Tab lets go", slot.opt.replace(/:$/, ""), formatValue(slot.value, lo, hi)), true, Announcement.Navigation);
    return true;
  }
  const sliderKeys = Prec.highest(keymap.of([
    { key: "Tab", run: holdToggle },
    { key: "ArrowUp", run: (v) => nudge(v, 1) || moveCompletion(v, -1) }, { key: "ArrowDown", run: (v) => nudge(v, -1) || moveCompletion(v, 1) },
    { key: "ArrowRight", run: (v) => nudge(v, 1) }, { key: "ArrowLeft", run: (v) => nudge(v, -1) },
    { key: "PageUp", run: (v) => nudge(v, 10) || moveCompletion(v, -10) }, { key: "PageDown", run: (v) => nudge(v, -10) || moveCompletion(v, 10) },
  ]));

  // ── Slider mode: a ranged opt's number under the caret gets a slider ──

  function sliderSlot(state) {
    const sel = state.selection.main;
    if (!sel.empty) return null;
    const line = state.doc.lineAt(sel.head), col = sel.head - line.from;
    const scan = scanLineToCaret(line.text, col);
    if (scan.inString || scan.inComment) return null;
    const context = lineToContext(line.text, col);
    if (context.length < 3) return null;
    const partial = context[context.length - 1];
    // a value typed, or none yet: the caret just after the opt and a space ("release: "), nothing after it on the line
    // but a comma, a bracket or the end — the slider opens at the opt's default, and a slide types the value in
    const empty = partial === "" && /\s/.test(line.text[col - 1] ?? "") && /^\s*($|[,)\]}])/.test(line.text.slice(col));
    if (!empty && !/^-?(\d+\.?\d*|\.\d+)$/.test(partial)) return null;
    let opt = "";
    for (let i = context.length - 2; i >= 0; --i) if (context[i]) { opt = context[i]; break; }
    if (!opt.endsWith(":")) return null;
    resolveSynthAt(state, sel.head);
    const owner = api.ownerForOpt(context, api.ownerForContext(context), opt);
    const range = api.ownerRange(owner, opt) || api.optRanges[opt];
    if (!range) return null;
    const end = empty ? col : tokenEndAtCaret(line.text, col), start = end - partial.length;
    return { key: `${line.number}:${start}:${opt}:${owner}`, from: line.from + start, to: line.from + end, value: empty ? range.def : Number(partial), opt, owner, range };
  }

  // put away, it stays away while the caret stays on the value it was over (its key: the line, where the number
  // starts, the opt), typed into or not
  const sliderField = StateField.define({
    create: (state) => withTooltip(sliderSlot(state)),
    update: (prev, tr) => {
      if (tr.effects.some((e) => e.is(dismissSlider))) return withTooltip(prev.slot, prev.slot?.key ?? null);
      const hold = tr.effects.find((e) => e.is(holdSlider));
      if (hold) return { ...prev, held: !!prev.slot && hold.value };
      if (!(tr.docChanged || tr.selection)) return prev;
      const next = withTooltip(sliderSlot(tr.state), prev.dismissed);
      // held while it is the same value being stepped (its own slides, the caret on it); anything else typed lets go
      next.held = prev.held && !!next.slot && next.slot.key === prev.slot?.key && (!tr.docChanged || tr.isUserEvent("input.slide"));
      return next;
    },
    provide: (f) => showTooltip.from(f, (v) => v.tooltip),
  });

  function withTooltip(slot, dismissed = null) {
    const away = !!slot && slot.key === dismissed;
    return { slot: away ? null : slot, dismissed: away ? dismissed : null, held: false, tooltip: slot && !away ? { pos: slot.from, above: true, create: sliderView } : null };   // the caret gone from the value: it has its slider again next time
  }

  function sliderView(view) {
    const dom = el("div", "sp-slider");
    const label = el("span", "sp-slider-opt");
    const input = el("input");
    input.type = "range";
    const out = el("span", "sp-slider-val");
    dom.append(label, input, out);
    let key = null, dragging = false;
    const sync = (state) => {
      const { slot, held } = state.field(sliderField);
      if (!slot) return;
      dom.classList.toggle("held", !!held);
      const { lo, hi } = slot.range;
      if (slot.key !== key) {
        key = slot.key;
        input.min = lo;
        input.max = hi;
        input.step = gridFor(lo, hi);
        label.textContent = slot.opt;
        input.setAttribute("aria-label", slot.owner ? tr("%1 of %2", slot.opt, slot.owner) : slot.opt);
      }
      if (!dragging) input.value = slot.value;
      out.textContent = formatValue(slot.value, lo, hi);
    };
    input.addEventListener("pointerdown", () => { dragging = true; });
    input.addEventListener("pointerup", () => { dragging = false; view.focus(); });
    input.addEventListener("input", () => {
      const { slot } = view.state.field(sliderField);
      if (!slot) return;
      const txt = formatValue(Number(input.value), slot.range.lo, slot.range.hi);
      // an edit and nothing more: Run applies it, as with a value typed in
      view.dispatch({ changes: { from: slot.from, to: slot.to, insert: txt }, selection: { anchor: slot.from + txt.length }, userEvent: "input.slide" });
    });
    dom.addEventListener("mousedown", (e) => { if (e.target !== input) e.preventDefault(); });
    sync(view.state);
    return { dom, update: (u) => sync(u.state) };
  }

  return [
    sliderKeys,   // ahead of autocompletion's own keys (which wrap at the ends): the same precedence, first wins
    autocompletion({
      override: [source],
      activateOnTyping: true,
      icons: false,
      closeOnBlur: false,
      maxRenderedOptions: 150,
      // after the label in the row, so its text still starts with the name; drawn first
      addToOptions: [
        { render: (c) => (c.type === "note" ? null : kindBadge(c)), position: 90 },   // a note's row is its number and its name: the keyboard under the list says "note"
      ],
      optionClass: (c) => `sp-opt-${c.type}${c.type !== "note" ? "" : c.label.startsWith(":") ? " sp-by-name" : /^\d+$/.test(c.label) && c.label % 12 === 0 ? " sp-octave" : ""}`,
      positionInfo,
    }),
    tooltips({ tooltipSpace }),
    trigger,
    sliderField,
    unlist,
    speakSelection,
    hideList,
    notePiano,
    popupShape,
  ];
}
