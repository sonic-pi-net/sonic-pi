// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// A drag onto the code, shown where it will land. While a card or a file is dragged over the editor, what it will
// put in stands in the code as a card-shaped slot, between two lines, under the pointer: named, its code as it will
// read. It moves from gap to gap as the pointer does and the code makes room. Let go and it is in, as one change to
// undo; leave the editor and nothing happened. Native's editor shows a card this way (SonicPiScintilla
// placeDropPreview); here every drag is shown so, a file as much as a card, because a drop that says nothing of
// where it will go is taken to go where the text cursor is, which no one can move with the mouse held.
//
// It always lands on a line of its own, never inside one. The lines made for a file (drop.js) take the indentation
// of where they land; a card's code and a file's own code go in as they are.
//
// The slot is drawn beside the code, not written into it: the document changes once, when the drag is let go.
//
// What is known of a drag while it is still in the air depends on where it comes from:
//   a card, from this page       its name and its code (carry, below: a browser shows a page nothing of a drag's
//                                data until the drop, its own drags included)
//   files, in the plugin         their paths, so their names and the lines they will make (hooks.draggedPaths)
//   files, in a browser, and     only how many they are and each one's kind (a drag's items): the slot says how many,
//   in the plugin on Windows     and in the plugin shows a sound's line with its path still to come (draggedKinds)
import { StateEffect, StateField } from "@codemirror/state";
import { BlockType, Decoration, EditorView, ViewPlugin, WidgetType } from "@codemirror/view";
import { highlightLinesHTML } from "./highlight.js";
import { dragged, draggedKinds, dropped, indentAfter } from "./drop.js";

// ── What this page is dragging ──────────────────────────────────────────────────────────────────────────────────

let carried = null;             // the card being dragged from this page: { title, code }
const watchers = new Set();     // told when a drag from this page ends, wherever it ended

/** A card's drag begins (ui/card.js): its name and its code, for the editor to show as it passes over. */
export function carry(card) { carried = card; }
/** The drag is over, dropped or not: nothing is carried, and no editor still shows it. */
export function carryNothing() {
  carried = null;
  for (const told of [...watchers]) told();
}

// ── The slot ────────────────────────────────────────────────────────────────────────────────────────────────────

const place = StateEffect.define();   // { at, after, title, code, height }, or null for none
const land = StateEffect.define();    // { from, to }: the lines that have just gone in, or null once they have settled

class Slot extends WidgetType {
  constructor(title, code, height) { super(); this.title = title; this.code = code; this.height = height; }
  eq(other) { return other.title === this.title && other.code === this.code; }
  // told before it is drawn, so the lines below it, and their numbers, stand right from the first frame
  get estimatedHeight() { return this.height; }
  toDOM() {
    // The editor measures a block by its box, margins left out: the room round the card is the slot's own padding,
    // or every line number below it would stand a little too high.
    const slot = document.createElement("div");
    slot.className = "sp-drop-slot";
    slot.setAttribute("aria-hidden", "true");   // a guide for a pointer, and no part of the code: a card's Insert button and Load do the same from the keyboard
    const card = slot.appendChild(document.createElement("div"));
    card.className = "sp-drop";
    if (this.title) {
      const title = document.createElement("div");
      title.className = "sp-drop-title";
      title.textContent = this.title;
      card.append(title);
    }
    const code = document.createElement("div");
    code.className = "sp-drop-code";
    // each line as the editor will colour it; with nothing known of what will go in, one empty line
    for (const html of highlightLinesHTML(this.code.replace(/\n$/, ""))) {
      const line = document.createElement("div");
      line.className = "sp-drop-line";
      if (html) line.innerHTML = html; else line.append(document.createElement("br"));
      code.append(line);
    }
    card.append(code);
    return slot;
  }
}

const slotField = StateField.define({
  create: () => ({ slot: null, deco: Decoration.none, landed: Decoration.none }),
  update(value, tr) {
    let { slot, landed } = value;
    if (tr.docChanged) {
      slot = null;                        // the code changed under the drag: what was shown is no longer where it said
      landed = landed.map(tr.changes);
    }
    for (const e of tr.effects) {
      if (e.is(place)) slot = e.value;
      else if (e.is(land)) {
        const lines = [];
        if (e.value) {
          const doc = tr.state.doc;
          for (let n = doc.lineAt(e.value.from).number, last = doc.lineAt(e.value.to).number; n <= last; n++) lines.push(landedLine.range(doc.line(n).from));
        }
        landed = Decoration.set(lines);
      }
    }
    if (slot === value.slot && landed === value.landed) return value;
    const deco = !slot ? Decoration.none
      : slot === value.slot ? value.deco
      : Decoration.set([Decoration.widget({ widget: new Slot(slot.title, slot.code, slot.height), block: true, side: slot.after ? 1 : -1 }).range(slot.at)]);
    return { slot, deco, landed };
  },
  provide: (f) => [EditorView.decorations.from(f, (v) => v.deco), EditorView.decorations.from(f, (v) => v.landed)],
});
const landedLine = Decoration.line({ class: "sp-landed" });
const SETTLE_MS = 1100;   // the wash on what landed has faded by then (style.css sp-landed)

/**
 * How tall the slot for `code` stands, in pixels: what style.css gives it (.sp-drop-slot and all in it), worked out
 * from the editor's own line and letter sizes. The browser check holds the two together.
 */
function slotHeight(view, title, code) {
  const line = view.defaultLineHeight;
  const letter = parseFloat(getComputedStyle(view.contentDOM).fontSize) || 16;
  const lines = code.replace(/\n$/, "").split("\n").length;
  // the slot's room above and below, the card's line round it, the code's own room, its lines, and the name's
  // foot in the flow (most of the name sits on the top edge, in the room above)
  return (title ? 0.75 : 0.4) * letter + 0.4 * letter + 4 + 0.4 * letter + lines * line + (title ? TITLE_FOOT : 0);
}
const TITLE_FOOT = 3.25;   // 13px at 1.25, less the 1em it is drawn up and in by

// ── The code making room ────────────────────────────────────────────────────────────────────────────────────────
// When the slot moves from one gap to another, the lines between, and their numbers, are at once where they will
// be: the editor has no half-way. So each is drawn from where it was and let run to its place (first, last, invert,
// play), the slot with them, and the code flows round the card instead of jumping. A slot that moves again before
// they have arrived starts them from wherever they have got to.

const GLIDE = { duration: 130, easing: "cubic-bezier(0.22, 1, 0.36, 1)" };
const still = () => document.body.classList.contains("reduce-motion") || globalThis.matchMedia?.("(prefers-reduced-motion: reduce)").matches;
const moving = (view) => [...view.contentDOM.children, ...view.dom.querySelectorAll(".cm-gutterElement")];

/** Where each line, each line number and the slot is drawn now, a glide under way included. */
function places(view) {
  if (still()) return null;
  const from = new Map();
  for (const el of moving(view)) from.set(el.classList.contains("sp-drop-slot") ? "slot" : el, el.getBoundingClientRect().top);
  return from;
}

/** Each of them from where it was (`from`) to where the editor has now put it. */
function glide(view, from) {
  if (!from) return;
  const parts = moving(view);
  for (const el of parts) for (const running of el.getAnimations()) if (running.id === "sp-glide") running.cancel();
  for (const el of parts) {
    const was = from.get(el.classList.contains("sp-drop-slot") ? "slot" : el);
    if (was === undefined) continue;
    const by = was - el.getBoundingClientRect().top;
    if (Math.abs(by) < 0.5) continue;
    el.animate([{ transform: `translateY(${by}px)` }, { transform: "none" }], GLIDE).id = "sp-glide";
  }
}

// ── Where it lands ──────────────────────────────────────────────────────────────────────────────────────────────

/**
 * The gap the slot goes in with the pointer at height `y`: { at, after }, the start of the line it would go in
 * before, or the document's end to go in after a last line with no end of its own.
 *
 * The card is held by its middle: the gap is the one that puts the slot, `height` tall, most nearly centred on the
 * pointer. It is worked out from where the editor's lines stand with no slot among them, so the answer never depends
 * on where the slot is now: a line's height of pointer travel moves it one gap, up or down, at once, however tall the
 * card. (Told by the slot's own box instead, the pointer had to leave a slot that lands under it before it would
 * move again: the taller the card, the further.) The lines are read from the editor's own measure of them, not from
 * the page, so lines still gliding to their places (glide, below) are read where they are going.
 */
function landingAt(view, y, height) {
  const doc = view.state.doc;
  const last = doc.line(doc.lines);
  const end = last.length ? { at: doc.length, after: true } : { at: last.from, after: false };
  const shown = view.state.field(slotField).slot;
  // the slot there is now: where its top stands and how much room it takes from every line below it
  let slotTop = Infinity, slotRoom = 0;
  if (shown) {
    const block = view.lineBlockAt(Math.min(shown.at, doc.length));
    const parts = Array.isArray(block.type) ? block.type : [block];
    const widget = parts.find((p) => p.type !== BlockType.Text), text = parts.find((p) => p.type === BlockType.Text) ?? block;
    slotRoom = widget?.height ?? 0;
    slotTop = shown.after ? text.top + text.height : block.top;
  }
  // a line's own text, where it would stand with no slot: { top, height }
  const bare = (line) => {
    const block = view.lineBlockAt(line.from);
    const text = Array.isArray(block.type) ? block.type.find((p) => p.type === BlockType.Text) ?? block : block;
    return { top: text.top >= slotTop + slotRoom - 0.5 ? text.top - slotRoom : text.top, height: text.height };
  };
  // where the slot's top would be, centred on the pointer, with no slot shown; and the line found there
  const want = y - view.documentTop - height / 2;
  const line = doc.lineAt(view.lineBlockAtHeight(want > slotTop ? want + slotRoom : want).from);
  const here = bare(line);
  const before = want < here.top + here.height / 2;
  const landing = before ? { at: line.from, after: false } : line.number < doc.lines ? { at: doc.line(line.number + 1).from, after: false } : end;
  // A pointer resting on the line between two gaps would have the slot hop from one to the other at every tremor:
  // it stays where it is until the pointer is clearly nearer the next.
  if (shown && (landing.at !== shown.at || landing.after !== shown.after)) {
    const there = before ? here.top : here.top + here.height;
    if (Math.abs(want - there) + STICK > Math.abs(want - slotTop)) return { at: shown.at, after: shown.after };
  }
  return landing;
}
const STICK = 3;   // pixels nearer the next gap the pointer must be before the slot leaves the one it is in

/** The indentation a line made for a file takes at `landing`: from the nearest line above that isn't blank. */
function indentAt(state, landing) {
  const doc = state.doc;
  for (let n = doc.lineAt(landing.at).number - (landing.after ? 0 : 1); n >= 1; n--) {
    const text = doc.line(n).text;
    if (text.trim()) return indentAfter(text);
  }
  return "";
}

// ── The extension ───────────────────────────────────────────────────────────────────────────────────────────────

/**
 * @param hooks.onSetDropped(text, name)   a set dropped on the code opens as a set
 * @param hooks.onLinkDropped(link)        a Sonic Pi link dropped on the code opens as the link does
 * @param hooks.droppedPaths(files)        the paths of files just dropped, where there is a plugin to give them
 * @param hooks.draggedPaths()             the paths of the files being dragged now, where a plugin knows them
 * @param hooks.givesPaths()               whether dropped files' paths will be told (there is a plugin)
 */
export function dropPreview(hooks = {}) {
  let inside = 0;   // dragenters not yet matched by a dragleave: 0 is outside the editor
  const clear = (view) => { if (view.state.field(slotField).slot) view.dispatch({ effects: place.of(null) }); };

  /** What is being dragged, if it is this module's to show: a card of this page's, or files. */
  const dragging = (event) => {
    if (carried) return { card: carried };
    if ([...(event.dataTransfer?.types ?? [])].includes("Files")) {
      const kinds = [...(event.dataTransfer.items ?? [])].filter((i) => i.kind === "file").map((i) => i.type || "");
      return { paths: hooks.draggedPaths?.() ?? null, kinds };
    }
    return null;
  };

  /** The slot for `what`, where the pointer is. */
  const show = (view, event, what) => {
    const current = view.state.field(slotField).slot;
    // what it will put in, and so how tall it stands, is known before where: a card's is its own; a file's line is
    // as tall wherever it lands, only its indentation differs
    const known = (indent) => what.card ?? (what.paths ? dragged(what.paths, indent) : draggedKinds(what.kinds, indent, Boolean(hooks.givesPaths?.())));
    const sized = known("");
    const landing = landingAt(view, event.clientY, slotHeight(view, sized.title, sized.code));
    const { title, code } = what.card ? sized : known(indentAt(view.state, landing));
    if (current && current.at === landing.at && current.after === landing.after && current.title === title && current.code === code) return;
    const from = places(view);
    view.dispatch({ effects: place.of({ at: landing.at, after: landing.after, title, code, height: slotHeight(view, title, code) }) });
    glide(view, from);
  };

  /** `text` goes in at `landing` on lines of its own, as one change; the slot goes, and what landed is lit a moment. */
  const putIn = (view, landing, text) => {
    const lines = text.endsWith("\n") ? text : `${text}\n`;
    const insert = landing.after ? `\n${lines}` : lines;
    const from = Math.min(landing.at, view.state.doc.length);
    const first = from + (landing.after ? 1 : 0), caret = from + insert.length - 1;   // the caret at the end of the last line that landed
    view.focus();
    view.dispatch({ changes: { from, insert }, selection: { anchor: caret }, effects: [place.of(null), land.of({ from: first, to: caret })], userEvent: "input.drop", scrollIntoView: true });
    setTimeout(() => { if (view.dom.isConnected) view.dispatch({ effects: land.of(null) }); }, SETTLE_MS);
  };

  const over = (event, view) => {
    const what = dragging(event);
    if (!what) return false;
    event.preventDefault();
    if (event.dataTransfer) event.dataTransfer.dropEffect = "copy";
    show(view, event, what);
    return true;
  };

  return [
    slotField,
    EditorView.domEventHandlers({
      dragenter(event, view) { inside++; return over(event, view); },
      dragover: over,
      dragleave(event, view) {
        inside = Math.max(0, inside - 1);
        if (!inside) clear(view);   // out of the editor: nothing happened (back in, the next dragover shows it again)
        return false;
      },
      drop(event, view) {
        inside = 0;
        const shown = view.state.field(slotField).slot;
        const landing = shown ?? landingAt(view, event.clientY, 0);
        if (carried) {
          const { code } = carried;
          if (landing) putIn(view, landing, code); else clear(view);
          return true;
        }
        const files = [...(event.dataTransfer?.files ?? [])];
        if (!files.length) {
          clear(view);
          const links = event.dataTransfer?.getData("text/uri-list") || event.dataTransfer?.getData("text/plain") || "";
          const link = links.split(/\r?\n/).find((l) => !l.startsWith("#") && l.includes("#code="));
          if (!link) return false;
          hooks.onLinkDropped?.(link.trim());
          return true;
        }
        const read = Promise.all(files.map((f) => f.text().then((text) => ({ name: f.name, text }), () => ({ name: f.name, text: null }))));
        const paths = Promise.resolve(hooks.droppedPaths?.(files) ?? null).catch(() => null);
        Promise.all([read, paths]).then(([read, paths]) => {
          const result = dropped(read, paths, landing ? indentAt(view.state, landing) : "");
          if (result.set) { clear(view); return hooks.onSetDropped?.(result.set.text, result.set.name); }
          if (result.text && landing) putIn(view, landing, result.text); else clear(view);
        });
        return true;
      },
    }),
    // A drag from this page that ended anywhere but here leaves nothing shown: each editor hears the end of one
    // (carryNothing) for as long as it stands.
    ViewPlugin.define((view) => {
      const ended = () => { inside = 0; clear(view); };
      watchers.add(ended);
      return { destroy() { watchers.delete(ended); } };
    }),
  ];
}
