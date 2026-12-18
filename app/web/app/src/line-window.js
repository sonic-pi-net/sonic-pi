// SPDX-License-Identifier: AGPL-3.0-or-later
// A pane's lines live in a buffer; the document holds the window you can see. For every pane that takes lines as a
// program plays: the log and the cues (main.js), the Logs pane and the Debug pane's OSC logs (logs.js).
//
// These panes take hundreds of lines a second (a controller, a busy program's OSC), and a browser lays out a
// scrolling box every time something is added to it, so the cost of one line grows with how many the box holds. The
// pane keeps its lines here and the document holds `window` of them: what a line costs does not depend on how many
// came before it, and the buffer can be large. The Debug pane's OSC logs once kept every line in the page, 5000
// each: a minute of a two-loop program took the page from 60 frames a second to 4 (2026-12-18).
//
// The buffer is deliberately the whole state of the pane, in order, owned here. That is the shape a shared
// memory segment would have (the runtime writing, the page rendering a window of it), so this can become that
// without the rendering changing.
import { userScrolling } from "./user-scroll.js";

export const WINDOW = 150;   // lines in the document at once: a tall log pane shows ~40

// Where a line is in its pane, in the pane's own pixels (as its scrollTop is: a pane may be zoomed, and a line's place
// on the screen is not): a cue's row lays out as its cells (style.css), so by the first that has a box.
const lineTop = (node) => ((node.getClientRects().length ? node : [...node.children].find((c) => c.getClientRects().length)) ?? node).offsetTop;

/**
 * An entry is a line's data and how to build it ({ make(): Node }); its node (entry.node) exists only while the line
 * is in the window. The box says when it has nothing to show (data-empty).
 * @param {HTMLElement} box the scrolling element
 * @param {Node} inner where the window's lines go: the box, or what holds them inside it (its shadow root's pane)
 * @param {number} max lines the pane remembers: nearly free, as only `window` of them are in the document
 * @param {number} window lines in the document at once
 * @param {number} endWithin how near its end, in px, the box counts as at it
 * @returns the pane: rows (the buffer), pending (lines waiting for take), shown (the entries in the page), first,
 *   following, byPlayer (user-scroll.js), and add, take, draw, clear
 */
export function lineWindow(box, inner, { max, window = WINDOW, endWithin = 40 }) {
  const pane = { rows: [], first: 0, pending: [], following: true, shown: [], inner, byPlayer: userScrolling(box), window, add, take, draw, clear };
  // Turn off the browser's scroll anchoring. draw() removes lines from the top as the window moves and keeps
  // scrollTop where it is; with anchoring on, Chromium and WebKit also move scrollTop up by the removed lines' height.
  // At the end of the pane, that moved it off the end straight after a wheel, so the scroll handler stopped following
  // (the Debug pane's To SuperSonic log in WebKit, 2026-12-18).
  box.style.overflowAnchor = "none";

  // The window is the last `window` lines while the pane follows the end, else the ones around where it was left.
  // What is in the page (pane.shown) and the window are each a run of the buffer's lines, so a change moves their
  // ends: lines that left come out, new ones go in before or after those that stay, and those stay where they are.
  // Putting a line back that is already in the page would have the browser lay out every line in the window again; a
  // busy program's log did that for every line it sent.
  function draw() {
    const rows = pane.rows;
    const first = pane.following ? Math.max(0, rows.length - window) : Math.min(pane.first, Math.max(0, rows.length - window));
    pane.first = first;
    const want = rows.slice(first, first + window);
    box.toggleAttribute("data-empty", !rows.length);   // only as it changes: the same state is no change to the page
    const keep = new Set(want);
    // a line that has left the window comes out, and gives its node back: the buffer keeps only what the line says
    for (const e of pane.shown) if (!keep.has(e)) { e.node.remove(); e.node = null; }
    // those that stay are a run of the window (two runs of the buffer share one), from `at`
    const stay = pane.shown.filter((e) => keep.has(e));
    const at = stay.length ? want.indexOf(stay[0]) : want.length;
    const make = (list) => { const batch = document.createDocumentFragment(); for (const e of list) batch.appendChild(e.node = e.make()); return batch; };
    if (at) inner.insertBefore(make(want.slice(0, at)), inner.firstChild);
    if (at + stay.length < want.length) inner.appendChild(make(want.slice(at + stay.length)));
    pane.shown = want;
    // Skip this just after a wheel, touch, key or pointer scroll (pane.byPlayer, user-scroll.js): setting scrollTop
    // stops any scroll animation the browser is running (wheel scrolling on Linux and Windows), and its first frames
    // are still within `endWithin` of the end, where pane.following stays true. Without the skip, the next line
    // stopped the scroll at its first frame, and a filling pane could not be scrolled back with the wheel.
    if (pane.following && !pane.byPlayer()) box.scrollTop = box.scrollHeight;
  }

  // A line to come: it waits (a hidden pane's until it is shown, any pane's until the next frame) for take. Only the
  // last `max` wait, trimmed in batches, not one shift a line.
  function add(entry) {
    pane.pending.push(entry);
    if (pane.pending.length > max + 500) pane.pending.splice(0, pane.pending.length - max);
  }

  // What waited goes into the buffer, which keeps its last `max`, and the window is drawn.
  function take() {
    if (!pane.pending.length) return;
    for (const e of pane.pending) pane.rows.push(e);
    pane.pending.length = 0;
    if (pane.rows.length > max) {
      const drop = pane.rows.length - max;
      pane.rows.splice(0, drop);   // any of them in the page come out as it is drawn
      pane.first = Math.max(0, pane.first - drop);
    }
    draw();
  }

  // Clearing a pane drops its buffer too, or what it was keeping would come back on the next line.
  function clear() { pane.rows.length = 0; pane.pending.length = 0; pane.first = 0; pane.following = true; draw(); }

  // Scrolled off the end: the pane stops following and shows where it was left, and older lines are brought in as
  // it reaches the top of the window. Scrolled back to the end: it follows again.
  // Only scrolling by the player lets go of the end: a wheel, a touch, a key, the scrollbar dragged (pane.byPlayer,
  // user-scroll.js). A scroll event from the browser moving the box does not, and the pane is put back at its end.
  box.addEventListener("scroll", () => {
    if (!box.clientHeight) return;   // hidden
    const atEnd = box.scrollHeight - box.scrollTop - box.clientHeight < endWithin;
    if (!atEnd && pane.following && !pane.byPlayer()) { box.scrollTop = box.scrollHeight; return; }   // not the player: back to the end
    if (atEnd !== pane.following) {
      pane.following = atEnd;
      if (atEnd) { draw(); return; }
      // let go of the end: scrolled straight to the top (a fling, Home), the older lines come in now, as no scroll
      // follows to ask for them
    }
    if (!pane.following && box.scrollTop < 60 && pane.first > 0) {
      // the older lines go above, and what is seen stays where it is: the window's first line stays in it, and the
      // view moves down by as far as that line did
      const mark = pane.shown[0]?.node, was = mark ? lineTop(mark) : 0;
      pane.first = Math.max(0, pane.first - Math.floor(window / 2));
      draw();
      if (mark?.isConnected) box.scrollTop += lineTop(mark) - was;
    }
  }, { passive: true });

  return pane;
}
