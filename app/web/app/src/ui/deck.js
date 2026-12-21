// SPDX-License-Identifier: AGPL-3.0-or-later
// A deck: the cards (./card.js) in one place, of which one plays at a time, on a scope slot of its own — the
// quickstart pane's, the docs pane's, a site page's, the web tutorial's. A playing card is its runs: every Play is
// a run of the runtime's, there from its start to its end as any run is, so Play again runs the code again and a
// live loop the first run started takes the new code, moving under the new run as it does (Scheduler#move_loop).
// Stop stops each run the card started, as a subtree (Scheduler#stop_run) — its threads now, its sounds faded out
// and freed — and nothing else. The card has no group of its own: a group made for each play was there for good,
// fourteen plays fourteen groups in the Threads pane. Whether a run is still live (a thread, an fx or a sound
// under it) is the runtime's to say, in the session's status; the deck only reads it.
//
//   const deck = createDeck({ play, stopRun, scopeFrame }, host);
//   const deck = createDeck({ …, kept }, host, where);   // a plugin's: its runs are labelled, for a page made again to take back
//   deck.add(card);            // and deck.detach() before the cards are replaced: a playing one is adopted back by its key
//   deck.runs(live); deck.error(r, explain); deck.flashLines(job, lines, joined); deck.setHeld(held); deck.record(r); deck.release(job); deck.owns(job)   // from the session (main.js)
import { tr } from "../i18n.js";
const SLOTS = 8;   // scope slots the cards share, below the live loops' (10 up), as native's cards have
// wrapped() puts a card's code inside with_fx :scope_out, so the card's rings draw only that card's sound. Leading
// use_real_time and use_debug false lines stay above the with_fx line: the scope_out is created 0.5 s ahead
// (sched-ahead) and would delay a live synth's notes by that long. Every other line of the card runs WRAP_LINES
// below its line number in the card, so the deck subtracts WRAP_LINES from the lines in flash, look and error records.
const WRAP_LINES = 1;
export function wrapped(code, scopeSlot) {
  const head = /^(?:(?:use_real_time|use_debug false)\n)+/.exec(code)?.[0] ?? "";
  return `${head}with_fx :scope_out, scope_num: ${scopeSlot} do\n${code.slice(head.length)}\nend\n`;
}
const FADE = 0.25;   // seconds a card's stop takes to turn its sounds down

// A plugin's page is made again each time its window opens, while its instance plays on: a card left playing would
// stand at rest, its Stop dead, over its own sound (10 December 2026). So a deck with hooks.kept gives each run a
// label, { where, key, slot }: the deck's place (a page's file, a pane's name: two pages' cards may share a key),
// the card's key and its scope slot. The instance keeps the label with the run and says it to a page that opens
// (plugin/core/instance.cpp SP_SAYS_OWNER), and hooks.kept() is the cards the live runs' labels name, each
// { where, key, jobs, last, slot } (keptCards, below; main.js). A deck takes back the card of its own among them.
// Nothing is stored: whose a run is, is known for as long as the run is.

/**
 * The cards the labelled runs name: `labels` a Map of job to its label ({ where, key, slot }), `live` the cards'
 * live runs. One entry a card, its runs in order, its slot its latest run's.
 */
export function keptCards(labels, live) {
  const cards = new Map();
  for (const job of [...live].sort((a, b) => a - b)) {
    const l = labels.get(job);
    if (!l) continue;
    const id = `${l.where}\n${l.key}`, c = cards.get(id) ?? { where: l.where, key: l.key, jobs: [], last: job, slot: l.slot };
    c.jobs.push(job); c.last = job; c.slot = l.slot;
    cards.set(id, c);
  }
  return [...cards.values()];
}
/** A run's label as the instance said it (JSON), read with care: { where, key, slot }, or null if it is not one. */
export function readLabel(text) {
  let l = null;
  try { l = JSON.parse(text); } catch { return null; }
  const ok = !!l && typeof l === "object" && typeof l.where === "string" && typeof l.key === "string" && Number.isInteger(l.slot) && l.slot >= 1 && l.slot <= SLOTS;
  return ok ? { where: l.where, key: l.key, slot: l.slot } : null;
}

/**
 * @param hooks { play(code, {scopeSlot}) → Promise<job|null>, stopRun(job, fade), scopeFrame(slot, n) → frame|null }
 * @param host  the element whose Escape stops the playing card (the pane, the page)
 * @param where the deck's place, or a function that says it now: with hooks.kept (the cards the instance's live runs
 *              name), each run is labelled with it (hooks.play's `label`) and a card kept as playing there is taken back
 */
export function createDeck(hooks, host = null, where = hooks.where ?? null) {
  const cards = [];
  const place = () => (hooks.kept && where != null ? String(typeof where === "function" ? where() : where) : null);
  const letGo = new Set();   // runs this deck stopped or let go to the editor: live a while yet (a fade) or for good, and not a card's to take back
  // a card kept as playing by a deck before this one, in this place: this deck's playing card, as if it had played it
  function takeBack(card) {
    const at = place();
    if (at == null || playing) return false;
    const e = hooks.kept().find((k) => k.where === at && k.key === card.key && !k.jobs.some((job) => letGo.has(job)));
    if (!e) return false;
    playing = { card, key: card.key, jobs: new Map(e.jobs.map((job) => [job, null])), last: e.last, slot: e.slot, starting: 0 };   // the code each ran is not kept: the card's own stands in (error)
    nextSlot = e.slot;   // the next card played is on the slot after
    card.job = e.last;
    card.setPlaying(true, readFrame);
    return true;
  }
  let playing = null;     // { card, key, jobs: Map from the job of each run the card started to the code that run was given, last, slot, starting: runs whose head is going }
  let lastError = null;   // [record, explain] for an error record that arrived before hooks.play returned its job
  let nextSlot = 0;

  const readFrame = () => (playing ? hooks.scopeFrame?.(playing.slot, 1024) ?? null : null);
  const owns = (job) => !!playing && job != null && playing.jobs.has(job);

  async function play(card) {
    if (playing && playing.card !== card) stop();   // one card at a time
    card.setError(null);
    card.setBooting(true);
    if (!playing) card.clearOutput?.();   // a run from rest starts a fresh page of output; a run again adds to it
    const g = playing ?? (playing = { card, key: card.key, jobs: new Map(), last: null, slot: 1 + (nextSlot++ % SLOTS), starting: 0 });
    g.starting++;
    let job = null;
    const code = card.code();   // error() explains against this copy: the card may be edited after the run starts
    const at = place();
    try { job = await hooks.play(code, { scopeSlot: g.slot, ...(at != null && { label: { where: at, key: card.key, slot: g.slot } }) }); } catch (e) { card.setError(String(e?.message ?? e)); }
    card.setBooting(false);
    g.starting--;
    if (job == null) {
      card.setError(card.el.querySelector(".qs-state").textContent || tr("The program did not start"));
      if (playing === g && !g.jobs.size) { playing = null; card.setPlaying(false); }
      return;
    }
    if (playing !== g) { hooks.stopRun(job, 0); return; }   // stopped while its head ran
    g.jobs.set(job, code);
    // card.most is how many runs can sound at once (docs.js createInstrument sets it with `through`): past it, fade out the oldest
    while (g.jobs.size > (card.most ?? Infinity)) { const [oldest] = g.jobs.keys(); g.jobs.delete(oldest); letGo.add(oldest); hooks.stopRun(oldest, FADE); }
    g.last = job;
    card.job = job;
    card.setPlaying(true, readFrame);
    if (lastError && owns(lastError[0].job)) { const [r, explain] = lastError; lastError = null; api.error(r, explain); }   // it failed in its head, before play returned
  }

  function stop() {
    if (!playing) return;
    const p = playing;
    for (const job of p.jobs.keys()) { hooks.stopRun(job, FADE); letGo.add(job); }   // each run it started: one that is over is nothing to stop
    playing = null;
    p.card.job = null;
    p.card.setPlaying(false);
  }

  const api = {
    cards,
    /** A card joins the deck: its transport is the deck's. A card re-made while playing (a re-render) is adopted by its key. */
    add(card) {
      cards.push(card);
      card.onRun = () => play(card);   // and again while playing: the code runs again, a live loop taking the new code
      card.onStop = () => { if (playing?.card === card) stop(); };
      card.onReset = () => { if (playing?.card === card) play(card); };   // heard as well as seen
      if (playing && playing.key === card.key && playing.card !== card) { playing.card = card; card.job = playing.last; card.setPlaying(true, readFrame); }
      else takeBack(card);
      return card;
    },
    /** The cards are about to be replaced: their rings stop; a playing group carries on, for its card to be adopted back. */
    detach() { for (const c of cards) c.detach(); cards.length = 0; },
    /** The card known by this key. */
    find(key) { return cards.find((c) => c.key === key) ?? null; },
    /** The session's live runs (its status): none of the playing card's among them is a card that has finished.
     *  With nothing playing, a card the instance's live runs name is taken back (a page made again: takeBack). */
    runs(live) {
      if (!playing) { if (place() != null) cards.some(takeBack); return; }
      if (playing.starting || live.some((job) => playing.jobs.has(job))) return;
      const p = playing;
      playing = null; p.card.job = null; p.card.setPlaying(false);
    },
    /**
     * Shows an error record on the playing card. `explain(r, { code, wrap })` is friendly.js explainRecord. The
     * footer text is its headline, without backticks, plus the line number in the card's code.
     */
    error(r, explain) {
      if (!playing || (r.job != null && !owns(r.job))) { lastError = [r, explain]; return; }   // kept for the card whose play has not returned yet
      const code = playing.jobs.get(r.job) ?? playing.card.code();
      const e = explain(r, { code, wrap: WRAP_LINES });
      const line = e.line || e.at;
      const headline = String(e.headline).replaceAll("`", "");
      // add (line N) when N is a line of `code` and the headline has no line number already
      const shown = line >= 1 && line <= code.split("\n").length && !/\bline \d/.test(headline) ? ` (line ${line})` : "";
      playing.card.setError(`${headline}${shown}`);
    },
    /** The lines of this job's that sounded at one moment, line -> what lit it, and `joined`, those in one statement
     *  with the line before (main.js flashLine): the playing card lights them. */
    flashLines(job, lines, joined = new Set()) {
      if (!owns(job)) return;
      const mine = new Map(), ours = new Set();
      for (const [line, by] of lines) if (line > WRAP_LINES) mine.set(line - WRAP_LINES, by);
      for (const line of joined) if (line - 1 > WRAP_LINES) ours.add(line - WRAP_LINES);
      if (mine.size) playing.card.flashLines(mine, ours);
    },
    /** The lines kept lit between their flashes (main.js paintHeld), [{ job, line, by }], all of them each time: the
     *  playing card keeps its own. */
    setHeld(entries) {
      if (!playing) return;
      const mine = new Map();
      for (const { job, line, by } of entries) if (owns(job) && line > WRAP_LINES && !mine.has(line - WRAP_LINES)) mine.set(line - WRAP_LINES, by);
      playing.card.setHeld(mine);
    },
    /** An element a written list gave (main.js lookAt; `look`: the record's places): the playing card lights it. */
    look(job, look) {
      if (!owns(job) || look.line <= WRAP_LINES) return;
      const up = ([line, col]) => [line - WRAP_LINES, col];   // the card's own lines, without the wrap's
      playing.card.look({ ...look, line: look.line - WRAP_LINES, from: up(look.from), to: up(look.to) });
    },
    /** A record of one of the playing card's runs (or of a run just starting): its strip draws it. */
    record(r) { if (playing && (owns(r.job) || (playing.starting && r.job != null))) playing.card.record(r); },
    /** Whether this job is one of the playing card's. */
    owns,
    /** Whether a run of the playing card's is starting, its job not yet known: a sound of its head may arrive first. */
    get starting() { return !!playing?.starting; },
    /** The card whose run this job is lets it go, sounding on: the editor has it now. */
    release(job) { if (owns(job)) { for (const j of playing.jobs.keys()) letGo.add(j); playing.card.job = null; playing.card.setPlaying(false); playing = null; } },
    stop,
    /** The playing card's latest run, or null. */
    get playing() { return playing?.last ?? null; },
  };
  host?.addEventListener("keydown", (e) => { if (e.key === "Escape" && playing) stop(); });
  return api;
}
