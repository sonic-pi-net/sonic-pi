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
//   deck.add(card);            // and deck.detach() before the cards are replaced: a playing one is adopted back by its key
//   deck.runs(live); deck.error(r, explain); deck.flash(job, line); deck.record(r); deck.release(job); deck.owns(job)   // from the session (main.js)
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

/**
 * @param hooks { play(code, {scopeSlot}) → Promise<job|null>, stopRun(job, fade), scopeFrame(slot, n) → frame|null }
 * @param host  the element whose Escape stops the playing card (the pane, the page)
 */
export function createDeck(hooks, host = null) {
  const cards = [];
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
    try { job = await hooks.play(code, { scopeSlot: g.slot }); } catch (e) { card.setError(String(e?.message ?? e)); }
    card.setBooting(false);
    g.starting--;
    if (job == null) {
      card.setError(card.el.querySelector(".qs-state").textContent || "The program did not start");
      if (playing === g && !g.jobs.size) { playing = null; card.setPlaying(false); }
      return;
    }
    if (playing !== g) { hooks.stopRun(job, 0); return; }   // stopped while its head ran
    g.jobs.set(job, code);
    g.last = job;
    card.job = job;
    card.setPlaying(true, readFrame);
    if (lastError && owns(lastError[0].job)) { const [r, explain] = lastError; lastError = null; api.error(r, explain); }   // it failed in its head, before play returned
  }

  function stop() {
    if (!playing) return;
    const p = playing;
    for (const job of p.jobs.keys()) hooks.stopRun(job, FADE);   // each run it started: one that is over is nothing to stop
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
      return card;
    },
    /** The cards are about to be replaced: their rings stop; a playing group carries on, for its card to be adopted back. */
    detach() { for (const c of cards) c.detach(); cards.length = 0; },
    /** The card known by this key. */
    find(key) { return cards.find((c) => c.key === key) ?? null; },
    /** The session's live runs (its status): none of the playing card's among them is a card that has finished. */
    runs(live) {
      if (!playing || playing.starting || live.some((job) => playing.jobs.has(job))) return;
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
    /** A sound of this job's, from this line: the playing card flashes it. */
    flash(job, line) { if (owns(job) && line > WRAP_LINES) playing.card.flash(line - WRAP_LINES); },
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
    release(job) { if (owns(job)) { playing.card.job = null; playing.card.setPlaying(false); playing = null; } },
    stop,
    /** The playing card's latest run, or null. */
    get playing() { return playing?.last ?? null; },
  };
  host?.addEventListener("keydown", (e) => { if (e.key === "Escape" && playing) stop(); });
  return api;
}
