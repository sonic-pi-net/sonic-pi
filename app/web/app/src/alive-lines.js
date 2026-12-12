// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Which lines of a run's code to keep lit between flashes: every line of a sound while it plays, a control's while the
// sound it controls plays, a with_fx's header and end while its fx is open, a live_loop's or an in_thread's header and
// end while its thread runs. main.js paintHeld passes them to editor.setHeld and to each card's, so a long pad stays
// lit and a hi-hat blinks.
// Sounds and fx are nodes: each synth record (gui-stream.js "synth") has its node and line, and the process table has
// a row for the node until SuperSonic reports that it ended (scheduler.rb table_pass: the engine's /n_end). A
// live_loop and an in_thread are threads, with a row while they run. Each flash record (scheduler.rb record_flash) has the line of the
// synth or fx records it goes with, and every line to light: begin finds the nodes by that line and holds all the
// lines, so a sound written over several lines, recorded on its last, keeps all of them lit.
// A hold starts at its flash's time (begin), not when its sound was scheduled, a schedule-ahead earlier.
const KIND = { main: 1, liveLoop: 2, named: 3, thread: 4, fx: 6, synth: 7, sample: 8 }, DONE = 3;   // process-tree.js KIND, STATE (done, and after it error and stopped)
const THREADS = new Set([KIND.main, KIND.liveLoop, KIND.named, KIND.thread]);
const HELD_BY_THREAD = new Set(["block", "thread"]);   // flash records whose lines are held while their thread runs
const GRACE = 1;        // seconds a node or a thread may go without a row after its moment before it is given up
const MOST = 4096;      // records kept waiting for their flash

/** @param fields  the process table's fields, in a row's order (runtime.js PROCESS_FIELDS) */
export function createAlive({ fields }) {
  const width = fields.length, KIND_AT = fields.indexOf("kind"), STATE_AT = fields.indexOf("state"), NODE_AT = fields.indexOf("node"), UID_AT = fields.indexOf("uid");
  const made = new Map();    // "job thread t line" -> the nodes made there, until that moment's flash
  const holds = new Map();   // "n job line" -> { job, lines, by, nodes: Map(node -> seen), since } | "t thread" -> { job, lines, by, thread, seen, since }
  const at = (job, thread, t, line) => `${job} ${thread} ${t} ${line}`;
  return {
    /** A record as it comes from the runtime: a synth's or an fx's is kept for its line's flash, and a control's, with the
     *  node it is aimed at (gui-stream.js "control"), so its line rests lit as the sound's does, not flashing out and back
     *  at each control. */
    note(r) {
      if ((r.kind !== "synth" && r.kind !== "control") || r.node == null || !r.line || r.job == null) return;
      const key = at(r.job, r.thread, r.t, r.line), nodes = made.get(key);
      if (nodes) nodes.push(r.node); else made.set(key, [r.node]);
      if (made.size > MOST) made.delete(made.keys().next().value);
    },
    /** The flash records a thread sent for one time (main.js flashLine), each { line, lines, by }, as they light;
     *  `now`, the session's clock. A live_loop's ("block") or an in_thread's ("thread") holds its lines while its
     *  thread runs, from this round on: it takes no nodes, so a sound on its line holds the line too, for as long as
     *  it plays. Any other holds its lines until the last node made, or controlled, on its line at that time ends;
     *  with none (a MIDI message), it holds nothing. */
    begin(job, thread, t, flashes, now) {
      for (const { line, lines, by } of flashes) {
        if (HELD_BY_THREAD.has(by)) { holds.set(`t ${thread}`, { job, lines, by, thread, seen: false, since: now }); continue; }
        const nodes = made.get(at(job, thread, t, line));
        if (!nodes) continue;
        made.delete(at(job, thread, t, line));
        const key = `n ${job} ${line}`, hold = holds.get(key) ?? { job, lines, by, nodes: new Map(), since: now };
        hold.since = now;
        for (const n of nodes) hold.nodes.set(n, false);
        holds.set(key, hold);
      }
    },
    /** The lines held now, [{ job, line, by }], from the process table as it stands (its rows, `fields` wide);
     *  idOf(uid), a thread's id as the records say it. What has ended is forgotten. */
    frame(table, now, idOf) {
      const going = new Set(), threads = new Set();
      for (let i = 0; table && i + width <= table.length; i += width) {
        const kind = table[i + KIND_AT], on = table[i + STATE_AT] < DONE;   // running, sleeping or waiting: not done, in error or stopped
        if (!on) continue;
        if (THREADS.has(kind)) threads.add(idOf(table[i + UID_AT]));
        else if (kind === KIND.fx || kind === KIND.synth || kind === KIND.sample) going.add(table[i + NODE_AT]);
      }
      const out = [], late = (h) => now - h.since > GRACE;
      for (const [key, h] of holds) {
        if (h.nodes) {
          for (const [n, seen] of h.nodes) {
            if (going.has(n)) { if (!seen) h.nodes.set(n, true); } else if (seen || late(h)) h.nodes.delete(n);
          }
          if (!h.nodes.size) { holds.delete(key); continue; }
        } else if (threads.has(h.thread)) h.seen = true;
        else if (h.seen || late(h)) { holds.delete(key); continue; }
        for (const line of h.lines) out.push({ job: h.job, line, by: h.by });
      }
      return out;
    },
    clear() { made.clear(); holds.clear(); },
    /** How many lines are held. */
    get size() { return holds.size; },
  };
}
