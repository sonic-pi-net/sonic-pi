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
// lines, so a sound written over several lines, recorded on its first, keeps all of them lit.
// A MIDI note is a note-on and its note-off, not a node (Sam, 13 Dec 2026: lit as a note, not flashed at each message):
// its line is held from the note-on's moment until its note-off is sent. A midi call's off is recorded with its on, a
// sustain ahead (lang_more.rb midi), so its end is known as it begins; notes that overlap, a sustain longer than the
// sleep, hold the line until the last of them ends. Notes are paired as the piano roll pairs them (piano-roll.js
// "midi"): by run, channel and note, a note-on of a note already sounding ending it, as MIDI does.
// A hold starts at its flash's time (begin), not when its sound was scheduled, a schedule-ahead earlier.
const KIND = { main: 1, liveLoop: 2, named: 3, thread: 4, fx: 6, synth: 7, sample: 8 }, DONE = 3;   // process-tree.js KIND, STATE (done, and after it error and stopped)
const THREADS = new Set([KIND.main, KIND.liveLoop, KIND.named, KIND.thread]);
const HELD_BY_THREAD = new Set(["block", "thread"]);   // flash records whose lines are held while their thread runs
const NOTES_OFF = new Set([120, 123]);   // the control changes that end a channel's notes: all sound off, all notes off
const GRACE = 1;        // seconds a node or a thread may go without a row after its moment before it is given up
const MOST = 4096;      // records kept waiting for their flash

/** @param fields  the process table's fields, in a row's order (runtime.js PROCESS_FIELDS) */
export function createAlive({ fields }) {
  const width = fields.length, KIND_AT = fields.indexOf("kind"), STATE_AT = fields.indexOf("state"), NODE_AT = fields.indexOf("node"), UID_AT = fields.indexOf("uid");
  const made = new Map();    // "job thread t line" -> the nodes made there, until that moment's flash
  const started = new Map();   // "job thread t line" -> the MIDI notes begun there ({ channel, off }), until that moment's flash
  const sounding = new Map();  // "job channel note" -> a MIDI note whose note-off has not been sent
  const holds = new Map();   // "n job line" -> { job, lines, by, nodes: Map(node -> seen), since } | "m job line" -> { job, lines, by, notes: Set } | "t thread" -> { job, lines, by, thread, seen, since }
  const at = (job, thread, t, line) => `${job} ${thread} ${t} ${line}`;
  const end = (key, n, time) => { n.off = Math.min(n.off ?? Infinity, time); sounding.delete(key); };
  // a MIDI record: a note-on begins a note (one at velocity 0 is a note-off, as MIDI has it), a note-off ends it, and
  // all notes off or all sound off ends every note on its channel (every channel when sent on all, -1), whatever the run
  function midi(r) {
    const [, channel, a, b] = r.args ?? [];
    if (r.path === "/control_change") {
      if (NOTES_OFF.has(a)) for (const [key, n] of sounding) if (channel === -1 || n.channel === channel) end(key, n, r.time);
      return;
    }
    if (r.path !== "/note_on" && r.path !== "/note_off") return;
    const key = `${r.job} ${channel} ${a}`, before = sounding.get(key);
    if (before) end(key, before, r.time);
    if (r.path !== "/note_on" || b === 0 || !r.line) return;
    const n = { channel, off: null }, moment = at(r.job, r.thread, r.t, r.line), notes = started.get(moment);
    sounding.set(key, n);
    if (sounding.size > MOST) { const [oldest, o] = sounding.entries().next().value; end(oldest, o, r.time); }   // kept no longer, so ended: never held for good
    if (notes) notes.push(n); else started.set(moment, [n]);
    if (started.size > MOST) started.delete(started.keys().next().value);
  }
  return {
    /** A record as it comes from the runtime: a synth's or an fx's is kept for its line's flash, and a control's, with the
     *  node it is aimed at (gui-stream.js "control"), so its line rests lit as the sound's does, not flashing out and back
     *  at each control. A MIDI record's note-on, note-off or notes off (midi, above). */
    note(r) {
      if (r.kind === "midi") return r.job == null ? undefined : midi(r);
      if ((r.kind !== "synth" && r.kind !== "control") || r.node == null || !r.line || r.job == null) return;
      const key = at(r.job, r.thread, r.t, r.line), nodes = made.get(key);
      if (nodes) nodes.push(r.node); else made.set(key, [r.node]);
      if (made.size > MOST) made.delete(made.keys().next().value);
    },
    /** The flash records a thread sent for one time (main.js flashLine), each { line, lines, by }, as they light;
     *  `now`, the session's clock. A live_loop's ("block") or an in_thread's ("thread") holds its lines while its
     *  thread runs, from this round on: it takes no nodes, so a sound on its line holds the line too, for as long as
     *  it plays. Any other holds its lines until the last node made, or controlled, on its line at that time ends,
     *  and until the last MIDI note begun there ends; with neither (a control change), it holds nothing. */
    begin(job, thread, t, flashes, now) {
      for (const { line, lines, by } of flashes) {
        if (HELD_BY_THREAD.has(by)) { holds.set(`t ${thread}`, { job, lines, by, thread, seen: false, since: now }); continue; }
        const notes = started.get(at(job, thread, t, line));
        if (notes) {
          started.delete(at(job, thread, t, line));
          const key = `m ${job} ${line}`, hold = holds.get(key) ?? { job, lines, by, notes: new Set() };
          for (const n of notes) hold.notes.add(n);
          holds.set(key, hold);
        }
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
        if (h.notes) {
          for (const n of h.notes) if (n.off != null && n.off <= now) h.notes.delete(n);
          if (!h.notes.size) { holds.delete(key); continue; }
        } else if (h.nodes) {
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
    clear() { made.clear(); started.clear(); sounding.clear(); holds.clear(); },
    /** Stop: every MIDI note let go, its note-off sent or not (a stopped run's off may never go out). */
    notesOff() {
      started.clear();
      sounding.clear();
      for (const [key, h] of holds) if (h.notes) holds.delete(key);
    },
    /** How many lines are held. */
    get size() { return holds.size; },
  };
}
