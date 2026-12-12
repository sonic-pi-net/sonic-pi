// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Which lines of a run's code are alive: a sound's line while the sound lasts, a with_fx's header while its fx is
// open, a live loop's header while the loop goes round. The editor keeps those lit between their flashes (main.js
// paintHeld, editor.js setHeld), so a long pad holds its line and a hi-hat blinks.
// Nothing new is asked of the runtime. A sound and an fx are nodes: the record of each (gui-stream.js "synth") says its
// node and the line it was made on, and the process table has a row for the node until SuperSonic says it has ended
// (scheduler.rb table_pass: the engine's /n_end). A live loop is a thread, with a row while it runs.
// A line is first held at its flash's moment (begin), not when its sound was scheduled, which is a schedule-ahead
// earlier.
const KIND = { liveLoop: 2, fx: 6, synth: 7, sample: 8 }, DONE = 3;   // process-tree.js KIND, STATE (done, and after it error and stopped)
const GRACE = 1;        // seconds a node or a thread may go without a row after its moment before it is given up
const MOST = 4096;      // records kept waiting for their flash

/** @param fields  the process table's fields, in a row's order (runtime.js PROCESS_FIELDS) */
export function createAlive({ fields }) {
  const width = fields.length, KIND_AT = fields.indexOf("kind"), STATE_AT = fields.indexOf("state"), NODE_AT = fields.indexOf("node"), UID_AT = fields.indexOf("uid");
  const made = new Map();    // "job thread t line" -> the nodes made there, until that moment's flash
  const holds = new Map();   // "n job line" -> { job, line, by, nodes: Map(node -> seen), since } | "t thread" -> { job, line, by, thread, seen, since }
  const at = (job, thread, t, line) => `${job} ${thread} ${t} ${line}`;
  return {
    /** A record as it comes from the runtime: a synth's or an fx's is kept for its line's flash. */
    note(r) {
      if (r.kind !== "synth" || r.node == null || !r.line || r.job == null) return;
      const key = at(r.job, r.thread, r.t, r.line), nodes = made.get(key);
      if (nodes) nodes.push(r.node); else made.set(key, [r.node]);
      if (made.size > MOST) made.delete(made.keys().next().value);
    },
    /** The lines a thread lit at one moment (main.js flashLine), line -> what lit it, as they light; `now`, the
     *  session's clock. A line with nodes of its own is held while any of them lasts. The least of the block lines,
     *  when it has no node, is a live loop's header at the start of a round (a with_fx's header has its fx's node,
     *  and comes before its own end and inside any loop's): held while the thread runs. */
    begin(job, thread, t, lines, now) {
      let least = Infinity, leastHasNode = false;
      for (const [line, by] of lines) if (by === "block" && line < least) least = line;
      for (const [line, by] of lines) {
        const nodes = made.get(at(job, thread, t, line));
        if (!nodes) continue;
        made.delete(at(job, thread, t, line));
        if (line === least) leastHasNode = true;
        const key = `n ${job} ${line}`, hold = holds.get(key) ?? { job, line, by, nodes: new Map(), since: now };
        hold.since = now;
        for (const n of nodes) hold.nodes.set(n, false);
        holds.set(key, hold);
      }
      if (least < Infinity && !leastHasNode) holds.set(`t ${thread}`, { job, line: least, by: "block", thread, seen: false, since: now });
    },
    /** The lines held now, [{ job, line, by }], from the process table as it stands (its rows, `fields` wide);
     *  idOf(uid), a thread's id as the records say it. What has ended is forgotten. */
    frame(table, now, idOf) {
      const going = new Set(), threads = new Set();
      for (let i = 0; table && i + width <= table.length; i += width) {
        const kind = table[i + KIND_AT], on = table[i + STATE_AT] < DONE;   // running, sleeping or waiting: not done, in error or stopped
        if (!on) continue;
        if (kind === KIND.liveLoop) threads.add(idOf(table[i + UID_AT]));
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
        out.push({ job: h.job, line: h.line, by: h.by });
      }
      return out;
    },
    clear() { made.clear(); holds.clear(); },
    /** How many lines are held. */
    get size() { return holds.size; },
  };
}
