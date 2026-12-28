// SPDX-License-Identifier: AGPL-3.0-or-later
// web/live-core.js with the real runtime (build/runtime, scripts/build-runtime.sh --wasm) on a clock of its own, and a
// loader whose loads come in when the test says: a run with nothing playing waits for what its first sounds need and
// starts, all of it, when it has it; nothing overtakes a sound held back for a load.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { decode } from "../../web/osc.js";
import { LiveCore, happenedAt, retime, nodeReport, clockSettled } from "../../web/live-core.js";
import { withHeapText } from "../../web/runtime.js";
import { createRecordReader } from "../../web/gui-stream.js";
import { lookSpan } from "../src/look-spans.js";
import { createDeck, wrapped } from "../src/ui/deck.js";
import { explainRecord, makeKnown } from "../src/friendly.js";
import { flacInfo } from "../../scripts/lib/flac-info.mjs";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../..");
const BUILT = path.join(ROOT, "build/runtime/sp_runtime.mjs");
const skip = fs.existsSync(BUILT) ? false : "build/runtime is not built (scripts/build-runtime.sh --wasm)";

const RUNTIME = !skip && (async () => {
  const { default: load } = await import(BUILT);
  const m = await load();
  if (m._sp_init() !== 0) throw new Error("the runtime did not boot");
  const bytes = fs.readFileSync(path.join(ROOT, "../../etc/buffers/rand-stream.wav"));
  const ptr = m._malloc(bytes.length);
  m.HEAPU8.set(bytes, ptr);
  m.ccall("sp_install_table", "number", ["string", "number", "number"], ["white", ptr, bytes.length]);
  m._free(ptr);
  const dir = path.join(ROOT, "../../etc/samples");
  m.ccall("sp_set_samples_dir", "number", ["string"], [dir]);
  const samples = fs.readdirSync(dir).filter((f) => f.endsWith(".flac")).sort();
  for (const f of samples) {
    const { rate, chans, frames } = flacInfo(fs.readFileSync(path.join(dir, f)));
    m.ccall("sp_install_sample", "number", ["string", "number", "number", "number", "number", "number"], [path.join(dir, f), frames, chans, rate, 0, 0]);
  }
  return { module: m, samples, synthdefFor: (name, fx = false) => m.ccall("sp_synthdef_for", "string", ["string", "number"], [name, fx ? 1 : 0]) };
})();

// loads that come in when come() says: everything asked for is in `asked`; `ready` names what is in already
function slowLoader(ready = new Set()) {
  const waits = new Map(), asked = new Set();
  const ask = (key) => {
    asked.add(key);
    if (!waits.has(key)) { let resolve; const p = new Promise((r) => (resolve = r)); waits.set(key, { p, resolve }); if (ready.has(key)) resolve(true); }
    return waits.get(key).p;
  };
  return {
    asked, ready,
    come(ok = true) { for (const [key, w] of waits) if (!ready.has(key)) { if (ok) ready.add(key); w.resolve(ok); } },
    synthDef: (name) => ask(name),
    synthDefReady: (name) => ready.has(name),
    loadBuffer: (bufnum) => ask(`b${bufnum}`),
    bufferReady: (bufnum) => ready.has(`b${bufnum}`),
    bufferLoaded: (bufnum) => ask(`b${bufnum}`),
    freeBuffer() {}, synthDefUrl() {},
  };
}

// a sound's bundle: its time, and its messages
function unbundle(b) {
  const v = new DataView(b.buffer, b.byteOffset, b.byteLength);
  const hi = v.getUint32(8), time = hi === 0 ? null : hi + v.getUint32(12) / 4294967296;
  const msgs = [];
  for (let at = 16; at < b.length;) { const n = v.getInt32(at); msgs.push(decode(b.subarray(at + 4, at + 4 + n))); at += 4 + n; }
  return { time, msgs };
}

const turn = () => new Promise((r) => setImmediate(r));   // one turn of the event loop: everything already waiting on a promise has run

const cores = [];
test.afterEach(() => { for (const c of cores.splice(0)) c.stop(); });   // a failed test's loops stop too, or node waits on them

async function session(loader, records = null, more = {}) {
  const runtime = await RUNTIME;
  let clock = 1000;
  const sent = [];
  const reader = createRecordReader();   // the records, read as the page reads them
  const record = records && ((b) => records.push(reader.read(decode(b))));
  const core = new LiveCore(runtime, { now: () => clock, send: (b) => sent.push({ at: clock, ...unbundle(b) }), loader, record, ...more });
  cores.push(core);
  return { core, sent, advance: (s) => { clock += s; }, now: () => clock };
}

const REREZZED = `notes = (scale :e1, :minor_pentatonic, num_octaves: 2).shuffle
live_loop :rerezzed do
  tick_reset
  t = 0.04
  sleep -t
  with_fx :bitcrusher do
    s = synth :dsaw, note: :e3, sustain: 8, note_slide: t, release: 0
    64.times do
      sleep 0.125
      control s, note: notes.tick
    end
  end
  sleep t
end
live_loop :industry do
  sample :loop_industrial, beat_stretch: 1
  sleep 1
end
live_loop :drive do
  sample :bd_haus, amp: 3
  sleep 0.5
end`;

const synths = (sent) => sent.flatMap((s) => s.msgs.filter((m) => m[0] === "/s_new").map((m) => ({ def: m[1], node: m[2], time: s.time })));

test("retime moves a bundle's timetag on, and leaves an immediate one", () => {
  const b = new Uint8Array(16); const v = new DataView(b.buffer);
  v.setUint32(8, 1000); v.setUint32(12, 2 ** 31);
  retime(b, 2.25);
  assert.equal(v.getUint32(8) + v.getUint32(12) / 2 ** 32, 1002.75);
  const now = new Uint8Array(16); new DataView(now.buffer).setUint32(12, 1);
  retime(now, 5);
  assert.deepEqual([...now.subarray(8, 16)], [0, 0, 0, 0, 0, 0, 0, 1]);
});

test("a run whose sounds wait on loads starts, all of it together, once they are in", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader();
  const { core, sent, advance, now } = await session(loader);
  const start = now();
  let started = false;
  const run = core.run(REREZZED).then(() => (started = true));
  await turn();
  // every loop's first sounds asked for what they need, and nothing has gone
  for (const want of ["sonic-pi-fx_bitcrusher", "sonic-pi-dsaw"]) assert.ok(loader.asked.has(want), want);
  assert.ok([...loader.asked].filter((k) => k.startsWith("b")).length >= 2, "both samples asked for");
  assert.equal(sent.filter((s) => s.time != null).length, 0, "nothing timed goes before the loads are in");
  assert.equal(started, false);
  advance(2);                   // the loads take two seconds
  loader.come();
  await run;
  const released = now();
  const s = synths(sent);
  const first = (def) => s.find((x) => x.def === def)?.time;
  // rerezzed's synth starts 0.04 earlier than the rest (its sleep -t), all of them a schedule-ahead after the release
  for (const def of ["sonic-pi-fx_bitcrusher", "sonic-pi-dsaw", "sonic-pi-stereo_player", "sonic-pi-mono_player"].filter((d) => first(d) != null)) {
    assert.ok(Math.abs(first(def) - (released + core.schedAhead)) < 0.05, `${def} at ${first(def) - released} after the release`);
  }
  assert.ok(first("sonic-pi-dsaw") != null && first("sonic-pi-fx_bitcrusher") != null);
  assert.ok(released - start >= 2);
  core.stop();
});

// The ids a message says exist already: a node it sets, moves or frees, and the group it puts a new node in.
const namedNodes = (m) => m[0] === "/n_set" ? [m[1]] : m[0] === "/n_order" ? m.slice(2) : m[0] === "/n_free" || m[0] === "/g_freeAll" ? m.slice(1)
  : m[0] === "/g_new" ? [m[3]] : m[0] === "/s_new" ? [m[4]] : [];
const madeNodes = (m) => m[0] === "/g_new" ? [m[1]] : m[0] === "/s_new" ? [m[2]] : [];

test("a run stopped while its first sounds wait on loads leaves nothing the engine was never sent", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader();
  const { core, sent, now } = await session(loader);
  // from a known state, whatever the tests before left in the shared runtime: the engine made again, so the next
  // run makes the studio and everything under it, and all of it is in `sent`
  core.engineLost();
  core.run("use_synth :zawa\nplay 60\n");
  await turn();
  assert.ok(loader.asked.has("sonic-pi-zawa"), "the run is waiting on its synthdef");
  assert.equal(sent.length, 0, "nothing has gone while it waits");
  core.stop();
  core.silence(0.25, now());
  loader.come();
  await core.run("use_synth :zawa\nplay 62\n");
  await turn();   // the queue sends what the loads released
  const made = new Set([0]);   // the root group is the engine's own
  const unknown = [];
  for (const s of sent) for (const m of s.msgs) {
    for (const id of namedNodes(m)) if (!made.has(id)) unknown.push(`${m[0]} ${id}`);
    for (const id of madeNodes(m)) made.add(id);
  }
  assert.deepEqual(unknown, [], "messages naming nodes the engine was never sent");
  const notes = sent.flatMap((s) => s.msgs.filter((m) => m[0] === "/s_new" && m[1] === "sonic-pi-zawa").map((m) => m[m.indexOf("note") + 1]));
  assert.deepEqual(notes, [62], "the stopped run's note never goes, and the second run's does");
  core.stop();
});

test("a run with everything loaded starts a schedule-ahead from now, without waiting", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  const { core, sent, now } = await session(loader);
  const t = now();
  await core.run("play 60");
  const s = synths(sent).find((x) => x.def === "sonic-pi-beep");
  assert.ok(s, "the beep went");
  assert.ok(Math.abs(s.time - (t + core.schedAhead)) < 1e-6);
  core.stop();
});

test("nothing overtakes a sound held back for a load: a control goes after its synth", { skip, timeout: 10000 }, async () => {
  // a synth already playing, then one whose synthdef is not in: the controls that follow it wait behind it
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  const { core, sent, advance } = await session(loader);
  await core.run("live_loop :keep do\n  play 60\n  sleep 1\nend");
  advance(0.2);
  await core.run("s = synth :dsaw, note: 50, sustain: 4\nsleep 0.01\ncontrol s, note: 52\nsleep 0.01\ncontrol s, note: 54");
  for (let i = 0; i < 5; i++) { advance(0.01); core.tick(); }
  const beforeLoad = sent.flatMap((s) => s.msgs).filter((m) => m[0] === "/n_set" || (m[0] === "/s_new" && m[1] === "sonic-pi-dsaw"));
  assert.deepEqual(beforeLoad, [], "the controls wait behind the synth they control");
  loader.come();
  await turn();
  const order = sent.flatMap((s) => s.msgs).filter((m) => m[0] === "/n_set" || (m[0] === "/s_new" && m[1] === "sonic-pi-dsaw")).map((m) => m[0]);
  assert.deepEqual(order.slice(0, 3), ["/s_new", "/n_set", "/n_set"]);
  core.stop();
});

// LiveCore sends a sound whose synthdef or sample failed to load, in queue order. scsynth then fails the /s_new
// ("SynthDef not found") and sends /supersonic/node/refused with the node's id. nodeEvent() passes that to the
// runtime, which ends the sound.
test("a synth whose synthdef failed to load is still sent, before the control queued behind it", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  const { core, sent, advance } = await session(loader);
  await core.run("live_loop :keep do\n  play 60\n  sleep 1\nend");
  advance(0.2);
  await core.run("s = synth :dsaw, note: 50, sustain: 4\nsleep 0.01\ncontrol s, note: 52");
  for (let i = 0; i < 5; i++) { advance(0.01); core.tick(); }
  const about = () => sent.flatMap((s) => s.msgs).filter((m) => m[0] === "/n_set" || (m[0] === "/s_new" && m[1] === "sonic-pi-dsaw")).map((m) => m[0]);
  assert.deepEqual(about(), [], "both wait for the load to finish");
  loader.come(false);
  await turn();
  assert.deepEqual(about(), ["/s_new", "/n_set"]);
  core.stop();
});

test("a run whose first synth's synthdef failed to load starts, and sends that synth", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  const { core, sent, advance } = await session(loader);
  const run = core.run("synth :dsaw, note: 50, release: 0.1\nplay 60");
  await turn();
  assert.equal(synths(sent).length, 0, "nothing is sent before the load has finished");
  advance(1);
  loader.come(false);
  await run;
  assert.deepEqual(synths(sent).map((x) => x.def).filter((def) => def === "sonic-pi-dsaw" || def === "sonic-pi-beep"), ["sonic-pi-dsaw", "sonic-pi-beep"]);
  core.stop();
});

// deps.send returns false when the engine's ring had no room for a bundle and the bundle was dropped (live-worker.js:
// OscChannel#send refused it with REASON_RING_FULL). LiveCore counts those. takeDropped() gives the page the count,
// a second of the engine's clock apart at most: the drops since the count it last gave, and the drops since the core
// was made. The page shows one error for each count (sonic_pi.js WorkerSession).
test("takeDropped() gives how many bundles send() returned false for, since its last count and since the start, a second apart at most", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  let room = true, refused = 0;
  const { core, advance } = await session(loader, null, { send: () => { if (!room) refused++; return room; } });
  const eighths = (n) => { for (let i = 0; i < n; i++) { advance(0.125); core.tick(); } };
  await core.run("live_loop :keep do\n  play 60\n  sleep 0.125\nend");
  eighths(4);
  assert.equal(core.takeDropped(), null, "every bundle so far was sent");

  room = false;
  eighths(4);
  const first = refused;
  assert.ok(first > 0, "send() has returned false for some bundles");
  assert.deepEqual(core.takeDropped(), [first, first]);

  eighths(4);
  assert.ok(refused > first, "and for more, half a second later");
  assert.equal(core.takeDropped(), null, "half a second after the last count: nothing is given");
  eighths(4);
  assert.deepEqual(core.takeDropped(), [refused - first, refused], "a second after it: the drops since, and the drops in all");

  room = true;
  eighths(16);
  assert.equal(core.takeDropped(), null, "no bundle dropped since the last count");
  core.stop();
});

test("a Run after the clock has moved on with nothing playing starts now, not held back by the move", { skip, timeout: 10000 }, async () => {
  // A phone, 2026-09-28: the audio away for six seconds, the engine rebuilt on the tap, and its clock six seconds on.
  // The rebuilt engine's first word (its controllers) is a cue, which ticks the idle core on the clock from before;
  // the Run after it took the move for time lost, and started six seconds late.
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  const { core, sent, advance, now } = await session(loader);
  await core.run("play 60");
  core.stop();
  core.cue("/gamepad/devices", []);
  advance(6);
  const t = now();
  await core.run("live_loop :a do\n  play 62\n  sleep 0.25\nend");
  const s = synths(sent).filter((x) => x.def === "sonic-pi-beep" && x.time > t);
  assert.ok(s.length, "the loop's beep went");
  assert.ok(Math.abs(s[0].time - (t + core.schedAhead)) < 1e-6, `the loop's first beep ${(s[0].time - t).toFixed(3)} s after the Run`);
  core.stop();
});

// ── Flashes: the lines the runtime lights as their sounds play, as native's __delayed_flash ──
// The runtime says which lines flash, as native's does: a sound's, a control's and a MIDI message's line; a with_fx's
// header and its end once, as it starts; a live_loop's header and its end each time round. Not a kill, a cue, a puts,
// a set or a sound that is off. The page lights what it is told (main.js onRecord), the editor and a card alike
// (#3587). A block's end comes from the compiler, patched to do as CRuby does (runtime/mruby-patches).

// a program run and played on for `seconds`, the clock ticked as the page ticks it, everything it needs loaded
async function played(code, seconds) {
  const records = [];
  const { core, advance } = await session(slowLoader({ has: () => true, add() {} }), records);
  await core.run(code);
  for (let t = 0; t < seconds; t += 0.05) { advance(0.05); core.tick(); }
  core.stop();
  const errors = records.filter((r) => r.kind === "error");
  assert.deepEqual(errors, [], "the program ran");
  return records;
}
const flashLines = (records) => records.filter((r) => r.kind === "flash").flatMap((r) => r.lines);
// each moment something flashed, and the lines that flashed then, in order
const flashesByTime = (records) => {
  const at = new Map();
  for (const r of records.filter((x) => x.kind === "flash")) at.set(r.time, [...(at.get(r.time) ?? []), ...r.lines].sort((a, b) => a - b));
  return [...at.values()];
};

// The runtime sends one flash record per thing that flashes: a sound, a with_fx starting, a live_loop going round.
// Its `line` is the line that thing's synth or fx record has, which alive-lines.js uses to find the nodes that keep
// it lit; `lines` is every line to light. A sound written over several lines runs on the line its call
// starts on, as in CRuby, and lights all of them; a block lights its header and its end.
test("each flash record has the line of its synth or fx record, and every line to light", { skip, timeout: 10000 }, async () => {
  const records = await played("with_fx :reverb do\n  play 60,\n    release: 0.2\nend\nlive_loop :a do\n  play 62\n  sleep 1\nend", 0.5);
  const flashes = records.filter((r) => r.kind === "flash").map((r) => `${r.by} ${r.line} ${r.lines}`).sort();
  assert.deepEqual(flashes, ["block 5 5,8", "fx 1 1,4", "sound 2 2,3", "sound 6 6"]);
  const made = records.filter((r) => r.kind === "synth" && !/scope/.test(r.synth)).map((r) => r.line).sort();
  assert.deepEqual(made, [1, 2, 6], "the synth and fx records are on the flash records' lines");
});

test("a sound flashes its line as it plays, a chord once", { skip, timeout: 10000 }, async () => {
  const records = await played("play 60\nsleep 0.5\nsample :bd_haus\nsleep 0.5\nsynth :dsaw, note: 50\nsleep 0.5\nplay chord(:e3, :minor)", 2);
  assert.deepEqual(flashLines(records), [1, 3, 5, 7]);
  // each at the moment its sound plays
  for (const f of records.filter((r) => r.kind === "flash")) {
    assert.ok(records.some((r) => r.kind === "synth" && r.line === f.line && r.time === f.time), `line ${f.line} flashes with its sound`);
  }
});

test("a live_loop flashes its header and its end each time round, with its sound", { skip, timeout: 10000 }, async () => {
  const records = await played("live_loop :a do\n  play 60\n  sleep 1\nend", 2.5);
  const rounds = flashesByTime(records);
  assert.ok(rounds.length >= 2, `${rounds.length} rounds`);
  for (const lines of rounds) assert.deepEqual(lines, [1, 2, 4]);   // the scope_out every loop plays through is the runtime's, not a line's
});

test("a sound written over several lines flashes every one of them", { skip, timeout: 10000 }, async () => {
  const records = await played("play 60,\n  release: 0.2,\n  amp: 0.5\nsleep 0.5\nsample :bd_haus, amp: [1,\n  2].tick   # and (a bracket in a comment\nsleep 0.5\nplay 62", 2);
  assert.deepEqual(flashLines(records), [1, 2, 3, 5, 6, 8]);
  const times = new Set(records.filter((r) => r.kind === "flash" && r.line <= 3).map((r) => r.time));
  assert.equal(times.size, 1, "the three lines of one sound light at one moment");
});

// The lines of a statement come from the compiler's parser (Native.statement_lines), not from a scan for brackets
// and commas.
test("a sound continued by a method call, an operator or a hash in braces flashes every line", { skip, timeout: 10000 }, async () => {
  const records = await played("play (ring 60, 62)\n  .tick\nsleep 0.25\nplay 60 +\n  2\nsleep 0.25\nplay 64, {\n  amp: 0.5,\n  release: 0.2\n}", 1.5);
  assert.deepEqual(flashLines(records), [1, 2, 4, 5, 7, 8, 9, 10]);
});

test("a bracket in a percent literal, a regex or a two-line string joins no lines to the sounds after it", { skip, timeout: 10000 }, async () => {
  const records = await played("x = %w[a (b]\ny = /[a(]/\nz = \"first\nsecond ( third\"\nplay 60\nsleep 0.25\nplay 62", 1);
  assert.deepEqual(flashLines(records), [5, 7]);
});

// ── Looks: the element a written list gives, and where it is written (runtime written.rb) ──
// The reader gives each written list its place and its elements' places, from the compiler's parser; a ring made
// from it keeps them; a read says the list's place and the element's. The page lights it there
// (src/look-spans.js). A list that was not written out says nothing.
// each look as [the list's line, the element's text]
const looks = (code, records) => records.filter((r) => r.kind === "look").map((r) => { const s = lookSpan(code, r); return [r.line, s ? code.slice(s.from, s.to) : null]; });
const looked = async (code, seconds) => looks(code, await played(code, seconds));

test("a written list read by tick, look or choose says which of its written elements it gave", { skip, timeout: 10000 }, async () => {
  const code = "kick = [1, 0, 0]\n3.times do\n  tick\n  sample :bd_haus, on: kick.look\n  play (ring 60, 62).tick(:n)\n  sleep 0.25\nend";
  const records = await played(code, 1.5);
  assert.deepEqual(looks(code, records), [[1, "1"], [5, "60"], [1, "0"], [5, "62"], [1, "0"], [5, "60"]]);
  const spans = records.filter((r) => r.kind === "look").map((r) => [r.col, r.from, r.to]);
  assert.deepEqual(spans.slice(0, 3), [[7, [1, 8], [1, 9]], [8, [5, 13], [5, 15]], [7, [1, 11], [1, 12]]], "the list's column, and the element from and to, in lines and columns");
  // each at the moment its thread is at
  const sounds = records.filter((r) => r.kind === "synth" && r.line === 5).map((r) => r.time);
  assert.deepEqual(records.filter((r) => r.kind === "look" && r.line === 5).map((r) => r.time), sounds);
  const chosen = "use_random_seed 3\n2.times do\n  use_synth [:pulse, :beep].choose\n  play 60, cutoff: ring(70, 90, 100).choose\n  sleep 0.25\nend";
  const got = await looked(chosen, 1);
  assert.deepEqual(got.map(([line]) => line), [3, 4, 3, 4]);
  for (const [line, el] of got) assert.ok((line === 3 ? [":pulse", ":beep"] : ["70", "90", "100"]).includes(el), el);
});

// play_pattern_timed (and play_pattern, which calls it) plays a list one note at a time, so each note lights in the
// written list as it plays, the same way tick lights an element. A written list of times lights its elements too. A
// list the code works out, such as a chord, has no written position and lights nothing.
test("play_pattern_timed lights each note of a written list as it plays it, and each time of a written list of times", { skip, timeout: 10000 }, async () => {
  const code = "play_pattern_timed [:e3, :g3, :b3], 0.25, release: 0.1";
  const records = await played(code, 1);
  assert.deepEqual(looks(code, records), [[1, ":e3"], [1, ":g3"], [1, ":b3"]]);
  const sounds = records.filter((r) => r.kind === "synth" && r.line === 1).map((r) => r.time);
  assert.deepEqual(records.filter((r) => r.kind === "look").map((r) => r.time), sounds, "each look at the time its note plays");
  assert.deepEqual(await looked("play_pattern_timed [60, 62, 64], [0.25, 0.5]", 1.5), [[1, "60"], [1, "0.25"], [1, "62"], [1, "0.5"], [1, "64"], [1, "0.25"]]);
  assert.deepEqual(await looked("play_pattern (ring 60, 62), release: 0.1", 2.5), [[1, "60"], [1, "62"]]);
  assert.deepEqual(await looked("play_pattern_timed chord(:e3, :minor), 0.25", 1), []);
});

test("a ring or knit written with spaces inside its bracket", { skip, timeout: 10000 }, async () => {
  assert.deepEqual(await looked("play ( ring 60, 62, 64).tick\nplay (  knit 61, 2, 64, 1 ).look", 0.5), [[1, "60"], [2, "61"]]);
});

test("a list written over several lines, with elements of every kind", { skip, timeout: 10000 }, async () => {
  const code = "notes = [chord(:e3, :minor),   # a comment, with a comma\n  \"a,b\", [60,\n 62], :é]\n4.times do\n  puts notes.tick\n  sleep 0.25\nend";
  assert.deepEqual(await looked(code, 1.5), [[1, "chord(:e3, :minor)"], [1, "\"a,b\""], [1, "[60,\n 62]"], [1, ":é"]]);
});

test("a knit says which written value each element is a turn of", { skip, timeout: 10000 }, async () => {
  const code = "steps = (knit 0.5, 2, 0.25, 0, 0.125, 3)\n6.times do\n  play 60\n  sleep steps.tick\nend";
  assert.deepEqual((await looked(code, 2)).map(([, el]) => el), ["0.5", "0.5", "0.125", "0.125", "0.125", "0.5"]);
  const each = "(knit 0.25, 2, 0.125, 1).each do |step|\n  play 60\n  sleep step\nend";
  const records = await played(each, 1);
  assert.deepEqual(looks(each, records).map(([, el]) => el), ["0.25", "0.25", "0.125"], "walked with each, element by element");
  assert.deepEqual(records.filter((r) => r.kind === "look").map((r) => r.t), [0, 0.25, 0.5], "each at the moment it is handed over");
});

test("a list keeps its place through a name and a function, wherever it is read", { skip, timeout: 10000 }, async () => {
  const code = "define :hit do |pattern|\n  pattern.tick\nend\nnotes = [60, 62,\n  64]\n2.times do\n  play hit(notes)\n  sleep 0.25\nend";
  assert.deepEqual(await looked(code, 1), [[4, "60"], [4, "62"]]);
});

test("a list that was not written out, or has changed since, says nothing", { skip, timeout: 10000 }, async () => {
  const code = [
    "play scale(:e3, :minor).tick",            // worked out
    "play [60, 62, 64].map { |n| n + 1 }.tick",   // new values
    "play (ring 60, 62).sort.tick",            // ordered by its values, not rearranged by place
    "play ((ring 60, 62) + 12).tick",          // new values
    "a = [60, 62]",
    "a << 64",                                 // changed since it was written
    "play a.tick",
    "b = [60, 62]",
    "b.reverse!",                              // reordered in place
    "play b.tick",
    "c = [60, 62].shuffle",
    "c << 64",                                 // a shuffled list, changed since
    "play c.tick",
    "more = [64, 65]",
    "play [60, *more].tick(:splat)",           // not an element apiece as it is written
    "play [60, 62].ring.tick(:own)",           // a ring of a written list, as it was: its place
  ].join("\n");
  assert.deepEqual(await looked(code, 0.5), [[16, "60"]]);
});

// A written string is a list of its characters: a ring of it, or of its chars, lights the character it gives where
// the string is written, through a name or a function as a written list does.
test("a written string read as a ring says which of its written characters it gave", { skip, timeout: 10000 }, async () => {
  const code = [
    "define :hit do |pattern|",
    "  pattern.ring.tick == \"x\"",
    "end",
    "4.times do",
    "  sample :bd_haus if hit \"x--x\"",
    "  play 60 if '-x'.chars.ring.look == \"-\"",
    "  sleep 0.25",
    "end",
  ].join("\n");
  assert.deepEqual(await looked(code, 1.5), [[5, "x"], [6, "-"], [5, "-"], [6, "x"], [5, "-"], [6, "-"], [5, "x"], [6, "x"]]);
  // a string written hard against the word before it
  assert.deepEqual(await looked("define :hit do |pattern|\n  pattern.ring.tick == \"x\"\nend\nplay 60 if hit\"x-\"\nplay 62 if\"-x\".ring.look", 0.5), [[4, "x"], [5, "-"]]);
});

test("a string that is not its characters as written, or has changed since, says nothing", { skip, timeout: 10000 }, async () => {
  const code = [
    "play 60 if \"x\\t-\".ring.tick(:a) == \"x\"",          // an escape: two characters written for one
    "play 60 if \"x#{1}-\".ring.tick(:b) == \"x\"",        // worked out
    "play 60 if (\"x-\" \"-x\").ring.tick(:c) == \"x\"",    // two strings written side by side, made into one
    "s = \"x-\"",
    "s << \"x\"",                                          // changed since it was written
    "play 60 if s.ring.tick(:d) == \"x\"",
    "play 60 if \"x-\".shuffle.ring.tick(:e) == \"x\"",     // a new string
    "play 60 if \"x-\".upcase.ring.tick(:f) == \"X\"",      // a new string
    "t = <<~TEXT",
    "  x-",
    "TEXT",
    "play 60 if t.ring.tick(:g) == \"x\"",                 // a heredoc's text
    "case \"x-\"",
    "in \"x-\" then play 62",                              // a pattern is left as it is written
    "end",
    "play 60 if \"é-\".ring.tick(:h) == \"-\"",             // the runtime's strings are bytes: three here, for two written
    "play 60 if \"x\".ring.tick(:i) == \"x\"",              // one character: nothing to step through
    "play 60 if \"x-\".ring.tick(:own) == \"x\"",           // a ring of a written string: its place
  ].join("\n");
  assert.deepEqual(await looked(code, 0.5), [[18, "x"]]);
});

// A ring or list made by only moving another's elements about (reverse, shuffle, stretch) keeps the place, and
// knows which written element each of its own is: the one that sounds lights, wherever it was moved to.
test("a rearranged list lights the written element each of its own came from", { skip, timeout: 10000 }, async () => {
  const at = async (list, n = 1) => { const code = `${n}.times do\n  play ${list}\n  sleep 0.125\nend`; return (await looked(code, 2)).map(([line, el]) => (line === 2 ? el : "elsewhere")).join(" "); };
  assert.equal(await at("(ring 60, 62, 64).reverse.tick", 3), "64 62 60");
  assert.equal(await at("(ring 60, 62, 64).rotate(1).tick", 3), "62 64 60");
  assert.equal(await at("(ring 60, 62).stretch(2).tick", 4), "60 60 62 62");
  assert.equal(await at("(ring 60, 62).mirror.tick", 4), "60 62 62 60");
  assert.equal(await at("(ring 60, 62, 64).reflect.tick", 5), "60 62 64 62 60");
  assert.equal(await at("(ring 60, 62).repeat(2).tick", 4), "60 62 60 62");
  assert.equal(await at("(ring 60, 62, 64).drop(1).tick", 2), "62 64");
  assert.equal(await at("(ring 60, 62, 64).take(5).tick", 5), "60 62 64 60 62");
  assert.equal(await at("(ring 60, 62, 64)[1..2].tick", 2), "62 64");
  assert.equal(await at("(ring 60, 62, 64).reverse.butlast.reverse.tick", 2), "62 64", "one after another");
  assert.equal(await at("(knit 60, 2, 64, 1).reverse.tick", 3), "64 60 60", "a knit's written values too");
  assert.equal(await at("[60, 62, 64].ring.reverse.tick", 1), "64");
});

test("a shuffled list lights the written element that sounds, and shuffles as it did before", { skip, timeout: 10000 }, async () => {
  const code = (how) => `use_random_seed 7\nnotes = [60, 62, 64, 65, 67]${how}\nputs notes.to_a.inspect\n5.times do\n  play notes.tick\n  sleep 0.125\nend`;
  for (const how of [".shuffle", ".ring.shuffle", ".shuffle.shuffle", ".ring.shuffle.pick(5)"]) {
    const records = await played(code(how), 1);
    const order = JSON.parse(JSON.parse(records.find((r) => r.kind === "output").text));
    assert.deepEqual(looks(code(how), records), order.map((n) => [2, String(n)]), how);
    if (how !== ".ring.shuffle.pick(5)") assert.deepEqual([...order].sort(), [60, 62, 64, 65, 67], how);
  }
  // the same order as a list that has no place: the lights change nothing that is heard
  const heard = async (c) => (await played(c, 1)).filter((r) => r.kind === "synth").map((r) => r.args.note);
  assert.deepEqual(await heard(code(".shuffle")), await heard("use_random_seed 7\nnotes = (60..67).to_a.values_at(0, 2, 4, 5, 7).shuffle\n5.times do\n  play notes.tick\n  sleep 0.125\nend"));
});

test("the wraps the reader adds change nothing a program can see", { skip, timeout: 10000 }, async () => {
  const records = await played("a = [3, [1, 2]]\nputs a.inspect, a.class, a[1].size\nb = %w[x y]\nputs b.join\nputs [1, 2].frozen?\nc = [1]\nc << 2\nputs c.inspect\nplay 60\nplay 62", 0.5);
  assert.deepEqual(records.filter((r) => r.kind === "output").map((r) => String(r.text ?? r.message ?? r.val)), ["\"[3, [1, 2]]\" Array 2", "\"xy\"", "false", "\"[1, 2]\""]);
  assert.deepEqual(records.filter((r) => r.kind === "synth").map((r) => r.line), [9, 10], "every line number stands");
});

test("a with_fx flashes its header and its end once, as it starts", { skip, timeout: 10000 }, async () => {
  const records = await played("with_fx :reverb do\n  play 60\n  sleep 1\n  play 62\nend", 2);
  assert.deepEqual(flashLines(records), [1, 5, 2, 4]);
});

test("a control and a MIDI message flash their lines; a kill, a cue, a puts, a set and a sound that is off do not", { skip, timeout: 10000 }, async () => {
  const records = await played([
    "s = synth :dsaw, note: 50, sustain: 4",
    "sleep 0.25",
    "control s, note: 52",
    "sleep 0.25",
    "kill s",
    "cue :x",
    "puts 1",
    "play 60, on: false",
    "midi_note_on 60",
    "set :y, 1",
  ].join("\n"), 1);
  assert.deepEqual(flashLines(records), [1, 3, 9]);
});

test("a midi note lights its line as it starts, not again at the off it sends itself; a midi_note_off the code sends does", { skip, timeout: 10000 }, async () => {
  const records = await played("midi 60, sustain: 0.1\nsleep 0.5\nmidi_note_off 62", 1);
  assert.deepEqual(flashLines(records), [1, 3]);
  const offs = records.filter((r) => r.kind === "midi" && r.path === "/note_off").map((r) => r.args[2]);
  assert.deepEqual(offs, [60, 62], "both offs still go out");
});

test("blocks inside each other light their own ends; a block on one line has no end of its own to light", { skip, timeout: 10000 }, async () => {
  const nested = await played("live_loop :a do\n  with_fx :reverb do\n    play 60\n    sleep 1\n  end\nend", 2.5);
  const rounds = flashesByTime(nested);
  assert.ok(rounds.length >= 2, `${rounds.length} rounds`);
  for (const lines of rounds) assert.deepEqual(lines, [1, 2, 3, 5, 6]);
  const oneLine = await played("live_loop :b do play 60; sleep 1 end", 1.5);
  assert.ok(flashLines(oneLine).length && flashLines(oneLine).every((n) => n === 1), String(flashLines(oneLine)));
});

// A key on the page's keyboard (site.js mountMidiKeys), or a MIDI controller's: the program hears it as a cue from
// outside, and what it does next takes time.
// Before the fix (lang.rb __sync_event) core.cue never returned here, and in a browser only the first note sounded.
test("a thread woken by a cue from outside sleeps and plays on", { skip, timeout: 10000 }, async () => {
  const { core, sent, advance, now } = await session(slowLoader({ has: () => true, add() {} }));
  await core.run('live_loop :keys do\n  sync "/midi:daw:1/note_on"\n  3.times do\n    play 72\n    sleep 0.25\n  end\nend');
  for (let s = 0; s < 1; s += 0.05) { advance(0.05); core.tick(); }
  const t = now();
  core.cue("/midi:daw:1/note_on", [60, 100]);
  for (let s = 0; s < 1.5; s += 0.05) { advance(0.05); core.tick(); }
  const beeps = synths(sent).filter((x) => x.def === "sonic-pi-beep" && x.time > t).map((x) => +(x.time - t).toFixed(3));
  core.stop();
  assert.equal(beeps.length, 3, `three notes after the cue, at ${beeps.join(", ")} s`);
  assert.ok(Math.abs(beeps[1] - beeps[0] - 0.25) < 1e-3 && Math.abs(beeps[2] - beeps[1] - 0.25) < 1e-3, `a quarter of a second apart: ${beeps.join(", ")}`);
});

// A cue from outside has no thread, so no tempo of its own: it carries the session's clock, as a cue from a thread at
// the default does, and sync_bpm on one puts the thread on that clock. Here the session is at 120 and the loop at 90
// of its own: after the note, a beat is half a second (at 90 it would be two thirds, at a fixed 60 a whole second).
test("sync_bpm on a cue from outside puts the thread on the session's tempo", { skip, timeout: 10000 }, async () => {
  const { core, sent, advance, now } = await session(slowLoader({ has: () => true, add() {} }));
  core.setLinkBpm(120);
  await core.run('use_bpm 90\nlive_loop :keys do\n  sync_bpm "/midi:daw:1/note_on"\n  3.times do\n    play 72\n    sleep 1\n  end\nend');
  for (let s = 0; s < 1; s += 0.05) { advance(0.05); core.tick(); }
  const t = now();
  core.cue("/midi:daw:1/note_on", [60, 100]);
  for (let s = 0; s < 3.5; s += 0.05) { advance(0.05); core.tick(); }
  const beeps = synths(sent).filter((x) => x.def === "sonic-pi-beep" && x.time > t).map((x) => +(x.time - t).toFixed(3)).slice(0, 3);
  core.stop();
  assert.equal(beeps.length, 3, `three notes after the cue, at ${beeps.join(", ")} s`);
  assert.ok(Math.abs(beeps[1] - beeps[0] - 0.5) < 1e-3 && Math.abs(beeps[2] - beeps[1] - 0.5) < 1e-3, `half a second apart: ${beeps.join(", ")}`);
});

// ── When a cue from outside happened: the moment the engine stamped it with, not the moment it is handled ──
// A cue comes with that moment (LiveCore#cue's `arrived`, on the engine's clock). It is held to three limits: not
// later than now, not so long ago that a sound it starts would already be late, and not before anything a thread has
// already done.
const KEYS = 'live_loop :keys do\n  sync "/midi:daw:1/note_on"\n  play 72\nend';
// The loop waiting on its first note, half a second in; and the beeps from then on, as times after that moment.
async function waitingForNotes(program = KEYS) {
  const s = await session(slowLoader({ has: () => true, add() {} }));
  await s.core.run(program);
  for (let k = 0; k < 10; k++) { s.advance(0.05); s.core.tick(); }
  const t = s.now(), from = s.sent.length;
  return { ...s, t, beeps: () => synths(s.sent.slice(from)).filter((x) => x.def === "sonic-pi-beep").map((x) => x.time - t - s.core.schedAhead) };
}
const near = (got, want, what) => {
  assert.equal(got.length, want.length, `${what}: ${got.map((x) => x.toFixed(6)).join(", ")}`);
  got.forEach((x, k) => assert.ok(Math.abs(x - want[k]) < 1e-5, `${what}: ${got.map((y) => y.toFixed(6)).join(", ")}, not ${want.join(", ")}`));
};
const NOTE = "/midi:daw:1/note_on";

// The process tree's tooltip and the timeline show it: asleep, a thread is at the beat it will wake on, whether it goes
// by the session's tempo or one of its own.
test("a thread asleep is at the beat it wakes on, in the process table", { skip, timeout: 10000 }, async () => {
  const { core, advance } = await session(slowLoader({ has: () => true, add() {} }));
  await core.run("in_thread do\n  sleep 1\n  sleep 3\nend\nin_thread do\n  use_bpm 120\n  sleep 1\n  sleep 3\nend");
  const asleep = () => { const t = [...core.processTable()], beats = []; for (let i = 0; i < t.length; i += 15) if (t[i + 4] === 1) beats.push(+t[i + 7].toFixed(6)); return beats; };
  assert.deepEqual(asleep(), [1, 1]);
  for (let k = 0; k < 24; k++) { advance(0.05); core.tick(); }
  assert.deepEqual(asleep(), [4, 4]);
});

test("a cue from outside happens when it arrived, however late it is handled", { skip, timeout: 10000 }, async () => {
  const { core, advance, now, t, beeps } = await waitingForNotes();
  advance(0.02);
  core.cue(NOTE, [60, 100], t + 0.004);
  core.cue(NOTE, [62, 100], t + 0.011);   // both handled at once, 7 ms apart when they were played
  assert.equal(now(), t + 0.02);
  near(beeps(), [0.004, 0.011], "the beeps");
});

test("every note of a chord is heard, all at its moment", { skip, timeout: 10000 }, async () => {
  const { core, advance, t, beeps } = await waitingForNotes();
  advance(0.01);
  for (const note of [60, 64, 67]) core.cue(NOTE, [note, 100], t + 0.003);
  near(beeps(), [0.003, 0.003, 0.003], "the chord");
});

test("a cue that says no moment happens now, and one that says a moment to come happens now", { skip, timeout: 10000 }, async () => {
  const { core, advance, t, beeps } = await waitingForNotes();
  advance(0.01);
  core.cue(NOTE, [60, 100]);
  advance(0.01);
  core.cue(NOTE, [60, 100], t + 5);
  near(beeps(), [0.01, 0.02], "the beeps");
});

test("a cue from long ago happens no longer ago than its sound can still be on time for", { skip, timeout: 10000 }, async () => {
  const { core, advance, t, beeps } = await waitingForNotes();
  advance(3);
  core.cue(NOTE, [60, 100], t + 1);
  near(beeps(), [3 - (core.schedAhead - 0.01)], "the beep, with 10 ms to reach the engine in");
});

// The loop :other wakes at t + 0.05. A note played 10 ms before that, and handled after it, happens just after it:
// before it would change what a get there has already been told.
test("a cue never happens before something a thread has already done", { skip, timeout: 10000 }, async () => {
  const { core, advance, t, beeps } = await waitingForNotes(`${KEYS}\nlive_loop :other do\n  sleep 0.05\nend`);
  advance(0.06); core.tick();
  core.cue(NOTE, [60, 100], t + 0.04);
  core.cue(NOTE, [62, 100], t + 0.04);
  near(beeps(), [0.05, 0.05], "the beeps");   // a microsecond after :other, and the second as the first
  assert.ok(beeps()[0] > 0.05 - 1e-9, "after :other, not before it");
});

test("a cue arrives as early as the threads run, with a time warp below 0", { skip, timeout: 10000 }, async () => {
  const { core, advance, t, beeps } = await waitingForNotes();
  core.setTimeWarp(-100);
  core.tick();
  advance(0.02);
  core.cue(NOTE, [60, 100], t + 0.004);
  near(beeps(), [0.004], "the beep, a tenth of a second later in the threads' time and as much earlier by the warp");
});

// ── What the page does at awkward moments ──
// Each beep's time after the session began, and its note, for a loop at 60 whose notes go up by one, half a second apart.
async function halves(what) {
  const s = await session(slowLoader({ has: () => true, add() {} }));
  const run = () => s.core.run("live_loop :a do\n  play 60 + tick\n  sleep 0.5\nend");
  await run();
  await what({ ...s, run, go: (secs) => { for (let k = 0; k < Math.round(secs / 0.05); k++) { s.advance(0.05); s.core.tick(); } } });
  return s.sent.flatMap((b) => b.msgs.filter((m) => m[1] === "sonic-pi-beep").map((m) => [m[m.indexOf("note") + 1], Math.round((b.time - 1000 - s.core.schedAhead) * 1e4) / 1e4 + 0]));
}

test("a Stop and a Run at the same moment: the loop starts again, once", { skip, timeout: 10000 }, async () => {
  const got = await halves(async ({ core, run, go }) => { go(1.2); core.stop(); await run(); go(1.1); });
  assert.deepEqual(got, [[60, 0], [61, 0.5], [62, 1], [60, 1.2], [61, 1.7], [62, 2.2]]);
});

test("tempos set one after another at the same moment: the last one holds", { skip, timeout: 10000 }, async () => {
  const got = await halves(async ({ core, go }) => { go(0.7); core.setLinkBpm(90); core.setLinkBpm(240); core.setLinkBpm(120); go(0.8); });
  assert.deepEqual(got, [[60, 0], [61, 0.5], [62, 0.85], [63, 1.1], [64, 1.35]]);
});

test("a tempo set at the moment of a beat changes the beats after it", { skip, timeout: 10000 }, async () => {
  const got = await halves(async ({ core, go }) => { go(1); core.setLinkBpm(120); go(0.6); });
  assert.deepEqual(got, [[60, 0], [61, 0.5], [62, 1], [63, 1.25], [64, 1.5]]);
});

// The notes already sent keep their times, and the new tempo is heard after them: 1.2 s in, 2 s on. Heard at once, it
// would put notes among those.
test("a tempo from the page, after set_sched_ahead_time! 2, is heard once the notes already sent have been", { skip, timeout: 10000 }, async () => {
  const s = await session(slowLoader({ has: () => true, add() {} }));
  await s.core.run("set_sched_ahead_time! 2\nsleep 1\nlive_loop :a do\n  play 60 + tick\n  sleep 0.5\nend");
  const go = (secs) => { for (let k = 0; k < Math.round(secs / 0.05); k++) { s.advance(0.05); s.core.tick(); } };
  go(1.2);
  s.core.setLinkBpm(120);
  go(2);
  const beeps = synths(s.sent).filter((x) => x.def === "sonic-pi-beep").map((x) => x.time - 1000);
  s.core.stop();
  const gaps = beeps.slice(1).map((t, i) => +(t - beeps[i]).toFixed(4));
  const first = gaps.findIndex((g) => g < 0.5);
  assert.ok(first > 0 && gaps.slice(first + 1).length > 2, `the new tempo is heard: ${gaps}`);
  assert.ok(gaps.every((g) => g >= 0.25) && gaps.slice(first + 1).every((g) => g === 0.25), `in order, at one tempo and then the other: ${gaps}`);
  assert.ok(beeps[first] <= 3.2 + 1e-6 && beeps[first + 1] > 3.2, `it changes 3.2 s in: ${beeps.map((t) => t.toFixed(3))}`);
});

// Each note's time after the session's first beat, in the order they are written.
async function heard(program) {
  const s = await session(slowLoader({ has: () => true, add() {} }));
  const first = 1000 + s.core.schedAhead;   // before the program changes it
  await s.core.run(program);
  for (let k = 0; k < 70; k++) { s.advance(0.05); s.core.tick(); }
  const all = s.sent.flatMap((b) => b.msgs.filter((m) => m[1] === "sonic-pi-beep").map((m) => [m[m.indexOf("note") + 1], b.time]));
  s.core.stop();
  return all.sort((a, b) => a[0] - b[0]).map(([, t]) => Math.round((t - first) * 1e4) / 1e4 + 0);
}

test("on Link a new schedule-ahead leaves the note after it on its beat", { skip, timeout: 10000 }, async () => {
  const notes = "play 60\nsleep 0.5\nplay 61\nsleep 0.5\nplay 62";
  assert.deepEqual(await heard(`use_bpm :link\nset_sched_ahead_time! 2\n${notes}`), [0, 0.5, 1], "a longer one for everyone");
  assert.deepEqual(await heard(`use_bpm :link\nuse_sched_ahead_time 2\n${notes}`), [0, 0.5, 1], "its own");
  assert.deepEqual(await heard(`use_bpm :link\nsleep 2\nset_sched_ahead_time! 0.1\n${notes}`), [2, 2.5, 3], "a shorter one");
  assert.deepEqual(await heard(`use_bpm 60\nset_sched_ahead_time! 2\n${notes}`), [1.95, 2.45, 2.95], "at a BPM of its own they all move together");
});

test("a clock that goes back, or a second tick at the same moment, plays nothing twice", { skip, timeout: 10000 }, async () => {
  const got = await halves(async ({ core, advance, go }) => { go(0.7); core.tick(); advance(-0.02); core.tick(); advance(0.02); go(0.5); });
  assert.deepEqual(got, [[60, 0], [61, 0.5], [62, 1]]);
});

test("an event's time on the computer's clock becomes the engine's by how long ago it was", () => {
  const time = 1_790_000_000.25 + 2208988800;   // NTP seconds, from 1900
  const wall = 1_790_000_000_262;   // 12 ms after the event, in ms from 1970
  assert.ok(Math.abs(happenedAt(time, 1000, wall) - 999.988) < 1e-5);
  assert.equal(happenedAt(null, 1000, wall), 1000, "no time of its own: now");
});

// The same fault without a cue from outside: the thread that cues counts its own beats (use_bpm), the thread that
// syncs is on the session's timeline. Native puts a synced thread on the timeline at the cue's time (core.rb sync,
// runtime.rb __change_spider_bpm_time_and_beat!); taking the cue's beat for its own, its next sleep lands where that
// beat is on the timeline — here two seconds late.
test("a thread on the session's timeline that syncs on another tempo's cue sleeps on from the cue's time", { skip, timeout: 10000 }, async () => {
  const { core, sent, advance, now } = await session(slowLoader({ has: () => true, add() {} }));
  const t = now();
  await core.run('in_thread do\n  use_bpm 120\n  sleep 4\n  cue :go\n  sleep 400\nend\nin_thread do\n  sync :go\n  2.times do\n    play 72\n    sleep 0.25\n  end\n  sleep 400\nend');
  for (let s = 0; s < 6; s += 0.05) { advance(0.05); core.tick(); }
  const beeps = synths(sent).filter((x) => x.def === "sonic-pi-beep").map((x) => +(x.time - t - core.schedAhead).toFixed(3));
  core.stop();
  assert.deepEqual(beeps, [2, 2.25], "a note at the cue (two seconds in: four beats at 120) and one a quarter of a second after it");
});

// ── The engine's reports about its nodes ─────────────────────────────────────────────────────────────────────────
// One OSC message: its address, the type tags of its integer arguments, and the integers.
function oscInts(address, ...ints) {
  const pad = (text) => { const n = (text.length + 4) & ~3; const b = new Uint8Array(n); for (let i = 0; i < text.length; i++) b[i] = text.charCodeAt(i); return b; };
  const head = pad(address), tags = pad("," + "i".repeat(ints.length));
  const out = new Uint8Array(head.length + tags.length + 4 * ints.length);
  out.set(head); out.set(tags, head.length);
  const v = new DataView(out.buffer);
  ints.forEach((x, i) => v.setInt32(head.length + tags.length + 4 * i, x));
  return out;
}

test("a node's report is read from the engine's OSC: the kind of report and the node's id", () => {
  // /n_go and the rest: the node's id, its group, the nodes before and after it, and whether it is a group
  assert.deepEqual(nodeReport(oscInts("/n_go", 10007, 10002, -1, -1, 0)), [0, 10007]);
  assert.deepEqual(nodeReport(oscInts("/n_end", 10007, 10002, -1, -1, 0)), [1, 10007]);
  assert.deepEqual(nodeReport(oscInts("/n_on", 12, 1, -1, -1, 0)), [2, 12]);
  assert.deepEqual(nodeReport(oscInts("/n_off", 12, 1, -1, -1, 0)), [3, 12]);
  assert.deepEqual(nodeReport(oscInts("/n_move", 70000, 10002, -1, 10008, 1, -1, -1)), [4, 70000], "a group's report has two more integers");
  assert.deepEqual(nodeReport(oscInts("/n_end", -24, 1, -1, -1, 0)), [1, -24], "an id the engine chose is negative");
  assert.equal(nodeReport(oscInts("/n_info", 10007, 10002, -1, -1, 0)), null, "an answer to /n_query is not a report");
  assert.equal(nodeReport(oscInts("/n_endless", 1)), null);
  assert.equal(nodeReport(oscInts("/done", 1)), null);
  assert.equal(nodeReport(oscInts("/n_end")), null, "no id");
  assert.equal(nodeReport(oscInts("/n_end", 10007).subarray(0, 14)), null, "cut short");
  assert.equal(nodeReport(new Uint8Array(0)), null);
});

test("a node's report passed to the runtime is recorded on the node, at the engine's time", { skip, timeout: 10000 }, async () => {
  const runtime = await RUNTIME;
  const holds = (what, ruby) => assert.equal(runtime.module.ccall("sp_eval", "string", ["string"], [ruby]), "", what);
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]));
  const { core, sent } = await session(loader);
  core.engineLost();
  await core.run("play 60, release: 0.2\n");
  await new Promise((r) => setImmediate(r));
  const beeps = sent.flatMap((b) => b.msgs.filter((m) => m[0] === "/s_new" && m[1] === "sonic-pi-beep"));
  assert.equal(beeps.length, 1, "the note went to the engine");
  const id = beeps[0][2];
  holds("the runtime looks for the node it made", `$n = SonicPi::Live.engine_node(${id}); raise "none" unless $n && $n.engine_state == :pending`);
  core.nodeEvent(...nodeReport(oscInts("/n_go", id, 10002, -1, -1, 0)), 1000.5);
  holds("started", `raise [$n.engine_state, $n.engine_started_at].inspect unless $n.engine_state == :running && $n.engine_started_at == 1000.5`);
  const before = sent.length;
  core.nodeEvent(...nodeReport(oscInts("/n_end", id, 10002, -1, -1, 0)), 1000.75);
  holds("ended", `raise [$n.engine_state, $n.engine_ended_at].inspect unless $n.engine_state == :destroyed && $n.engine_ended_at == 1000.75`);
  assert.equal(sent.length, before, "a report sends nothing to the engine");
  core.stop();
});

test("following the engine, the report of a sound's end frees its with_fx, with nothing else scheduled", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out", "sonic-pi-fx_reverb"]));
  const { core, sent, advance } = await session(loader, null, { engineReportsNodes: true });
  core.engineLost();
  await core.run("with_fx :reverb, kill_delay: 0.5 do\n  play 60, release: 0.1\nend\n");
  await new Promise((r) => setImmediate(r));
  const beeps = sent.flatMap((b) => b.msgs.filter((m) => m[0] === "/s_new" && m[1] === "sonic-pi-beep").map((m) => ({ id: m[2], time: b.time })));
  assert.equal(beeps.length, 1, "the note went to the engine");
  const frees = () => sent.flatMap((b) => b.msgs.filter((m) => m[0] === "/n_free").map(() => b.time));
  // three seconds on: long past the end the runtime would work out for the note itself (0.1 s), and nothing is scheduled
  advance(3);
  core.tick();
  assert.deepEqual(frees(), [], "nothing is freed before the engine reports the note's end");
  const ended = beeps[0].time + 2;
  core.nodeEvent(...nodeReport(oscInts("/n_end", beeps[0].id, 10002, -1, -1, 0)), ended);
  await new Promise((r) => setImmediate(r));   // the report's tick runs after the reports that arrived with it
  // the delay after the engine's end (0.25 s), the kill_delay and the schedule-ahead
  assert.deepEqual(frees().map((t) => +(t - ended).toFixed(6)), [+(0.25 + 0.5 + core.schedAhead).toFixed(6)], "the fx is freed at a time counted from the engine's end of the note");
  core.stop();
});

// /supersonic/node/refused <node id> <command> <reason>: an integer and two strings
function oscRefused(id, command, reason) {
  const pad = (text) => { const n = (text.length + 4) & ~3; const b = new Uint8Array(n); for (let i = 0; i < text.length; i++) b[i] = text.charCodeAt(i); return b; };
  const parts = [pad("/supersonic/node/refused"), pad(",iss"), new Uint8Array(4), pad(command), pad(reason)];
  new DataView(parts[2].buffer).setInt32(0, id);
  const out = new Uint8Array(parts.reduce((n, part) => n + part.length, 0));
  let at = 0;
  for (const part of parts) { out.set(part, at); at += part.length; }
  return out;
}

test("nodeReport() returns [5, the node's id] for /supersonic/node/refused", () => {
  assert.deepEqual(nodeReport(oscRefused(10042, "/s_new", "duplicate node ID")), [5, 10042]);
  assert.deepEqual(nodeReport(oscRefused(-3, "/g_new", "too many nodes")), [5, -3]);
  assert.equal(nodeReport(oscInts("/supersonic/node/refusedtoo", 1)), null);
  assert.equal(nodeReport(oscInts("/supersonic/synthdef/loaded", 1)), null);
  assert.equal(nodeReport(oscRefused(10042, "/s_new", "duplicate node ID").subarray(0, 30)), null, "cut short");
});

test("following the engine, nodeEvent() with a refusal frees the with_fx round the refused synth when nothing else is scheduled", { skip, timeout: 10000 }, async () => {
  const loader = slowLoader(new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out", "sonic-pi-fx_reverb"]));
  const { core, sent, advance } = await session(loader, null, { engineReportsNodes: true });
  core.engineLost();
  await core.run("with_fx :reverb, kill_delay: 0.5 do\n  play 60, release: 0.1\nend\n");
  await new Promise((r) => setImmediate(r));
  const beeps = sent.flatMap((b) => b.msgs.filter((m) => m[0] === "/s_new" && m[1] === "sonic-pi-beep").map((m) => ({ id: m[2], time: b.time })));
  assert.equal(beeps.length, 1, "the note went to the engine");
  const frees = () => sent.flatMap((b) => b.msgs.filter((m) => m[0] === "/n_free").map(() => b.time));
  advance(1);
  core.tick();
  assert.deepEqual(frees(), [], "no /n_free before nodeEvent() is called");
  const refused = beeps[0].time;
  core.nodeEvent(...nodeReport(oscRefused(beeps[0].id, "/s_new", "duplicate node ID")), refused);
  await new Promise((r) => setImmediate(r));
  assert.deepEqual(frees().map((t) => +(t - refused).toFixed(6)), [+(0.25 + 0.5 + core.schedAhead).toFixed(6)], "the /n_free is timed from the refusal's time");
  core.stop();
});

// ── a run waits for the engine's clock to settle ─────────────────────────────────────────────────────────────────
// The engine anchors its clock on one reading of the wall clock and moves it to the truth some 64 blocks later
// (Clockwork, clock.settled()). A sound scheduled before that move lands off by it: the first Run after the engine
// boots had notes 20 to 35 ms late in Chromium. So each run path waits on clockSettled(engine) before it starts.

test("clockSettled() resolves when the engine's clock.settled() does, and not before", async () => {
  let settle;
  const engine = { clock: { settled: () => new Promise((r) => { settle = r; }) } };
  let done = false;
  const waiting = clockSettled(engine).then(() => { done = true; });
  await new Promise((r) => setImmediate(r));
  assert.equal(done, false, "resolved before the engine said its clock had settled");
  settle({ moveUs: 27000, blocks: 64 });
  await waiting;
  assert.equal(done, true);
});

test("clockSettled() resolves at once for an engine with no clock to ask: a stand-in, or one that cannot say", async () => {
  await clockSettled(null);
  await clockSettled({});
  await clockSettled({ clock: {} });
});

test("clockSettled() resolves when the engine gives no answer, so the run still starts", async () => {
  await clockSettled({ clock: { settled: () => Promise.reject(new Error("Timeout waiting for /clockwork/clock/settled/wait.reply")) } });
});

// deck.error() (ui/deck.js) with error records from the real runtime. cardFooter runs `code` through wrapped(), as
// main.js play() does, and returns the text the deck passed to card.setError (null if it never called it).
async function cardFooter(code, seconds = 0, edit = null) {
  const records = [];
  const { core, advance } = await session(slowLoader({ has: () => true, add() {} }), records);
  let footer = null, text = code;
  const card = { key: "card", code: () => text, job: null, el: { querySelector: () => ({ textContent: footer ?? "" }) },
    setError(m) { footer = m; }, setBooting() {}, setPlaying() {}, clearOutput() {} };
  const deck = createDeck({ play: (c, { scopeSlot }) => core.run(wrapped(c, scopeSlot)), stopRun() {} });
  deck.add(card);
  const known = makeKnown({});
  const sendErrors = () => { for (const r of records.splice(0)) if (r.kind === "error") deck.error(r, (rec, at) => explainRecord(rec, at, known)); };
  const run = card.onRun();
  sendErrors();   // a syntax error record arrives before core.run resolves: deck.error keeps it until play() has the job
  await run;
  if (edit != null) text = edit;
  for (let t = 0; t < seconds; t += 0.05) { advance(0.05); core.tick(); sendErrors(); }
  core.stop();
  return footer;
}

test("card footer shows friendly.js text and line 2 for a missing comma in a ring on line 2", { skip, timeout: 10000 }, async () => {
  const footer = await cardFooter("use_bpm 60\nnotes = (ring :d4, :a4 :f4, :c5)\nplay notes.tick");
  assert.equal(footer, "Two values in a row need a comma between them: add a , before :f4. (line 2)");
});

test("card footer shows line 3 for a runtime error on the card's line 3", { skip, timeout: 10000 }, async () => {
  assert.equal(await cardFooter("use_bpm 60\nsleep 0.1\nplay :zz", 0.5), ":zz isn't a note Sonic Pi knows. (line 3)");
});

test("card footer uses the code the run was given, not the card's code after an edit", { skip, timeout: 10000 }, async () => {
  assert.equal(await cardFooter("sleep 0.1\nplay :zz", 0.5, "play 60"), ":zz isn't a note Sonic Pi knows. (line 2)", "line 2 is in the code that ran, not in the edited one-line card");
});

test("card footer adds no (line N) when the headline already has a line number", { skip, timeout: 10000 }, async () => {
  assert.equal(await cardFooter("live_loop :a do\n  play 60\n  sleep 1"), "live_loop :a on line 1 has no end to finish it.");
});

test("card footer stays empty when the run has no error", { skip, timeout: 10000 }, async () => {
  assert.equal(await cardFooter("play 60\nsleep 0.1\nplay 62", 0.5), null);
});

// ── A program too long to be a String ──
// mruby refuses a String of 1,048,576 bytes or more (MRB_STR_LENGTH_MAX in its string.c) with ArgumentError. A Run
// of a program that long must report that error for the run, and the module must not trap. Emscripten's ccall
// copies a "string" argument to the module's stack, which is 4 MB (scripts/build-runtime.sh): LiveCore.run must not
// put a program there, or one over 4 MB is written past the stack's end.
const paddedTo = (bytes, tail = "\nplay 60\n") => "#" + "x".repeat(bytes - 1 - tail.length) + tail;

for (const bytes of [1048576, 5000000]) {
  test(`a Run of a ${bytes}-byte program gets ArgumentError as the run's error, and the next Run plays`, { skip, timeout: 10000 }, async () => {
    const records = [];
    const { core, sent, advance } = await session(slowLoader({ has: () => true, add() {} }), records);
    const job = await core.run(paddedTo(bytes));
    advance(0.05); core.tick();
    const errors = records.filter((r) => r.kind === "error");
    assert.deepEqual(errors.map((e) => [e.job, e.class, e.message]), [[job, "ArgumentError", `string too long (len=${bytes} max=1048576)`]]);
    assert.deepEqual(synths(sent).filter((s) => s.def === "sonic-pi-beep"), [], "the refused program plays nothing");
    records.length = 0;
    await core.run("play 72");
    advance(0.05); core.tick();
    assert.deepEqual(records.filter((r) => r.kind === "error"), [], "the next program has no error");
    assert.equal(synths(sent).filter((s) => s.def === "sonic-pi-beep").length, 1, "the next program's note is sent");
    core.stop();
  });
}

test("sp_trace of a 1048576-byte program gives a trace with ArgumentError as its only content, and the next trace has its note", { skip, timeout: 10000 }, async () => {
  const { module: m } = await RUNTIME;
  const trace = (code) => JSON.parse(withHeapText(m, code, (text) => m.ccall("sp_trace", "string", ["number", "string"], [text, "buffer"])));
  assert.deepEqual(trace(paddedTo(1048576)), { events: [], errors: [{ class: "ArgumentError", message: "string too long (len=1048576 max=1048576)", line: -1, thread: "0", name: "" }], output: [], log: [] });
  assert.deepEqual(trace("play 60").events.map((e) => e.args.note), [60]);
});

// ── out: on a live loop ──────────────────────────────────────────────────────────────────────────────────────────
// A live loop's out: sends its sound to one of the host's stereo outputs, named by the left of its two channels as a
// DAW lists a plugin's (1/2, 3/4, 5/6): out: 1 is the main pair, out: 3 the engine's channels 3 and 4. Each output in use has the whole of the studio's
// mixer to itself (the limiter, the filters, Volume and Drive), and each run its own 0.3 into it, which a Stop fades:
// a loop moved from one output to another sounds the same on it. Where the host has no such output (a browser's
// two channels) the loop plays on the main pair, and the log says so once.
const news = (sent, def) => sent.flatMap((b) => b.msgs.filter((m) => m[0] === "/s_new" && m[1] === def).map((m) => {
  const args = {};
  for (let i = 5; i + 1 < m.length; i += 2) args[m[i]] = m[i + 1];
  return { node: m[2], args };
}));
const OUT_DEFS = new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]);
// where a loop's notes end up: they play into its scope fx, and that plays on
const leaves = (sent) => {
  const scope = news(sent, "sonic-pi-fx_scope_out")[0];
  assert.ok(news(sent, "sonic-pi-beep").every((b) => b.args.out_bus === scope.args.in_bus), "the loop's notes play into its scope");
  return scope.args.out_bus;
};
const OUT_LOOP = "live_loop :a, out: 3 do\n  play 60, release: 0.2\n  sleep 1\nend\n";

test("a live loop's out: plays through that output's own mixer, at a run's 0.3", { skip, timeout: 10000 }, async () => {
  const { core, sent } = await session(slowLoader(OUT_DEFS));
  core.setOutputs(4);
  await core.run(OUT_LOOP);
  const mixers = news(sent, "sonic-pi-mixer");
  assert.deepEqual(mixers.map((m) => m.args.out_bus ?? 0).sort(), [0, 2], "the main pair's mixer, and one playing out of channels 3 and 4");
  const second = mixers.find((m) => m.args.out_bus === 2);
  assert.ok(second.args.in_bus >= 66 && second.args.in_bus !== mixers.find((m) => m !== second).args.in_bus, "on a bus of its own");
  const into = news(sent, "sonic-pi-basic_mixer").find((m) => m.args.out_bus === second.args.in_bus);
  assert.ok(into, "the run has a mixer of its own into it");
  assert.ok(Math.abs(into.args.amp - 0.3) < 1e-6, "at the 0.3 a run has into the main pair");
  assert.equal(leaves(sent), into.args.in_bus, "and the loop's sound plays into that");
  core.stop();
});

test("out: 1 is the main pair: nothing is made for it", { skip, timeout: 10000 }, async () => {
  const { core, sent } = await session(slowLoader(OUT_DEFS));
  core.setOutputs(4);
  await core.run(OUT_LOOP.replace("out: 3", "out: 1"));
  assert.equal(news(sent, "sonic-pi-mixer").length, 1);
  const runs = news(sent, "sonic-pi-basic_mixer");
  assert.equal(runs.length, 1);
  assert.equal(leaves(sent), runs[0].args.in_bus);
  core.stop();
});

test("an out: the host does not have plays on the main pair, and the log says so once", { skip, timeout: 10000 }, async () => {
  const records = [];
  const { core, sent, advance } = await session(slowLoader(OUT_DEFS), records);   // two channels, as a browser has
  await core.run(OUT_LOOP);
  for (let t = 0; t < 2.5; t += 0.05) { advance(0.05); core.tick(); }
  assert.equal(news(sent, "sonic-pi-mixer").length, 1, "no mixer for an output that is not there");
  const runs = news(sent, "sonic-pi-basic_mixer");
  assert.equal(runs.length, 1);
  assert.ok(news(sent, "sonic-pi-beep").length >= 2, "the loop went round");
  assert.equal(leaves(sent), runs[0].args.in_bus, "on the main pair");
  assert.deepEqual(records.filter((r) => r.kind === "error"), []);
  const said = records.filter((r) => /out: 3/.test(JSON.stringify(r)));
  assert.equal(said.length, 1, `one line in the log for it, not one each time round: ${JSON.stringify(said)}`);
  core.stop();
});

test("a Stop fades a run's sound on every output, and Volume reaches every output's mixer", { skip, timeout: 10000 }, async () => {
  const { core, sent } = await session(slowLoader(OUT_DEFS));
  core.setOutputs(4);
  await core.run(`${OUT_LOOP}play 72, release: 0.2\n`);
  const runs = news(sent, "sonic-pi-basic_mixer").map((m) => m.node);
  assert.equal(runs.length, 2, "the run's mixer into each output");
  const mixers = news(sent, "sonic-pi-mixer").map((m) => m.node);
  const sets = (from) => sent.slice(from).flatMap((b) => b.msgs.filter((m) => m[0] === "/n_set"));
  let mark = sent.length;
  core.setVolume(0.5);
  const turned = sets(mark).filter((m) => m[m.indexOf("amp") + 1] === 0.5).map((m) => m[1]);
  assert.ok(turned.includes(1000) || mixers.every((n) => turned.includes(n)), `Volume set on every output's mixer: ${JSON.stringify(sets(mark))}`);
  mark = sent.length;
  core.stop();
  core.silence(1, 1000);   // as the host does once it has emptied the engine's schedule
  const faded = sets(mark).filter((m) => m[m.indexOf("amp") + 1] === 0).map((m) => m[1]);
  assert.deepEqual(runs.filter((n) => !faded.includes(n)), [], "each of the run's mixers is turned down");
});

test("a loop redefined with another out: crosses over to that output", { skip, timeout: 10000 }, async () => {
  const { core, sent } = await session(slowLoader(OUT_DEFS));
  core.setOutputs(4);
  await core.run(OUT_LOOP.replace(", out: 3", ""));
  assert.equal(news(sent, "sonic-pi-mixer").length, 1, "on the main pair to begin with");
  const mark = sent.length;
  await core.run(OUT_LOOP);
  const after = sent.slice(mark);
  const second = news(after, "sonic-pi-mixer")[0];
  assert.equal(second?.args.out_bus, 2, "the second output's mixer is made as the loop moves to it");
  const into = news(after, "sonic-pi-basic_mixer").find((m) => m.args.out_bus === second.args.in_bus);
  assert.ok(into, "with the run's mixer into it");
  const scopes = news(after, "sonic-pi-fx_scope_out");
  assert.equal(scopes.length, 1, "the loop's scope is made again on the new output");
  assert.equal(scopes[0].args.out_bus, into.args.in_bus);
  assert.equal(scopes[0].args.in_bus, news(sent, "sonic-pi-fx_scope_out")[0].args.in_bus, "reading the bus the loop's notes still play into");
  core.stop();
});

test("a loop with an out: leaves by it from inside a with_fx, and a loop without one plays into the fx", { skip, timeout: 10000 }, async () => {
  const { core, sent } = await session(slowLoader(new Set([...OUT_DEFS, "sonic-pi-fx_reverb"])));
  core.setOutputs(4);
  await core.run(`with_fx :reverb do\n${OUT_LOOP}live_loop :b do\n  play 72, release: 0.2\n  sleep 1\nend\nend\n`);
  const reverb = news(sent, "sonic-pi-fx_reverb")[0];
  const second = news(sent, "sonic-pi-mixer").find((m) => m.args.out_bus === 2);
  const into = news(sent, "sonic-pi-basic_mixer").find((m) => m.args.out_bus === second.args.in_bus);
  const outs = news(sent, "sonic-pi-fx_scope_out").map((m) => m.args.out_bus).sort((a, b) => a - b);
  assert.deepEqual(outs, [reverb.args.in_bus, into.args.in_bus].sort((a, b) => a - b), "one loop's scope into the reverb, the other's into the second output");
  core.stop();
});

test("what set_mixer_control! sets reaches every output's mixer, one made later too", { skip, timeout: 10000 }, async () => {
  const { core, sent } = await session(slowLoader(OUT_DEFS));
  core.setOutputs(6);
  await core.run(`set_mixer_control! limiter_bypass: 1\n${OUT_LOOP}`);
  const second = news(sent, "sonic-pi-mixer").find((m) => m.args.out_bus === 2);
  assert.equal(second.args.limiter_bypass, 1, "a mixer made after it has it");
  const mark = sent.length;
  await core.run("set_mixer_control! limiter_bypass: 0\n");
  const sets = sent.slice(mark).flatMap((b) => b.msgs.filter((m) => m[0] === "/n_set" && m.includes("limiter_bypass"))).map((m) => m[1]);
  assert.deepEqual(sets.sort(), [1002, second.node].sort(), "and a later change reaches both");
  core.stop();
});

test("an out: that is the right channel of a pair is an error naming the pairs either side", { skip, timeout: 10000 }, async () => {
  const records = [];
  const { core, sent } = await session(slowLoader(OUT_DEFS), records);
  core.setOutputs(6);
  await core.run(OUT_LOOP.replace("out: 3", "out: 4"));
  const errors = records.filter((r) => r.kind === "error");
  assert.equal(errors.length, 1);
  assert.match(JSON.stringify(errors[0]), /out: opt is the left channel of a pair of outputs \(1, 3, 5, \.\.\.\), got 4\. Did you mean 3 or 5\?/);
  assert.equal(news(sent, "sonic-pi-beep").length, 0, "and the loop does not start");
  core.stop();
});

test("an out: that is no whole number from 1 is an error naming it", { skip, timeout: 10000 }, async () => {
  const records = [];
  const { core } = await session(slowLoader(OUT_DEFS), records);
  await core.run(OUT_LOOP.replace("out: 3", "out: 0"));
  const errors = records.filter((r) => r.kind === "error");
  assert.equal(errors.length, 1);
  assert.match(JSON.stringify(errors[0]), /out: opt must be a whole number from 1, got 0/);
  core.stop();
});
