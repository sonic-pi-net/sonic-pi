// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
/**
 * The mruby runtime (the language, as wasm): loading it with its random
 * tables and the built-in samples' facts, and what a program will need from
 * the engine before it runs. Nothing here touches SuperSonic or the page, so
 * a worker loads it as the page does (live-worker.js).
 */
import "./osc.js";   // used by sonic_pi.js and live-core.js: here so that it comes with the page, and a runtime loaded again never waits on it (sonic_pi.js)

// SuperSonic is engine/ beside this page: the client module the page
// imports, and version.json, which says where the rest is — the local build
// of the vendored source (the dev server maps it there, a build copies it),
// or its released packages on the CDN, which supersonic.js then re-exports
// and version.json names as base, core, synthdefs and samples
// (scripts/lib/runtime-assets.mjs). SUPERSONIC_VERSION says which once
// supersonicInfo() has read it. Not supersonic/: on sonic-pi.net that is
// SuperSonic's own (its demo), on the same host as this page, and a deploy
// of the demo took the page's files with it.
export const SUPERSONIC_BASE = new URL("./engine/", import.meta.url).href;
export let SUPERSONIC_VERSION = "…";
let info = null;
/** version.json, read once: { source, version, commit?, built?, base?, core?, synthdefs?, samples? }. Unreadable, it
 *  fails, saying where it was looked for, and is asked for again the next time: without it SuperSonic would be looked
 *  for in the wrong place, and what failed then is a worklet's MIME type, far from the cause. */
export function supersonicInfo() {
  const url = `${SUPERSONIC_BASE}version.json`;
  const failed = (why) => new Error(`the engine's details (${url}) did not load: ${why}. Is the build's engine/ folder on the server?`);
  return (info ??= fetch(url).catch((e) => { throw failed(e.message); }).then(async (r) => {
    if (!r.ok) throw failed(`${r.status} ${r.statusText}`.trim());
    const text = await r.text();
    try { return JSON.parse(text); } catch { throw failed(`the server sent ${r.redirected ? `${r.url} (${r.headers.get("content-type") ?? "?"})` : r.headers.get("content-type") ?? "something else"} in its place`); }
  }).then((v) => {
    SUPERSONIC_VERSION = `${v.version ?? "?"}${v.commit ? ` @ ${v.commit}` : ""} (${v.source === "cdn" ? "CDN" : "local build"})`;
    return v;
  }, (e) => {
    info = null;
    SUPERSONIC_VERSION = "?";
    throw e;
  }));
}
export const supersonicVersion = () => supersonicInfo().then(() => SUPERSONIC_VERSION);

// Where Sonic Pi's compiled synthdefs (etc/synthdefs/compiled) load from. When version.json lists the ones the build
// found byte-for-byte on the CDN, those load from the CDN and the rest (ownSynthdefs) from beside the app. Without
// that list, as in the plugin, they all load from beside the app (scripts/lib/runtime-assets.mjs copySynthdefs).
// Used by sonic_pi.js bootEngine and by synthdefUrl.
export const OWN_SYNTHDEFS = new URL("./synthdefs/", import.meta.url).href;
export const synthdefsOnCdn = (v) => !!v.synthdefs && Array.isArray(v.ownSynthdefs);
/** The URL of a built-in synthdef such as sonic-pi-beep: the same file the engine loads. */
export async function synthdefUrl(name) {
  const v = inPlugin ? {} : await supersonicInfo();
  return `${synthdefsOnCdn(v) && !v.ownSynthdefs.includes(name) ? v.synthdefs : OWN_SYNTHDEFS}${name}.scsyndef`;
}

/** A runtime worker's first word: its ready (or failed) message, or its error, as { type, … }. Listened for from the
 *  moment this is called, so it must be called as the worker is made (main.js startWorker, loadLiveRuntime). */
export function workerSettled(worker) {
  return new Promise((resolve) => {
    const said = ({ data }) => { if (data?.type === "ready" || data?.type === "failed") { stop(); resolve(data); } };
    const broke = (e) => { stop(); resolve({ type: "failed", error: e.message || "the runtime's worker did not start" }); };
    const stop = () => { worker.removeEventListener("message", said); worker.removeEventListener("error", broke); };
    worker.addEventListener("message", said);
    worker.addEventListener("error", broke);
  });
}
/**
 * Whether this page is Sonic Pi inside a plugin: the plugin's bridge (sonic-pi-plugin's bridge.js) is there before the
 * page runs. The plugin's own runtime and engine play then, rendered by the host it is in, and the page has no audio
 * of its own: it shows, and asks the plugin (sonic_pi.js PluginSession).
 */
export const inPlugin = typeof globalThis.__sonicPiPlugin === "object" && globalThis.__sonicPiPlugin !== null;

/** Seconds a Stop fades over (Scheduler#silence), as in the desktop app. A host's Stop fades its armed buffers over the same time. */
export const STOP_FADE = 1;

// The engine's wasm (SuperSonic's scsynth, 1.6 MB): fetched by the page as soon as sound is wanted, beside the runtime,
// and handed to the engine as its bytes (bootEngine's wasmBytes) rather than asked for once SuperSonic's own code has
// arrived and started. Where SuperSonic would look for it itself: the core package's wasm/ (the CDN), else the dist's
// (a local build). Null if it could not be fetched: the engine then fetches its own.
let engineWasmBytes = null;
export const engineWasm = () => (engineWasmBytes ??= inPlugin ? Promise.resolve(null) : supersonicInfo()
  .then((v) => fetch(`${v.core ? `${v.core}wasm/` : `${v.base ?? SUPERSONIC_BASE}wasm/`}clockwork-scsynth.wasm`))
  .then((r) => (r.ok ? r.arrayBuffer() : null))
  .catch(() => null));
export const SAMPLES_DIR = "/samples";
export const TABLES = { white: "rand-stream.wav", pink: "rand-stream-pink.wav", light_pink: "rand-stream-light-pink.wav",
                 dark_pink: "rand-stream-dark-pink.wav", perlin: "rand-stream-perlin.wav" };
const PLAYERS = ["basic_stereo_player", "basic_mono_player", "stereo_player", "mono_player"];

/**
 * The process table's row: what the runtime keeps about each thread.
 * kind: 0 run, 1 a run's main thread, 2 live_loop, 3 named thread, 4 thread.
 * state: 0 running, 1 sleeping, 2 waiting on sync, 3 done, 4 error, 5 stopped.
 * wake, active and ended are on the engine's clock (-1 for none).
 * Beside the threads: kind 6 a with_fx block (state 0 running, 1 its block
 * ended and waiting on its threads and sounds, 3 freed; events the threads it
 * waits on), 7 a synth, 8 a sample (0 sounding, 3 ended). Each hangs from the
 * block or thread it was made in; node is its synth's, for its name.
 */
export const PROCESS_FIELDS = ["uid", "parent", "job", "kind", "state", "line", "wake", "beat", "bpm", "active", "events", "redefs", "ended", "node", "group"];   // group: the run's (Scheduler#stop_group)

/**
 * The runs with something of theirs live, from the process table: a thread running, sleeping or waiting, an fx
 * block not yet freed, a sound sounding. Whose a row is is read up the tree, from the row to the run it hangs
 * under, not from its job column, which is the run it was born in: a live loop a later run redefined hangs
 * under that run (Scheduler#move_loop), and that is the run it keeps live, and the run whose stop takes it
 * (Scheduler#stop_run). A row whose parent is not in the table is nobody's.
 * @returns the runs' job ids, in order
 */
export function liveRuns(table) {
  const width = PROCESS_FIELDS.length, rows = new Map();
  for (let i = 0; i + width <= table.length; i += width) rows.set(table[i], i);
  const live = new Set();
  for (let i = 0; i + width <= table.length; i += width) {
    const kind = table[i + 3], state = table[i + 4];
    if (!((kind >= 1 && kind <= 5 && state <= 2) || (kind === 6 && state < 3) || ((kind === 7 || kind === 8) && state === 0))) continue;
    let at = i;
    for (let steps = 0; at != null && table[at + 3] !== 0 && steps < 64; steps++) at = rows.get(table[at + 1]);
    if (at != null && table[at + 3] === 0) live.add(table[at + 2]);
  }
  return [...live].sort((a, b) => a - b);
}

/**
 * Calls fn(ptr) with `text` as UTF-8 in a block of the runtime module's heap, a NUL after it, and frees the block
 * when fn returns. A program's text goes to the module this way. ccall copies a "string" argument to the module's
 * stack, which is 4 MB (scripts/build-runtime.sh): a longer text is written past the stack's end and the module
 * traps. The heap grows instead.
 */
export function withHeapText(m, text, fn) {
  const bytes = new TextEncoder().encode(text);
  const ptr = m._malloc(bytes.length + 1);
  if (!ptr) throw new Error(`the runtime has no memory for a text of ${bytes.length} bytes`);
  try {
    m.HEAPU8.set(bytes, ptr);
    m.HEAPU8[ptr + bytes.length] = 0;
    return fn(ptr);
  } finally {
    m._free(ptr);
  }
}

/**
 * The mruby runtime: its wasm, the random tables and the built-in samples' facts.
 *
 * The tables are 840 kB each and there are five of them, which is most of what a first visit weighs. `sources`
 * says which to install now: all of them by default, for a harness that runs anything; the live runtime asks for
 * none and installs :white when the engine boots, then whichever else a program names before it runs
 * (installTable, programNeeds). Nobody waits on a table they never draw from.
 */
export async function loadRuntime(base = "./", { sources = Object.keys(TABLES) } = {}) {
  const root = new URL(base, location.href);
  // the glue, its wasm and the samples' facts all asked for at once: over a slow link each is a round trip, and one
  // after another they add up to seconds (the glue would only ask for its wasm once it had itself arrived)
  const wasm = fetch(new URL("runtime/sp_runtime.wasm", root)).then((r) => (r.ok ? r.arrayBuffer() : null)).catch(() => null);
  const samplesFacts = fetch(new URL("samples.json", root)).then((r) => r.json());
  samplesFacts.catch(() => {});   // awaited below: a failure is reported there
  const [{ default: load }, wasmBinary] = await Promise.all([import(new URL("runtime/sp_runtime.mjs", root).href), wasm]);
  const m = await load(wasmBinary ? { wasmBinary } : {});   // no bytes (the fetch failed): the glue fetches its own
  if (m._sp_init() !== 0) throw new Error("the runtime did not boot");
  const installed = new Map();          // source -> the promise that put it there, so it is fetched once
  const installTable = (source) => {
    const file = TABLES[source];
    if (!file) throw new Error(`no such random source: ${source}`);
    if (!installed.has(source)) installed.set(source, (async () => {
      const bytes = new Uint8Array(await (await fetch(new URL(`buffers/${file}`, root))).arrayBuffer());
      const ptr = m._malloc(bytes.length);
      m.HEAPU8.set(bytes, ptr);
      const ok = m.ccall("sp_install_table", "number", ["string", "number", "number"], [source, ptr, bytes.length]) === 0;
      m._free(ptr);
      if (!ok) throw new Error(`random table ${source}`);
    })());
    return installed.get(source);
  };
  await Promise.all(sources.map(installTable));
  m.ccall("sp_set_samples_dir", "number", ["string"], [SAMPLES_DIR]);
  const samples = await samplesFacts;
  for (const s of samples) {
    m.ccall("sp_install_sample", "number", ["string", "number", "number", "number", "number", "number"], [`${SAMPLES_DIR}/${s.file}`, s.frames, s.chans, s.rate, 0, 0]);
  }
  return {
    module: m,
    version: m.ccall("sp_version", "string", [], []),
    samples: samples.map((s) => s.file),
    /** A random table, fetched and installed once. The live runtime calls this as it needs them. */
    installTable,
    /** A loaded synthdef's metadata (the .json beside its .scsyndef), installed so the synth plays and is checked as a
     *  built-in is; with none, what its .scsyndef says of its controls, for the GUI's dials alone. Fetched before each
     *  run that loads it (the browser's cache keeps that cheap), so an edited file is seen on the next Run.
     *  → { url, name, meta?, derived?, error?, text? } */
    async installSynthMeta(url) {
      const name = synthdefFileName(url);
      let text = null;
      try { const r = await fetch(sidecarOf(url), { cache: "no-cache" }); if (r.ok) text = await r.text(); } catch {}
      if (text == null) {
        try { return { url, name, derived: parseSynthdefControls(new Uint8Array(await (await fetch(url)).arrayBuffer())) }; }
        catch { return { url, name }; }
      }
      let meta;
      try { meta = JSON.parse(text); } catch (e) { return { url, name, error: `${sidecarName(url)} is not JSON: ${e.message}` }; }
      if (meta?.name !== name) return { url, name, error: `${sidecarName(url)} names its synth ${JSON.stringify(meta?.name)}, but its synthdef is ${name}.scsyndef: they must match ("name": "${name}")` };
      const said = m.ccall("sp_install_synth", "string", ["string"], [text]);
      return said ? { url, name, error: `${sidecarName(url)}: ${said}` } : { url, name, meta, text };
    },
    /** The synthdef a built-in synth (or fx) plays, by the name a program calls it: "" for one that is not built in. */
    synthdefFor: (name, fx = false) => m.ccall("sp_synthdef_for", "string", ["string", "number"], [name, fx ? 1 : 0]),
    /** NRT: the program's whole schedule, as a trace. */
    trace(code, file = "buffer") {
      const t0 = performance.now();
      const out = JSON.parse(withHeapText(m, code, (text) => m.ccall("sp_trace", "string", ["number", "string"], [text, file])));
      if (out.host_error) throw new Error(out.host_error);
      return { trace: out, ms: performance.now() - t0 };
    },
  };
}

// ── A user's synths: the .scsyndef a program loads, and the metadata beside it ──

/** The .scsyndef URLs a program loads (load_synthdef, load_synthdefs), as written in it. */
export function programSynthdefUrls(code) {
  if (!/\bload_synthdefs?\b/.test(code)) return [];
  return [...new Set([...code.matchAll(/(["'])((?:https?:)?\/\/[^"'\s]+?\.scsyndef(?:[?#][^"'\s]*)?)\1/gi)].map((m) => m[2]))];
}
const synthdefFileName = (url) => (String(url).split(/[?#]/, 1)[0].split("/").pop() || "").replace(/\.scsyndef$/i, "");
/** Where a synthdef's metadata lives: beside it, the same name, .json for .scsyndef. */
export const sidecarOf = (url) => String(url).replace(/\.scsyndef(?=[?#]|$)/i, ".json");
const sidecarName = (url) => `${synthdefFileName(url)}.json`;

/** Parse the first synth in a .scsyndef (SuperCollider's SCgf format, versions 1 to 3). Returns its name, constants,
 *  control values, control names ([name, index] in file order) and UGens ({ cls, rate, special, inputs: [[ugen,
 *  output]] }, where ugen -1 means a constant). */
export function parseSynthdef(bytes) {
  const v = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  if (String.fromCharCode(...bytes.subarray(0, 4)) !== "SCgf") throw new Error("not a synthdef");
  const version = v.getInt32(4);
  if (version > 3) throw new Error(`synthdef version ${version}`);
  let p = version >= 3 ? 14 : 10;   // after the magic, the version, the number of defs and (version 3) the first def's size
  const int = () => { const x = version >= 2 ? v.getInt32(p) : v.getInt16(p); p += version >= 2 ? 4 : 2; return x; };
  const i8 = () => v.getInt8(p++), i16 = () => { const x = v.getInt16(p); p += 2; return x; };
  const f32 = () => { const x = v.getFloat32(p); p += 4; return x; };
  const pstr = () => { const n = v.getUint8(p); const t = new TextDecoder().decode(bytes.subarray(p + 1, p + 1 + n)); p += 1 + n; return t; };
  const name = pstr();
  const constants = Array.from({ length: int() }, f32);
  const values = Array.from({ length: int() }, f32);
  const names = Array.from({ length: int() }, () => [pstr(), int()]);
  const ugens = Array.from({ length: int() }, () => {
    const cls = pstr(), rate = i8(), nIn = int(), nOut = int(), special = i16();
    const inputs = Array.from({ length: nIn }, () => [int(), int()]);
    for (let k = nOut; k--;) i8();   // skip each output's rate
    return { cls, rate, special, inputs };
  });
  return { name, constants, values, names, ugens };
}

/** The synth's name and each control's name and default from a .scsyndef, for building dials when there's no synth
 *  metadata. */
export function parseSynthdefControls(bytes) {
  const { name, values, names } = parseSynthdef(bytes);
  return { name, controls: names.map(([n, at]) => ({ name: n, default: Math.round(values[at] * 1e6) / 1e6 })) };
}

/**
 * The random tables a program will draw from, beyond :white, which is always there. A source named as a symbol is
 * taken as read; a program that changes source some other way (a variable, a choose) gets all of them, since
 * guessing wrong means the run stops on a table that is not installed.
 */
export function programTables(code) {
  if (!/\b(?:use_random_source|with_random_source)\b/.test(code)) return [];
  const named = [...code.matchAll(/\b(?:use_random_source|with_random_source)\s*\(?\s*:([a-z_]+)/g)].map((m) => m[1]);
  const uses = (code.match(/\b(?:use_random_source|with_random_source)\b/g) ?? []).length;
  const wanted = named.length === uses ? named : Object.keys(TABLES);
  return wanted.filter((s) => s in TABLES && s !== "white");
}

/**
 * What a program is likely to need loaded before it runs: a sample loads on
 * first use otherwise, half a second before its trigger, and a slow fetch
 * would miss the first hit. Any `:name` that is a built-in sample, the synths
 * named after use_synth/with_synth/synth, the fx a with_fx names, the default
 * synth and the studio's mixers (which every sound plays through), a live
 * loop's scope, and the sample players when the program samples at all.
 * @returns {{synthdefs: string[], samples: string[], tables: string[]}} synthdef names, sample files and random tables
 */
// synthdefFor(name, fx) is the runtime's (loadRuntime): the synthdef each name plays, as the runtime will ask for it
// — an alias plays another's (:sine is sonic-pi-beep), and a name that is not built in is the program's own to load.
export function programNeeds(code, sampleFiles, synthdefFor) {
  const known = new Set(sampleFiles);
  const synthdefs = new Set(["sonic-pi-beep", "sonic-pi-mixer", "sonic-pi-basic_mixer"]);
  const want = (name, fx) => { const def = synthdefFor(name, fx); if (def) synthdefs.add(def); };
  const samples = new Set();
  let sampling = /\bsample\b/.test(code);
  for (const m of code.matchAll(/:([A-Za-z_][A-Za-z0-9_]*)/g)) {
    const file = `${m[1]}.flac`;
    if (known.has(file)) { samples.add(file); sampling = true; }
  }
  for (const m of code.matchAll(/\b(?:use_synth|with_synth|synth)\s*\(?\s*:([A-Za-z0-9_]+)/g)) want(m[1], false);
  for (const m of code.matchAll(/\bwith_fx\s*\(?\s*:([A-Za-z0-9_]+)/g)) want(m[1], true);
  if (/\blive_loop\b/.test(code)) synthdefs.add("sonic-pi-fx_scope_out");   // every loop plays through its scope
  if (sampling) for (const p of PLAYERS) synthdefs.add(`sonic-pi-${p}`);
  return { synthdefs: [...synthdefs], samples: [...samples], tables: programTables(code) };
}
