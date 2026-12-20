// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
/**
 * Sonic Pi in the browser, the two halves and the bridge between them:
 * the mruby runtime (the language, as wasm) and SuperSonic (scsynth, in an
 * AudioWorklet). The runtime encodes each sound as the OSC bundle the engine
 * plays; the bridge loads what the bundles need first, and the session carries
 * the runtime's other records to the page.
 *
 *   const runtime = await loadLiveRuntime();         // the language, in a worker of its own where it can be
 *   const engine  = await bootEngine();              // the audio
 *   const live    = createLiveSession(runtime, engine, { output, log, error, status });
 *   await live.run(code);  await live.run(other);  live.stop();   // runs are jobs, as in Sonic Pi
 *
 *   (await loadRuntime()).trace(code)                // NRT, on the page: the whole schedule at once
 *
 * Shared by the app (index.html) and the spec browser (specs.html).
 */
import { decode } from "./osc.js";
import { SUPERSONIC_BASE, supersonicInfo, OWN_SYNTHDEFS, synthdefsOnCdn, PROCESS_FIELDS, liveRuns, programNeeds, workerSettled, TABLES, inPlugin, STOP_FADE } from "./runtime.js";

// The rest of what this module is made of, each asked for with this module's own ?again=1 (main.js needEngineModule).
// A browser keeps a module's failed fetch for the life of the page, an imported one's too: with this module fetched
// again and these at the addresses that had failed, a Run could not load the runtime until the page was reloaded.
// osc.js and runtime.js are not among them: they come with the page itself (runtime.js), so they are there already.
const again = new URL(import.meta.url).search;
const [{ SuperSonic }, { createRecordReader }, { LiveCore, freshPerf, addPerf, countHeadroom, nodeReport, clockSettled }] = await Promise.all([
  import(`./engine/supersonic.js${again}`),   // SUPERSONIC_BASE (runtime.js)
  import(`./gui-stream.js${again}`),
  import(`./live-core.js${again}`),
]);

const TRACE_GROUP = 999;       // a trace's synths (Bridge#playTrace), by hand, clear of the runtime's own: the spec page's Stop frees them

export { loadRuntime, programNeeds, PROCESS_FIELDS, SAMPLES_DIR, SUPERSONIC_VERSION, supersonicVersion } from "./runtime.js";

/**
 * A clockwork verb for the engine to carry out at a time on its clock.
 *
 * A bundle is NOT the way, though it looks like it should be: a bundle has no single address to route on
 * (clockwork_prefix.h), so clockwork hands every bundle to the DSP — and a "/clockwork/…" verb inside one is
 * given to scsynth, which has nothing to do with it, and is never seen again. The flat twin is what carries a
 * time: "/clockwork/schedule <timetag> <blob>", which clockwork holds and delivers itself. It was written for
 * this exact case — audio_processor.cpp says handing it to a DSP "would move timed MIDI output into an engine
 * that has no MIDI port".
 */
export function oscSchedule(time, address, args) {
  const secs = Math.floor(time);
  const timetag = (BigInt(secs) << 32n) | BigInt(Math.round((time - secs) * 4294967296));   // NTP: seconds, then a fraction of 2^32
  return SuperSonic.osc.encodeMessage("/clockwork/schedule", [
    { type: "int64", value: timetag },
    SuperSonic.osc.encodeMessage(address, args),   // a Uint8Array rides as the blob
  ]);
}

// which of Sonic Pi's synthdefs are loaded from beside the app rather than the CDN (bootEngine; runtime.js OWN_SYNTHDEFS)
let ownSynthdefs = null;
// Sonic Pi's random streams, beside the app (runtime.js loadRuntime): the white one is also the studio's rand_buf.
// And the piano's sample table (pianoTable), copied there by the build (scripts/lib/runtime-assets.mjs copyRuntime)
const OWN_BUFFERS = new URL("./buffers/", import.meta.url).href;
const PIANO_TABLE = "piano-wavetable.wav";
// The engine has no room in its sample area for a load. SuperSonic says so itself where its area cannot fit the
// frames ("Buffer pool allocation failed"); where the area would have to grow past its ceiling the browser's own
// refusal comes through instead, a RangeError worded by each browser (WebAssembly.Memory.grow).
const areaFull = (e) => e?.name === "RangeError" || /^Buffer pool allocation failed|Memory\.grow/.test(String(e?.message ?? ""));
// The buffer number in the engine's word that it has let a freed buffer's frames go (/clockwork/asset/released ,i…),
// read from the message's bytes; null for any other message.
const RELEASED = Uint8Array.from("/clockwork/asset/released\0\0\0,i", (c) => c.charCodeAt(0));
function assetReleased(bytes) {
  if (bytes.length < 36) return null;
  for (let i = 0; i < RELEASED.length; i++) if (bytes[i] !== RELEASED[i]) return null;
  let p = 28;                                   // the type tags
  while (p < bytes.length && bytes[p] !== 0) p++;
  p = (p + 4) & ~3;                             // the arguments follow the type tags and their padding
  if (p + 4 > bytes.length) return null;
  return (bytes[p] << 24) | (bytes[p + 1] << 16) | (bytes[p + 2] << 8) | bytes[p + 3];
}
const sampleName = (file) => String(file).split("/").pop().replace(/\.[^.]+$/, "");   // bd_haus.flac: bd_haus

/** SuperSonic, from where version.json says it is (runtime.js supersonicInfo), playing Sonic Pi's own synthdefs. */
/** beforeInit(engine): listen before it boots, to hear what it says while booting. */
export async function bootEngine(opts = {}, { beforeInit, runtime } = {}) {
  if (inPlugin) return bootPluginEngine(beforeInit);
  const info = await supersonicInfo();
  // The synths are Sonic Pi's own (etc/synthdefs/compiled), always: what the desktop app plays, the web plays. From
  // the CDN where its copy is that one byte for byte, which the build checked (scripts/lib/runtime-assets.mjs); the
  // rest (ownSynthdefs: one SuperSonic leaves out, one that has drifted) and all of them without that check, beside
  // the app. A stale copy plays differently or not at all: 0.85.0's autotuner predates the pitch tracker's fix, and
  // is silent.
  const cdnDefs = synthdefsOnCdn(info);
  ownSynthdefs = cdnDefs ? new Set(info.ownSynthdefs) : null;
  // ONE READER for the engine's OUT ring, and it is the runtime's worker when there is one. The transport
  // speaks its init/start/stop protocol down this port rather than spawning the pump worker it would
  // otherwise own, so a cue from a controller is acted on in the worker instead of being handed to this
  // thread and passed straight back out again. What the worker does not keep comes here over the same port.
  // It is given now, not with the session: the transport waits for its reader while it boots.
  const egress = runtime?.worker && globalThis.MessageChannel ? new MessageChannel() : null;
  if (egress) runtime.worker.postMessage({ type: "egress", port: egress.port2 }, [egress.port2]);
  const engine = new SuperSonic({
    ...(egress ? { oscInEndpoint: egress.port1 } : {}),
    // the dist/ layout: workers/, wasm/, synthdefs/ and samples/ under the one base,
    // unless version.json names others: the CDN's client and core packages, or its assets
    baseURL: info.base ?? SUPERSONIC_BASE,
    // the core package holds the wasm and the worklet; the client derives its wasm path from baseURL, so it is named too
    ...(info.core ? { coreBaseURL: info.core, wasmBaseURL: `${info.core}wasm/` } : {}),
    ...(info.samples ? { sampleBaseURL: info.samples } : {}),
    synthdefBaseURL: cdnDefs ? info.synthdefs : OWN_SYNTHDEFS,   // above; Bridge#synthDef names the app's own
    // SAB mode where the page is cross-origin isolated (scripts/serve.mjs sends the
    // headers): the scope streams and audio capture read the engine's shared memory,
    // as native's client does. Elsewhere postMessage, which needs no headers.
    mode: globalThis.crossOriginIsolated ? "sab" : "postMessage",
    // a GET alone for each synthdef and sample: the HEAD beside it (for a size to show while it loads, which nothing
    // here shows) is never answered from the browser's cache, so it costs a round trip on every load of every asset
    skipHeadRequests: true,
    // game controllers, on as they are natively: the Gamepad API asks for no permission (every browser has it,
    // Safari too, which has no Web MIDI). Their events are the runtime worker's cues (live-worker.js padIn)
    gamepad: !!globalThis.navigator?.getGamepads,
    ...opts,
    // with_fx blocks take a pair each (the runtime's Scheduler::BUS_LAST). And the real-time pool every node is made
    // from, in KB: SuperSonic's own 8 MB is 80 reverbs (FreeVerb2 holds its delay lines in the node, 100 KB of them),
    // and a with_fx :reverb around each note of a fast line is 90 alive at once, each until its kill_delay has passed:
    // scsynth then refuses every node after ("/fail /s_new out of real time memory") and the line drops out. Native
    // boots scsynth with 128 MB (daemon.rb, -m 131072); 64 MB here is what a phone is asked for too, committed at
    // boot (SuperSonic sizes its arena to hold the pool)
    scsynthOptions: { numAudioBusChannels: 1024, realTimeMemorySize: 65536, ...opts.scsynthOptions },
  });
  beforeInit?.(engine);
  await engine.init();
  return engine;
}

// ── A trace, as HTML ─────────────────────────────────────────────────────

export function escapeHTML(s) {
  return String(s).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]));
}

function fmtArgs(args) {
  return Object.entries(args || {}).map(([k, v]) => `${k}: ${typeof v === "number" ? +v.toFixed(4) : JSON.stringify(v)}`).join(", ");
}

/** The events as a table, then errors, output and log. Rows are `${id}-ev-${i}`. */
export function traceHTML(trace, id = "trace") {
  const esc = escapeHTML;
  const rows = trace.events.map((e, i) => {
    const what = e.kind === "synth" ? e.synth : `load ${e.path}`;
    const skipped = e.kind === "synth" && e.synth.startsWith("sonic-pi-fx_");
    return `<tr id="${id}-ev-${i}" class="${skipped ? "skipped" : ""}"><td class="t">${e.t.toFixed(3)}</td><td>${e.beat ?? ""}</td><td>${esc(e.thread)}${e.name ? ` <span class="kv">${esc(e.name)}</span>` : ""}</td><td>${esc(what)}${skipped ? ' <span class="kv">(fx: not played here)</span>' : ""}</td><td>${esc(fmtArgs(e.args))}</td></tr>`;
  }).join("");
  const list = (title, items, f) => items.length ? `<h3 style="margin-top:10px">${title}</h3><pre tabindex="0">${items.map(f).map(esc).join("\n")}</pre>` : "";
  return `
    ${trace.events.length ? `<div class="trace-scroll" style="overflow-x:auto" tabindex="0" role="region" aria-label="${id} events"><table><thead><tr><th>t (s)</th><th>beat</th><th>thread</th><th>event</th><th>args</th></tr></thead><tbody>${rows}</tbody></table></div>` : '<p class="empty">no events</p>'}
    ${list("Errors", trace.errors, (e) => `${e.class}: ${e.message}  (line ${e.line}, thread ${e.thread}${e.name ? " " + e.name : ""})`)}
    ${list("Output", trace.output, (o) => `${o.t.toFixed(3)}  ${o.thread}${o.name ? " " + o.name : ""}  ${o.text}`)}
    ${list("Log", trace.log, (o) => `${o.t.toFixed(3)}  ${o.thread}${o.name ? " " + o.name : ""}  ${o.text}`)}
  `;
}

// ── The bridge ───────────────────────────────────────────────────────────

// load_synthdef's URL → the synthdef's name: its file's, less .scsyndef (the runtime names it the same way, lang_more.rb)
export const synthdefNameOf = (url) => (String(url).split(/[?#]/, 1)[0].split("/").pop() || "").replace(/\.scsyndef$/i, "");
// the synths every run needs, which no program names: they fail alongside whatever else could not load
const INTERNAL_SYNTHS = new Set(["sonic-pi-mixer", "sonic-pi-basic_mixer", "sonic-pi-fx_scope_out"]);

/** A synthdef's name as a program writes it: sonic-pi-fx_reverb is `with_fx :reverb`, sonic-pi-beep is `:beep`. */
const synthLabel = (name) => {
  const bare = String(name).replace(/^sonic-pi-/, "");
  return bare.startsWith("fx_") ? `FX :${bare.slice(3)}` : `:${bare}`;
};

// why a URL's synthdef did not load, in words a person can act on
function loadProblem(url, e) {
  const m = String(e?.message ?? e);
  const status = /:\s(\d{3})\b\s*(.*)$/.exec(m);   // the loader's "Failed to fetch <url>: 404 Not Found"
  if (status?.[1] === "404") return `nothing found at ${url} (404)`;
  if (status) return `${url} answered ${status[1]}${status[2] ? ` ${status[2]}` : ""}`;
  if (/failed to fetch|load failed|networkerror|cors/i.test(m)) return `could not fetch ${url}: the site may not allow it to be loaded from another site (it needs to allow cross-origin requests; a GitHub raw link does), or it could not be reached`;
  if (/name|scsyndef|parse/i.test(m)) return `${url} is not a synthdef (.scsyndef) file`;
  return `could not load ${url}: ${m}`;
}

/**
 * What the runtime emits becomes what the engine plays. Shared by live runs
 * and trace playback, so a synthdef or a sample is loaded once.
 */
export class Bridge {
  #engine;
  #defs = new Map();          // synthdef name → promise of loaded
  #defsReady = new Set();
  #urls = new Map();         // an external synthdef's name → the URL it loads from (load_synthdef)
  #errors = new Map();       // name → what went wrong loading it, for the error pane
  #buffers = new Map();       // sample file → bufnum
  #loads = new Map();         // bufnum → promise of loaded
  #buffersReady = new Set();
  #nextOwnBuffer = 1023;      // numbered here, counting down, only when no runtime numbers them
  #piano = null;              // the :piano synth's sample table, handed to the engine once (pianoTable)
  #randAt = null;             // the buffer the studio's random stream is in, once a synth has asked for it (randStream)
  #asked = [];                // [name, resolve]: a sample waited on before the runtime has asked for its file (sampleReady)
  #traces = false;            // TRACE_GROUP is in the engine
  /** file → bufnum from a live runtime on the page (LiveSession sets it), so a preload and the runtime's sounds agree. */
  numberBuffer = null;
  /**
   * bufnum → whether the runtime freed a sample to make room for that buffer's load, which the engine refused with
   * its area full (LiveCore#makeSampleRoom; a session sets it). The free itself has reached freeBuffer by the time
   * it answers. With none set a refused load has failed.
   */
  makeRoom = null;
  sent = 0;
  #letGo = new Map();         // bufnum → { gone, done }: a freed buffer the engine has yet to say it has let go of

  constructor(engine) {
    this.#engine = engine;
    engine.on?.("in:osc", (m) => { const n = m?.oscData && assetReleased(m.oscData); if (n != null) this.#gone(n); });
    // A reload (recover() finding the worklet gone) tears the engine down and
    // builds it again; restoreClientState is its one restore path, and
    // SuperSonic's own puts the synthdefs and sample buffers back. What is
    // this bridge's — the piano table, in the plugin's memory — goes back after.
    const base = engine.restoreClientState?.bind(engine);
    engine.restoreClientState = async () => { this.#traces = false; for (const n of [...this.#letGo.keys()]) this.#gone(n); await base?.(); this.#notify(); await this.restorePiano(); await this.restoreRandStream(); };
    this.#notify();
  }

  // Sends /notify, so that the engine reports each node's start, end, pause, resume and move (/n_go, /n_end, /n_off,
  // /n_on, /n_move). A session passes the reports to the runtime. An engine that was built again has no record of
  // the request, so it is sent to each one.
  #notify() { this.#engine.send?.("/notify", 1); }

  // the engine has let a freed buffer's frames go (or is a new engine, which never held them)
  #gone(bufnum) { this.#letGo.get(bufnum)?.done(); this.#letGo.delete(bufnum); }

  /**
   * How many bytes of samples the engine can hold at once, for the runtime to keep its loaded samples within
   * (LiveCore's sampleRoom): the most its sample area grows to, less a sixteenth for what the runtime's sum leaves
   * out (the piano's table, the random stream, free space in pieces). The runtime counts a sample's frames as its
   * file has them and the engine holds them at its own rate, so the figure is scaled to the files' 44100. 0 for an
   * engine that gives no figure (a plugin's, a silent showcase's).
   */
  sampleRoom() {
    const most = this.#engine.clientMetrics?.().bufferPoolMaxCapacity ?? 0;
    const rate = this.#engine.audioContext?.sampleRate ?? 44100;
    return Math.floor((most - most / 16) * Math.min(1, 44100 / rate));
  }

  // A sample into the engine. A load the engine refuses with its area full is asked for again each time the runtime
  // frees a sample for it (makeRoom), once the engine has let that sample's frames go: until then the area is as
  // full as it was. It fails when the runtime has none left to free, or the buffer was itself freed meanwhile.
  async #loadSample(bufnum, file) {
    for (;;) {
      try { return await this.#engine.loadSample(bufnum, file); }
      catch (e) {
        if (!areaFull(e) || !this.#loads.has(bufnum) || !(await Promise.resolve(this.makeRoom?.(bufnum)).catch(() => false))) throw e;
        await Promise.all([...this.#letGo.values()].map((w) => w.gone));
      }
    }
  }

  synthDef(name) {
    if (!this.#defs.has(name)) {
      // :piano's synthdef is not enough on its own: its plugin needs its table too (below); one from a URL
      // (load_synthdef) is fetched from there, and its own name read from it
      const url = this.#urls.get(name);
      // one of Sonic Pi's the CDN does not hold as it is here: from beside the app (bootEngine)
      const own = !url && ownSynthdefs?.has(name) ? `${OWN_SYNTHDEFS}${name}.scsyndef` : null;
      this.#defs.set(name, this.#engine.loadSynthDef(url ?? own ?? name).then((r) => {
        if (url && r?.name && r.name !== name) this.#errors.set(name, `${url} holds a synthdef named :${r.name}, not :${name}: play :${r.name}, or name the file ${r.name}.scsyndef`);
        return true;
      })
        .catch((e) => {
          if (/already/i.test(e?.message || "")) return true;
          console.warn("synthdef", name, e);
          // A built-in that will not load is silence with no reason given — the sound is sent, the scheduler is happy,
          // and nothing comes out. Its URL is the loader's to choose, so it is taken from the message it threw.
          const from = url ?? /failed to fetch (.+?):\s*\d{3}\b/i.exec(String(e?.message ?? e))?.[1] ?? `${name}.scsyndef`;
          this.#errors.set(name, url ? loadProblem(url, e)
            : `the synth ${synthLabel(name)} could not be loaded — ${loadProblem(from, e)}. Nothing will sound until it does.`);
          return false;
        })
        // the piano's synthdef, loaded now or before, sounds only with its table in: one that will not come in is
        // the piano's load failing, said as a synth's is, and not silence (the plugin's instance.cpp says the same)
        .then((ok) => (ok && name === "sonic-pi-piano" ? this.pianoTable().then(() => { this.#errors.delete(name); return true; }, (e) => {
          console.warn("piano wavetable", e);
          this.#errors.set(name, `the samples of the synth ${synthLabel(name)} could not be loaded — ${e?.message ?? e}. Nothing will sound from it until they are.`);
          return false;
        }) : ok))
        .then((ok) => {
          if (ok) this.#defsReady.add(name);
          else this.#defs.delete(name);   // not cached as failed for the life of the page: the next Run asks again, so a server or network that comes back is heard
          return ok;
        }));
    }
    return this.#defs.get(name);
  }

  /** A synthdef from a URL (load_synthdef): named for its file, as SuperCollider's writeDefFile names it. A URL
   *  loaded again (a new version) replaces the last. */
  synthDefUrl(url) {
    const name = synthdefNameOf(url);
    if (this.#urls.get(name) !== url) { this.#urls.set(name, url); this.#defs.delete(name); this.#defsReady.delete(name); this.#errors.delete(name); }
    return this.synthDef(name);
  }

  /** What went wrong loading a URL's synthdef, said for a person, or null. */
  synthDefProblem(name) { return this.#errors.get(name) ?? null; }

  synthDefReady(name) { return this.#defsReady.has(name); }

  /**
   * The studio's random stream into a buffer, as native's studio loads it at boot: a synth's rand_buf (slicer,
   * panslicer and wobble toss their probability: coins with it; Scheduler#audio_buffer). The table the runtime draws
   * rand from, the same file, so the browser has it already. Its values must be the ones native's scsynth reads, each
   * 16-bit sample over 32768, so no browser's decoder is let near them: they are read here and written into an empty
   * buffer (/b_setn), exactly. A decoder resamples at any rate but the context's, and Chromium's divides the positive
   * ones by 32767. And a run waits for the buffers its first sounds need, so a load that never ends is a run that
   * never plays: on an iPhone a program with a panslicer stopped after its first notes (a flight report, 2026-09-27),
   * most likely its decode of the float file this loaded then never ending.
   */
  async randStream(bufnum) {
    const res = await fetch(new URL(TABLES.white, OWN_BUFFERS));
    if (!res.ok) throw new Error(`${TABLES.white}: ${res.status}`);
    const src = new DataView(await res.arrayBuffer());
    let at = 12, size = 0;
    for (; at + 8 <= src.byteLength; at += 8 + size + (size & 1)) {   // the data chunk, past any others
      size = src.getUint32(at + 4, true);
      if (src.getUint32(at, false) === 0x64617461) break;             // "data"
    }
    if (at + 8 > src.byteLength) throw new Error(`${TABLES.white}: no samples`);
    const n = size >> 1, values = new Float32Array(n);
    for (let i = 0; i < n; i++) values[i] = src.getInt16(at + 8 + i * 2, true) / 32768;
    const made = await this.#engine.allocSample(bufnum, n, 1);
    for (let from = 0; from < n; from += 512) {
      const part = values.subarray(from, Math.min(n, from + 512));
      this.#engine.send("/b_setn", bufnum, from, part.length, ...part);
    }
    await this.#engine.sync();   // every part in before a sound reads it
    this.#randAt = bufnum;
    return made;
  }

  // after an engine reload: postMessage's restore loads again only the samples it loaded from a file
  restoreRandStream() {
    return this.#randAt == null ? Promise.resolve(null) : this.randStream(this.#randAt);
  }

  /** After the engine reloads: its plugin memory is new, so a piano table it had is handed over again. */
  restorePiano() {
    if (!this.#piano) return Promise.resolve(false);
    this.#piano = null;
    // what the engine said is in the console; the rest of the restore goes on, and the next :piano asks again
    return this.pianoTable().then(() => true, (e) => { console.warn("piano wavetable", e); return false; });
  }

  /**
   * The :piano synth's sample table, as native's Studio#load_piano_wavetable:
   * MdaPiano's ~1.1MB table lives outside the engine, in the one file the
   * desktop app and the plugin load too (etc/buffers/piano-wavetable.wav), so
   * it goes in the way a sample does, into a buffer, and
   * /supersonic/piano/wavetable points the plugin at that buffer, which
   * copies it; the buffer goes again once the engine has answered. Until then
   * :piano is silent. Loaded once, the first time a program wants the synth.
   * Resolves once the engine says /done; rejects, saying why, when the table
   * did not load, the engine refused it (/fail) or never answered. A failure
   * is not kept: the next program that wants the piano asks again.
   */
  pianoTable() {
    this.#piano ??= (async () => {
      const res = await fetch(new URL(PIANO_TABLE, OWN_BUFFERS));
      if (!res.ok) throw new Error(`${PIANO_TABLE} did not load: the server answered ${res.status}`);
      const wav = await res.arrayBuffer(), v = new DataView(wav);
      // the header's rate is nominal (the plugin indexes the table itself), but the browser decodes a sample to
      // the context's rate: at any other it would resample, and stretch the table. So the header is given the
      // context's: a plain 44-byte one, its rate at 24 and its bytes a second at 28 (etc/buffers/README.md)
      const rate = Math.round(this.#engine.audioContext?.sampleRate ?? 44100);
      v.setUint32(24, rate, true); v.setUint32(28, rate * 2, true);
      const bufnum = this.#nextOwnBuffer--;
      await this.#engine.loadSample(bufnum, wav);
      try {
        // the engine's answer: /done once the plugin has its copy, /fail with why it refused the table; no answer in
        // the client's time is a failure too, never taken for a yes
        await this.#engine.request("/supersonic/piano/wavetable", [bufnum],
          { reply: "/done", error: "/fail", match: (m) => m[1] === "/supersonic/piano/wavetable" });
      } finally {
        this.#engine.send("/b_free", bufnum);   // the plugin keeps its own copy
      }
      return true;
    })();
    const asked = this.#piano;
    asked.catch(() => { if (this.#piano === asked) this.#piano = null; });
    return asked;
  }

  /** A sample file into a buffer number, once: or the studio's random stream, which the runtime names as one. */
  loadBuffer(bufnum, file) {
    this.#buffers.set(file, bufnum);
    if (!this.#loads.has(bufnum)) {
      this.#loads.set(bufnum, (file === TABLES.white ? this.randStream(bufnum) : Promise.resolve().then(() => this.#loadSample(bufnum, file)))
        .then(() => { this.#buffersReady.add(bufnum); return true; })
        .catch((e) => { console.warn("sample", file, e); return false; }));
    }
    for (let i = this.#asked.length - 1; i >= 0; i--) {
      if (this.#asked[i][0] === sampleName(file)) { this.#asked[i][1](this.#loads.get(bufnum)); this.#asked.splice(i, 1); }
    }
    return this.#loads.get(bufnum);
  }

  /**
   * A sample, by its name (bd_haus), in the engine: its load come in, once the runtime has asked for its file (the
   * docs' sample buttons say they are loading until then: a first play fetches it). False if it could not be loaded,
   * or was not asked for in time.
   */
  sampleReady(name, wait = 30000) {
    const file = [...this.#buffers.keys()].find((f) => sampleName(f) === name);
    if (file != null) return this.bufferLoaded(this.#buffers.get(file));
    return new Promise((resolve) => {
      const w = [name, resolve];
      this.#asked.push(w);
      setTimeout(() => { const i = this.#asked.indexOf(w); if (i >= 0) { this.#asked.splice(i, 1); resolve(false); } }, wait);
    });
  }

  // a buffer this bridge never loaded was loaded before it was made: ready
  bufferReady(bufnum) { return !this.#loads.has(bufnum) || this.#buffersReady.has(bufnum); }
  bufferLoaded(bufnum) { return this.#loads.get(bufnum) ?? Promise.resolve(true); }

  /** A sample by file: numbered by the live runtime when there is one, loaded once. */
  sample(file) {
    const bufnum = this.#buffers.get(file) ?? this.numberBuffer?.(file) ?? this.#nextOwnBuffer--;
    return this.loadBuffer(bufnum, file);
  }

  /** What is asked for and not in yet: the synthdefs, and the buffers (number:file) — what a run's gate waits on. */
  pending() {
    return { synthdefs: [...this.#defs.keys()].filter((n) => !this.#defsReady.has(n)),
             buffers: [...this.#buffers].filter(([, n]) => this.#loads.has(n) && !this.#buffersReady.has(n)).map(([f, n]) => `${n}:${f}`) };
  }

  /** A buffer freed: the engine lets it go, and the next use loads it again. */
  freeBuffer(bufnum, file) {
    // one the engine holds: it says when it has let the frames go, and a load waiting on the room waits for that
    if (this.#buffersReady.has(bufnum) && !this.#letGo.has(bufnum)) { let done; const gone = new Promise((r) => { done = r; }); this.#letGo.set(bufnum, { gone, done }); }
    this.#engine.send("/b_free", bufnum);
    if (this.#buffers.get(file) === bufnum) this.#buffers.delete(file);
    this.#loads.delete(bufnum);
    this.#buffersReady.delete(bufnum);
  }

  /** Starts loading what a program is likely to need before it runs (runtime.js programNeeds). */
  preload(code, sampleFiles, synthdefFor) {
    const { synthdefs, samples } = programNeeds(code, sampleFiles, synthdefFor);
    return Promise.all([...synthdefs.map((n) => this.synthDef(n)), ...samples.map((f) => this.sample(f))]);
  }

  /** One synth of a trace, sent as a bundle for its time (an NTP instant). */
  async synth(ev, time) {
    if (ev.synth.startsWith("sonic-pi-fx_")) return false;      // fx routing is the studio's, not the trace's
    if (!(await this.synthDef(ev.synth))) return false;
    const args = [];
    for (const [k, v] of Object.entries(ev.args || {})) {
      if (k === "buf") { await this.sample(v); args.push("buf", this.#buffers.get(v) ?? 0); }
      else if (typeof v === "number") args.push(k, v);
    }
    if (!this.#traces) { this.#traces = true; this.#engine.send("/g_new", TRACE_GROUP, 0, 0); }
    this.#engine.sendOSC(SuperSonic.osc.encodeBundle(time, [["/s_new", ev.synth, -1, 0, TRACE_GROUP, ...args]]));
    this.sent++;
    return true;
  }

  /** A whole trace, from now plus a lead. Returns the number of synths sent. */
  async playTrace(trace, lead = 0.3, onEvent = null) {
    await Promise.all(trace.events.filter((e) => e.kind === "sample_load").map((e) => this.sample(e.path)));
    await Promise.all([...new Set(trace.events.filter((e) => e.kind === "synth").map((e) => e.synth))].map((s) => this.synthDef(s)));
    const start = this.#engine.clock.now() + lead;
    let n = 0;
    for (const [i, e] of trace.events.entries()) {
      if (e.kind !== "synth") continue;
      const t = Math.max(0, e.t);
      if (onEvent) setTimeout(() => onEvent(e, i), (lead + t) * 1000);
      if (await this.synth(e, start + t)) n++;
    }
    return n;
  }

  /** What the engine still holds scheduled is dropped; what sounds carries on. */
  purge() {
    // an engine mid-reload has no worklet to purge nor a channel to send on: the runtime still stops
    return Promise.resolve().then(() => this.#engine.purge?.()).catch(() => {});
  }

  /**
   * Schedule All Notes Off (CC 123) on every MIDI port and channel at `time` (engine clock), the way main.js
   * midiSend schedules a program's MIDI. Called after purge(), which drops the note offs of notes still playing.
   */
  allNotesOff(time) {
    try { this.#engine.sendOSC(oscSchedule(time, "/clockwork/midi/out/control_change", ["*", 0, 123, 0])); }
    catch { /* the engine is being rebuilt */ }
  }

  /**
   * Once the engine has taken everything sent to it so far, the runtime's worker's too (a /sync after them: in SAB
   * mode one ring holds both), or a second has passed (an engine being rebuilt does not answer). A purge after it
   * empties only the schedule: a message still in the ring as the purge lands is dropped with it, and a group made
   * or freed at once is one the runtime would then be wrong about.
   */
  settle() {
    return Promise.race([Promise.resolve().then(() => this.#engine.sync()), new Promise((r) => setTimeout(r, 1000))]).catch(() => {});
  }

  /** A trace's synths stop (playTrace): the runtime's are its own to stop. */
  silenceTraces() {
    if (this.#traces) this.#engine.send("/g_freeAll", TRACE_GROUP);
  }
}

// ── Live ─────────────────────────────────────────────────────────────────

/**
 * Which runs have threads waiting, the named threads alive, and where each
 * waiting thread is: from the process table, named from the records.
 */
function statusFrom(table, records) {
  const width = PROCESS_FIELDS.length, GROUP = PROCESS_FIELDS.indexOf("group");
  const jobs = new Set(), named = [], threads = [], groups = new Set(), runGroups = new Map();
  let sleeping = 0, waiting = 0;
  for (let i = 0; i + width <= table.length; i += width) {
    const uid = table[i], job = table[i + 2], kind = table[i + 3], state = table[i + 4], line = table[i + 5], group = table[i + GROUP];
    if (kind === 0) runGroups.set(job, group);   // a run's own row: the group it was run in
    // a group is live while a thread of it runs, sleeps or waits, an fx of it is open, or a sound of it sounds (Scheduler#stop_group)
    if (group > 0 && ((kind >= 1 && kind <= 5 && state <= 2) || (kind === 6 && state < 3) || ((kind === 7 || kind === 8) && state === 0))) groups.add(group);   // a group's own row (9) says the same, from the runtime
    if (kind === 0 || kind >= 6 || state > 2) continue;   // a run's own row; an fx or a sound; a thread done, failed or stopped
    const t = records.thread(uid);
    if (t?.name) named.push(t.name);
    if (state === 0) continue;
    jobs.add(job);
    if (state === 1) sleeping++; else waiting++;
    threads.push({ id: t?.id ?? "", name: t?.name ?? "", job, state: state === 1 ? "sleeping" : "waiting",
      beat: table[i + 7], bpm: table[i + 8], wake: state === 1 ? table[i + 6] : undefined, on: state === 2 ? t?.on ?? undefined : undefined, line: line >= 0 ? line : undefined });
  }
  // runs: the runs with something of theirs live, by the tree (liveRuns): a card is over when none of its is
  // runGroups: each run's group, as [job, group]: whose the run is (a buffer's, the cards'), for a page that did not start it
  return { jobs: [...jobs].sort((a, b) => a - b), named: named.sort(), sleeping, waiting, threads, groups: [...groups].sort((a, b) => a - b), runs: liveRuns(table), runGroups: [...runGroups].sort((a, b) => a[0] - b[0]) };
}

// A record more than two seconds behind the engine's clock is the past: the page was held (a dialog, a
// background tab) and the runtime's batches queued up. The page keeps what it keeps for later (the recorder, the
// threads view: `stale` says so) but paints nothing for it, so the catch-up costs a moment, not a freeze. Errors show.
const STALE_SECS = 2;
/** One record to the page's handlers, timed into perf. */
function deliver(r, perf, on, clockNow, at) {
  perf.records++;
  if (r.kind === "midi") countHeadroom(perf, r.time, clockNow());
  const stale = r.kind !== "error" && r.time != null && clockNow() - r.time > STALE_SECS;
  const t0 = performance.now();
  on.record?.(r, at(r), stale);
  perf.recordMsMax = Math.max(perf.recordMsMax, performance.now() - t0);
  if (r.kind === "midi") return void on.midi?.(r);
  if (stale) return;
  if (r.kind === "output") return on.output?.(r, at(r));
  if (r.kind === "log") return on.log?.(r, at(r));
  if (r.kind === "error") return on.error?.(r, at(r));
}

const clampBpm = (bpm) => Math.min(999, Math.max(20, bpm));   // native's BPMScrubWidget range

/**
 * The language for live runs, in a worker of its own when the browser can
 * (live-worker.js: the page's main thread then never delays a sound), else
 * on the page (loadRuntime; onPage asks for that: a silent showcase's, which has
 * no engine for a worker to send to). Either way: {version, samples}, and a worker or
 * the runtime's module for createLiveSession.
 */
export async function loadLiveRuntime(base = "./", { worker: started = null, settled = null, onPage = false } = {}) {
  if (inPlugin) return { worker: null, version: "in the plugin", samples: [] };   // the plugin's runtime, not the page's
  if (!onPage && (started || typeof Worker === "function")) {
    let worker = started;
    try {
      // the page's worker, started at the first sign of sound, before this module had arrived (main.js), with
      // `settled` its first word (ready or failed), heard from its start: a worker quicker than this module would
      // otherwise say "ready" to no one, and the runtime would load for ever. Else a worker now, heard from now.
      worker ??= new Worker(new URL("live-worker.js", new URL(base, location.href)), { type: "module", name: "sonic-pi runtime" });
      const info = await (started && settled ? settled : workerSettled(worker))
        .then((d) => (d.type === "ready" ? d : Promise.reject(new Error(d.error))));
      return { worker, version: info.version, samples: info.samples };
    } catch (e) {
      worker?.terminate();
      console.warn(`the runtime could not run in a worker, so it runs on the page: ${e.message}`);
    }
  }
  const { loadRuntime } = await import("./runtime.js");
  return loadRuntime(base, { sources: ["white"] });   // as in the worker: the other tables wait until a program asks
}

/** A live session for loadLiveRuntime's runtime: in its worker when it has one, else on the page. */
export function createLiveSession(runtime, engine, on = {}, bridge = null) {
  if (inPlugin) return new PluginSession(on);
  return runtime.worker && typeof engine.createOscChannel === "function"
    ? new WorkerSession(runtime, engine, on, bridge)
    : new LiveSession(runtime, engine, on, bridge);
}

/**
 * A live session on the page: the runtime against the engine's clock, on the
 * page's own timers (live-core.js). The spec browser's, and the app's where a
 * worker cannot be had.
 */
export class LiveSession {
  #runtime; #engine; #on; #core; #records = createRecordReader(); #lastStatus = "";
  #stopping = Promise.resolve();   // a Run waits for the Stop before it (stop)
  #engineGen = 0;                  // the engine made again (engineLost): a Stop under way leaves the new one alone
  /** scsynth's /fail replies since the session began: messages the engine refused. */
  failures = 0;
  bridge;
  /** Link's tempo (the strip's, tap tempo's, or a program's set_link_bpm!). */
  linkBpm = 60;

  /**
   * @param {{output?, log?, error?, sent?, status?, state?, record?, midi?, fail?, host?}} on handlers:
   *   output/log/error(record, secondsSinceFirstRun), sent(count),
   *   status({jobs, named, sleeping, waiting, threads}), state(running),
   *   record(r): every record as it is made (synths, controls, sleeps, syncs,
   *   cues, threads starting and ending, with the line each came from),
   *   midi(r): a MIDI message to send at r.time, fail(msg): scsynth refused one,
   *   host(address, number, name): the runtime's word on what to load and free
   * @param {Bridge} [bridge] share one with trace playback
   */
  constructor(runtime, engine, on = {}, bridge = null) {
    this.#runtime = runtime;
    this.#engine = engine;
    this.#on = on;
    this.bridge = bridge ?? new Bridge(engine);
    this.#core = new LiveCore(runtime, {
      now: () => engine.clock.now(),
      send: (bundle) => engine.sendOSC(bundle),
      loader: this.bridge,
      record: (bytes) => deliver(this.#records.read(decode(bytes)), this.#core.perf, on, () => this.clockNow(), (r) => this.at(r)),
      host: (address, number, name) => on.host?.(address, number, name),
      started: () => { this.bridge.sent++; on.sent?.(this.bridge.sent); },
      state: (running) => on.state?.(running),
      ticked: () => this.#report(),
      sampleRoom: this.bridge.sampleRoom(),
      engineReportsNodes: engine.reportsNodes !== false,   // passed in below, from the engine's messages; a stand-in with no engine behind it has none (showcase.js silentEngine)
    });
    this.bridge.numberBuffer = (file) => this.#core.bufferFor(file);
    this.bridge.makeRoom = (bufnum) => this.#core.makeSampleRoom(bufnum);
    engine.on?.("in", (msg) => { if (msg?.[0] === "/fail") { this.failures++; on.fail?.(msg); } });
    // a report about a node goes to the runtime, with the engine's time when it wrote the report
    engine.on?.("in:osc", (m) => { const node = m?.oscData && nodeReport(m.oscData); if (node) this.#core.nodeEvent(node[0], node[1], m.timestamp); });
  }

  get running() { return this.#core.running; }
  get perf() { return this.#core.perf; }

  /** Runs a program as a new job (LiveCore#run), in a group (0: none in particular); the job id. */
  async run(code, { group = 0 } = {}) {
    await this.#stopping;   // its sounds follow the Stop's; the fade plays on beside them, as native's does
    await clockSettled(this.#engine);   // on a clock that has settled: a sound placed before it has lands off by its move
    // a random source other than :white is fetched before the run, never during it
    const { programTables, programSynthdefUrls } = await import("./runtime.js");
    await Promise.all(programTables(code).map((t) => this.#runtime.installTable(t)));
    // a program's own synths, their metadata installed before it runs (as the worker does, live-worker.js installSynths)
    const metas = await Promise.all(programSynthdefUrls(code).map((u) => this.#runtime.installSynthMeta(u)));
    if (metas.length) this.#on.synthMeta?.(metas.map(({ text, ...x }) => x));
    return this.#core.run(code, { group, preload: () => this.bridge.preload(code, this.#runtime.samples, this.#runtime.synthdefFor) });
  }

  status() { return statusFrom(this.processTable(), this.#records); }

  #report() {
    const s = this.status();
    const key = JSON.stringify(s);
    if (key === this.#lastStatus) return;
    this.#lastStatus = key;
    this.#on.status?.(s);
  }

  /** The timings gathered since the last call, and a fresh start. */
  takePerf() { return this.#core.takePerf(); }

  /** SuperSonic's own metrics (getMetrics), and the audio context they come from. */
  engineMetrics() { return this.#engine.getMetrics(); }
  get audioContext() { return this.#engine.audioContext; }

  /** Bytes the runtime's wasm heap holds. */
  runtimeHeapBytes() { return this.#core.heapBytes(); }

  /** One job stops where it stands; the others carry on. */
  stopJob(job) { this.#core.stopJob(job); }

  /** A group stops (LiveCore#stopGroup): its threads now, its sounds faded over `fade` seconds and freed after. */
  stopGroup(group, fade = 0) { this.#core.stopGroup(group, fade); }
  /** A run stops, by its job (LiveCore#stopRun): everything under it in the tree, a loop it redefined among it. */
  stopRun(job, fade = 0) { this.#core.stopRun(job, fade); }
  /** A cue from outside the program (MIDI in): LiveCore#cue. */
  cue(address, args = []) { this.#core.cue(address, args); }

  /** A group sits under another: the parent's stop takes it too. */
  groupUnder(group, parent) { this.#core.groupUnder(group, parent); }


  /**
   * Every job stops where it stands, and what is sounding fades out over STOP_FADE seconds, as native's Stop: once
   * the engine has taken what was already sent (Bridge#settle), its schedule is emptied, then the runtime fades its
   * runs and frees them as the fade ends (Scheduler#silence). The studio stays. With midiAllNotesOff, call
   * Bridge#allNotesOff after the purge, timed now + schedAhead: notes sent just before Stop have timestamps up to
   * schedAhead ahead, and All Notes Off timed for now would reach the port first.
   */
  stop({ midiAllNotesOff = false } = {}) {
    this.#core.stop();
    const gen = this.#engineGen;
    const ahead = this.#core.schedAhead;
    this.#stopping = this.#stopping.then(async () => {
      await this.bridge.settle();
      const since = this.clockNow();
      await this.bridge.purge();
      if (midiAllNotesOff) this.bridge.allNotesOff(since + ahead);
      if (gen === this.#engineGen) this.#core.silence(STOP_FADE, since);
    }).catch((e) => console.warn("stop", e));
  }

  /** The engine was made again (a recovery rebuilt it): what the runtime made in the old one is gone, the studio too. */
  engineLost() {
    this.#engineGen++;
    this.#core.engineLost();
  }

  /** The process table (LiveCore#processTable): a view, read it before the next call. */
  processTable() { return this.#core.processTable(this.#engine.clock.now()); }

  /** A thread's id and name by its uid (the process table's), from the records: {id, name, on} or null. */
  threadName(uid) { return this.#records.thread(uid); }

  /** What an fx or a sound row's node is, from its record: {synth, buf}, or null. */
  nodeName(node) { return this.#records.node(node); }

  /** The engine's clock now, the one records' times are on. */
  clockNow() { return this.#engine.clock.now(); }

  /**
   * Sets Link's tempo, as the Link strip and tap tempo do. It changes a
   * schedule-ahead from now, where the next sounds are made; running :link
   * threads carry on from their beat. SuperSonic's clock, the session's
   * timeline, takes the same tempo. Native's range: 20 to 999.
   */
  setLinkBpm(bpm) {
    this.linkBpm = clampBpm(bpm);
    this.#core.setLinkBpm(this.linkBpm);
    this.#engine.clock.setBpm?.(this.linkBpm);
  }

  /** A program changed Link's tempo (its studio record): SuperSonic's clock follows. */
  followLinkBpm(bpm) {
    this.linkBpm = bpm;
    this.#engine.clock.setBpm?.(bpm);
  }

  /** The global time warp, in ms: every sound, OSC and MIDI message that much later (earlier when negative). */
  setTimeWarp(ms) { this.#core.setTimeWarp(ms); }
  /** Volume, 0 to 1, and Drive, a gain into the limiter (1 leaves the mix as it is): the studio's mixer at once. */
  setVolume(volume) { this.#core.setVolume(volume); }
  setDrive(gain) { this.#core.setDrive(gain); }
  /** The page lost this many seconds: the schedule moves on by them. */
  hold(seconds) { this.#core.hold(seconds); }

  /** Seconds since the session's first run, for a record's time. */
  at(r) { return r.time - (this.#core.t0 ?? r.time); }
}

/**
 * A live session whose runtime runs in a worker (live-worker.js), with the
 * same face as LiveSession. The worker ticks the runtime on its own timers
 * and sends every sound straight to the engine; this half loads what it asks
 * for, posts it the engine's clock, empties the engine's schedule on a Stop,
 * and turns its batches back into records, status and timings for the page.
 */
export class WorkerSession {
  #worker; #engine; #on; #records = createRecordReader(); #lastStatus = "";
  #table = new Float64Array(0); #heap = 0; #t0 = null;
  #calls = new Map(); #nextCall = 1;
  #stopping = Promise.resolve();   // a Run waits for the Stop before it (stop)
  #engineGen = 0;                  // the engine made again (engineLost): a Stop under way leaves the new one alone
  /** Timings since the last takePerf(): the worker's ticks and sounds, the page's records. */
  perf = freshPerf();
  /** scsynth's /fail replies since the session began: messages the engine refused. */
  failures = 0;
  bridge;
  running = false;
  /** Link's tempo (the strip's, tap tempo's, or a program's set_link_bpm!). */
  linkBpm = 60;

  /** As LiveSession's; runtime is loadLiveRuntime's, with its worker. */
  constructor(runtime, engine, on = {}, bridge = null) {
    this.#worker = runtime.worker;
    this.#engine = engine;
    this.#on = on;
    this.bridge = bridge ?? new Bridge(engine);
    this.#worker.onmessage = ({ data }) => this.#message(data);
    this.#worker.onerror = (e) => console.error(`the runtime's worker: ${e.message ?? e}`);
    // The worker reads the engine's clock through this channel (live-worker.js now): the page's reading goes with it
    // only for the moment before the engine has rendered a block of its own
    const channel = engine.createOscChannel();
    this.bridge.makeRoom = (bufnum) => this.#call("room", { bufnum });   // the runtime's, in the worker
    this.#call("live", { channel: channel.transferable, clock: this.#anchor(), sampleRoom: this.bridge.sampleRoom() }, channel.transferList)
      .catch((e) => console.error(`the runtime's worker did not take the engine: ${e.message}`));
    engine.on?.("in", (msg) => { if (msg?.[0] === "/fail") { this.failures++; on.fail?.(msg); } });
    // A report about a node goes to the runtime in the worker once, with the engine's time when it wrote the report.
    // With shared memory the worker reads the engine's messages itself: it gives each report to the runtime and
    // passes it on to this page for the From SuperSonic log (live-worker.js handleEgress), so none is sent back.
    // Without shared memory this page reads the engine's messages, and sends each report to the worker.
    if (engine.mode !== "sab") engine.on?.("in:osc", (m) => { const node = m?.oscData && nodeReport(m.oscData); if (node) this.#worker.postMessage({ type: "node", kind: node[0], id: node[1], at: m.timestamp }); });
  }

  #anchor() { return { ntp: this.#engine.clock.now(), wall: performance.timeOrigin + performance.now() }; }

  #call(type, data = {}, transfer = []) {
    const id = this.#nextCall++;
    return new Promise((resolve, reject) => {
      this.#calls.set(id, { resolve, reject });
      this.#worker.postMessage({ type, id, ...data }, transfer);
    });
  }

  #message(d) {
    if (d.type === "reply") {
      const call = this.#calls.get(d.id);
      this.#calls.delete(d.id);
      if (d.error != null) call?.reject(new Error(d.error));
      else call?.resolve(d.value);
    } else if (d.type === "batch") this.#batch(d);
    else if (d.type === "load") this.#load(d.ops);
    else if (d.type === "synthMeta") this.#on.synthMeta?.(d.metas);   // a program's own synths, as the runtime now knows them
    else if (d.type === "error") console.error(`the runtime's worker: ${d.error}`);
  }

  // what the worker's runtime needs loaded, in the order it asked
  #load(ops) {
    const answer = (loaded) => this.#worker.postMessage({ type: "loaded", ...loaded });
    // A synth that will not load is silence, so it is said in the error pane and not only the console — but once for
    // the batch, and naming the right thing. A run loads its mixers and its default synth alongside whatever the
    // program plays, so when the whole directory is gone they all fail together, and naming any one of them (":beep
    // could not be loaded", under a card playing :pluck) tells the player something untrue. `builtIn` keeps the
    // preloader's guesses out of it: `synth :whoosh` has it ask for a built-in of that name before load_synthdef has
    // said where the synth really comes from, and that 404 is expected.
    const mine = ([op, a, b]) => op === "synthdef" && (b || this.#on.builtIn?.(a) !== false);
    const asked = [];
    for (const [op, a, b] of ops) {
      if (op === "synthdef") {
        const load = (b ? this.bridge.synthDefUrl(b) : this.bridge.synthDef(a)).then((ok) => { answer({ synthdef: a, ok }); return ok; });
        if (mine([op, a, b])) asked.push(load.then((ok) => (ok ? null : { name: a, url: b, problem: this.bridge.synthDefProblem(a) })));
      }
      else if (op === "sample") this.bridge.loadBuffer(a, b).then((ok) => answer({ bufnum: a, ok }));
      else if (op === "free") this.bridge.freeBuffer(a, b);
    }
    if (asked.length) Promise.all(asked).then((rs) => this.#sayLoadFailed(rs.filter((r) => r?.problem)));
  }

  /** One error for a batch of synths that would not load: the one that failed, or all of them at once. */
  #sayLoadFailed(bad) {
    if (!bad.length) return;
    const own = bad.filter((r) => !INTERNAL_SYNTHS.has(r.name));   // the mixers fail with everything; they are never the story
    const say = (message) => this.#on.error?.({ class: "LoadError", message });
    if (own.length === 1) return say(own[0].url ? `load_synthdef: ${own[0].problem}` : own[0].problem);
    // several at once: one place is unreachable, so name the place rather than an arbitrary synth
    const where = /\bat (\S+)\/[^/\s]+\.scsyndef/.exec(bad[0].problem)?.[1];
    return say(where ? `Sonic Pi's synths could not be loaded — nothing found at ${where}/ (404). Nothing will sound until they do.`
      : (own[0] ?? bad[0]).problem);
  }

  #batch({ records, table, heap, perf, started, host, running, t0, dropped }) {
    this.#t0 ??= t0 ?? null;
    if (perf) addPerf(this.perf, perf);
    // bundles the engine's ring had no room for (LiveCore#takeDropped): [since the last count, since the session
    // began]. The plugin shows the same error (instance.cpp logSendsDropped).
    if (dropped) this.#on.error?.({ class: "LoadError", message: `${dropped[0]} ${dropped[0] === 1 ? "message" : "messages"} to SuperSonic dropped: its ring buffer was full (${dropped[1]} since start)` });
    if (host) for (const [address, number, name] of host) this.#on.host?.(address, number, name);
    if (records) {
      const view = new DataView(records.buffer, records.byteOffset, records.byteLength);
      for (let p = 0; p + 4 <= records.length;) {
        const n = view.getUint32(p);
        deliver(this.#records.read(decode(records.subarray(p + 4, p + 4 + n))), this.perf, this.#on, () => this.clockNow(), (r) => this.at(r));
        p += 4 + n;
      }
    }
    if (started) { this.bridge.sent += started; this.#on.sent?.(this.bridge.sent); }
    if (heap) this.#heap = heap;
    if (table) this.#table = table;
    if (running != null && running !== this.running) { this.running = running; this.#on.state?.(running); }
    if (table || records) this.#report();
  }

  /** Runs a program as a new job in the worker; the job id. */
  async run(code, { group = 0 } = {}) {
    await this.#stopping;   // its sounds follow the Stop's; the fade plays on beside them, as native's does
    await clockSettled(this.#engine);   // on a clock that has settled: a sound placed before it has lands off by its move
    const { job, t0 } = await this.#call("run", { code, group });
    this.#t0 ??= t0;
    if (!this.running) { this.running = true; this.#on.state?.(true); }
    return job;
  }

  status() { return statusFrom(this.#table, this.#records); }

  #report() {
    const s = this.status();
    const key = JSON.stringify(s);
    if (key === this.#lastStatus) return;
    this.#lastStatus = key;
    this.#on.status?.(s);
  }

  /** The timings gathered since the last call, and a fresh start. */
  takePerf() {
    const p = this.perf;
    this.perf = freshPerf();
    return p;
  }

  /** SuperSonic's own metrics (getMetrics), and the audio context they come from. */
  engineMetrics() { return this.#engine.getMetrics(); }
  get audioContext() { return this.#engine.audioContext; }

  /** Bytes the runtime's wasm heap holds, as the worker last said. */
  runtimeHeapBytes() { return this.#heap; }

  /** One job stops where it stands; the others carry on. */
  stopJob(job) { this.#worker.postMessage({ type: "stopJob", job }); }

  /** A group stops in the worker: its threads now, its sounds faded over `fade` seconds and freed after. */
  stopGroup(group, fade = 0) { this.#worker.postMessage({ type: "stopGroup", group, fade }); }
  /** A run stops, by its job (LiveCore#stopRun): everything under it in the tree, a loop it redefined among it. */
  stopRun(job, fade = 0) { this.#worker.postMessage({ type: "stopRun", job, fade }); }
  cue(address, args = []) { this.#worker.postMessage({ type: "cue", address, args }); }

  /** A group sits under another: the parent's stop takes it too. */
  groupUnder(group, parent) { this.#worker.postMessage({ type: "groupUnder", group, parent }); }

  /** A subtree stops in the worker: a thread and everything under it, or an fx block's threads and sounds. */


  /**
   * Every job stops where it stands, and what is sounding fades out over STOP_FADE seconds, as native's Stop. In
   * order, each on the last: the worker stops, so it sends nothing more; the engine takes what it had already sent
   * (Bridge#settle); the engine's schedule is emptied, dropping what was still to sound; and the worker's runtime
   * fades its runs and frees them as the fade ends (Scheduler#silence), on its own channel, after all it sent
   * before. The studio stays. A Run waits for this, not for the fade. With midiAllNotesOff, call Bridge#allNotesOff
   * after the purge, timed now + the worker's schedAhead, which the worker returns from "stop".
   */
  stop({ midiAllNotesOff = false } = {}) {
    if (this.running) { this.running = false; this.#on.state?.(false); }
    const gen = this.#engineGen;
    this.#stopping = this.#stopping.then(() => this.#call("stop")).then(async (ahead) => {
      await this.bridge.settle();
      const since = this.clockNow();
      await this.bridge.purge();
      if (midiAllNotesOff) this.bridge.allNotesOff(since + (Number(ahead) || 0));
      if (gen === this.#engineGen) await this.#call("silence", { fade: STOP_FADE, since });
    }).catch((e) => console.warn("stop", e));
  }

  /** The engine was made again (a recovery rebuilt it): what the worker's runtime made in the old one is gone, the studio too. */
  engineLost() {
    this.#engineGen++;
    this.#stopping = this.#stopping.then(() => this.#call("lost")).catch((e) => console.warn("engine lost", e));
  }

  /** The process table as the worker last posted it: PROCESS_FIELDS.length doubles per row. */
  processTable() { return this.#table; }

  /** A thread's id and name by its uid (the process table's), from the records: {id, name, on} or null. */
  threadName(uid) { return this.#records.thread(uid); }

  /** What an fx or a sound row's node is, from its record: {synth, buf}, or null. */
  nodeName(node) { return this.#records.node(node); }

  /** The engine's clock now, the one records' times are on. */
  clockNow() { return this.#engine.clock.now(); }

  /** As LiveSession#setLinkBpm: the worker's runtime and SuperSonic's clock take the tempo. */
  setLinkBpm(bpm) {
    this.linkBpm = clampBpm(bpm);
    this.#worker.postMessage({ type: "linkBpm", bpm: this.linkBpm });
    this.#engine.clock.setBpm?.(this.linkBpm);
  }

  /** A program changed Link's tempo (its studio record): SuperSonic's clock follows. */
  followLinkBpm(bpm) {
    this.linkBpm = bpm;
    this.#engine.clock.setBpm?.(bpm);
  }

  /** The global time warp, in ms: every sound, OSC and MIDI message that much later (earlier when negative). */
  setTimeWarp(ms) { this.#worker.postMessage({ type: "timeWarp", ms }); }
  /** Volume, 0 to 1, and Drive, a gain into the limiter (1 leaves the mix as it is): the studio's mixer at once. */
  setVolume(volume) { this.#worker.postMessage({ type: "volume", volume }); }
  setDrive(gain) { this.#worker.postMessage({ type: "drive", gain }); }
  /** The page lost this many seconds: the schedule moves on by them. */
  hold(seconds) { this.#worker.postMessage({ type: "hold", seconds }); }

  /** Seconds since the session's first run, for a record's time. */
  at(r) { return r.time - (this.#t0 ?? r.time); }
}

// ── In a plugin ───────────────────────────────────────────────────────────

// What the plugin says (sonic-pi-plugin's instance.h, and its editor's hello)
const PLUGIN_SAYS = { hello: 0, record: 1, log: 2, state: 3, run: 4, error: 5, table: 6, earlier: 7, engine: 8, runtime: 9, loads: 10, tempo: 11, warp: 12, clock: 13, armed: 14, owner: 16 };   // 15 is the editor's own (licence.js SAYS_LICENCE)
// the kinds whose messages start with their number in what the instance has said (a little-endian u64; instance.h)
const CLOCK_RUNS_ON_SECS = 0.25;   // how long the page runs the plugin's time on without hearing it again
const NUMBERED = new Set([PLUGIN_SAYS.record, PLUGIN_SAYS.log, PLUGIN_SAYS.engine, PLUGIN_SAYS.runtime, PLUGIN_SAYS.loads]);
const numberOf = (b) => { const v = new DataView(b.buffer, b.byteOffset, 8); return v.getUint32(0, true) + v.getUint32(4, true) * 2 ** 32; };
const utf8 = new TextDecoder();
// The plugin's engine keeps time on the wall clock, in NTP seconds, as a native engine does
const wallNtp = () => (performance.timeOrigin + performance.now()) / 1000 + 2208988800;

/**
 * The plugin's engine as the page sees it: a clock and nothing to tap. Its sound is rendered by the host the plugin is
 * in, from the plugin's own runtime; the page has no audio context, no node and no metrics of its own. Ready once the
 * plugin says it has an instance: a host that has not set up its audio yet has none.
 */
async function bootPluginEngine(beforeInit) {
  const plugin = globalThis.__sonicPiPlugin;
  // asked each time the page boots its engine: a boot that failed asks again
  const hello = await new Promise((resolve) => {
    const stop = plugin.listen((kind, bytes) => {
      if (kind !== PLUGIN_SAYS.hello) return;
      stop();
      resolve(JSON.parse(utf8.decode(bytes)));
    });
    plugin.post({ t: "hello" });
  });
  if (!hello.ready) throw new Error(hello.why ?? "the plugin has no engine");
  // The engine is the plugin's, in the host's process: SuperSonic reads it from copies the plugin hands over
  // (Clockwork's copies mode), so the scopes and the metrics are read as they are on the web
  const engine = new SuperSonic({ mode: "copies", copies: { fetch: pluginCopy } });
  beforeInit?.(engine);
  await engine.init();
  return engine;
}

// A copy of the plugin's engine (lib.rs engine_copy): the parts, and three numbers a window the page reads
async function pluginCopy(parts, wants) {
  const r = await fetch(`/__engine/copy?parts=${parts}&wants=${wants.join(",")}`);
  if (!r.ok) throw new Error(`the plugin gave no copy (${r.status})`);
  return r.arrayBuffer();
}

/**
 * A live session whose runtime is the plugin's own, with the same face as LiveSession: runs and stops go to the
 * plugin, and its records and process table come back as the worker's do.
 */
export class PluginSession {
  #on; #plugin = globalThis.__sonicPiPlugin; #records = createRecordReader(); #lastStatus = "";
  #table = new Float64Array(0);
  #runs = [];          // what each run waits on: its job id, in the order the runs were asked for
  #started = [];       // runs whose start the plugin said, each handed its job with the first table said after it
  #firstLive = null;   // the number of the first numbered message heard as it was said: what came before it is earlier's
  #t0 = null;
  #clock = null;       // the instance's time as last said, and performance.now() when it was heard
  perf = freshPerf();
  failures = 0;
  bridge = null;
  running = false;
  linkBpm = 60;

  /**
   * As LiveSession's, plus note(text, tab): a line from the plugin for the System log's tab (Host, SuperSonic,
   * Runtime), earlier(r): a record from before this page, its line for the Log pane or its cue, and warp(ms): the
   * global time warp the plugin kept while it had no page, and owner(job, label): whose a run from before this page is.
   */
  constructor(on = {}) {
    this.#on = on;
    this.#plugin.listen((kind, bytes) => this.#heard(kind, bytes));
    this.#plugin.post({ t: "earlier" });   // what the instance said before this page: the plugin's log and its cues
  }

  #heard(kind, bytes) {
    if (NUMBERED.has(kind)) {
      this.#firstLive ??= numberOf(bytes);
      this.#take(kind, bytes.subarray(8), false);
    } else if (kind === PLUGIN_SAYS.earlier) {
      // said before this page and heard live as well: shown once
      if (this.#firstLive == null || numberOf(bytes.subarray(1)) < this.#firstLive) this.#take(bytes[0], bytes.subarray(9), true);
    } else if (kind === PLUGIN_SAYS.error) {
      this.#on.error?.({ class: "LoadError", message: utf8.decode(bytes) });
    } else if (kind === PLUGIN_SAYS.state) {
      const running = bytes[0] === 1;
      if (running !== this.running) { this.running = running; this.#on.state?.(running); }
    } else if (kind === PLUGIN_SAYS.run) {
      // The instance says a run's job as it starts, before its head runs (runtime_host.cpp doRun), and the table with
      // what the head left playing after. Handed over now, the job would meet the table from before the run, and the
      // page would take the run for over: a card went to rest, its Stop dead and its lines dark, while its program
      // played on (Live's Audio Unit, 28 November 2026). So it goes with the first table said after it, as the web's
      // job comes once its table has it; one is said after every start (offline.rs a_table_is_said_after_every_run…).
      const job = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength).getInt32(0, true);
      const resolve = this.#runs.shift();
      if (resolve && job < 0) resolve(job);
      else if (resolve) this.#started.push(() => resolve(job));
    } else if (kind === PLUGIN_SAYS.armed) {
      // a run the plugin started itself, as its host began to play: an armed buffer's (instance.h SP_SAYS_ARMED)
      const said = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
      this.#t0 ??= this.clockNow();
      this.#on.armed?.(said.getInt32(0, true), said.getInt32(4, true));
    } else if (kind === PLUGIN_SAYS.table) {
      this.#table = new Float64Array(bytes.slice().buffer);   // a copy, aligned for doubles
      for (const handOver of this.#started.splice(0)) handOver();
      this.#report();
    } else if (kind === PLUGIN_SAYS.tempo) {
      // the host's tempo, which the plugin's runtime keeps: two doubles, the tempo and whether the host plays
      const said = new Float64Array(bytes.slice().buffer);
      this.linkBpm = said[0];
      this.#on.tempo?.(said[0], said[1] === 1);
    } else if (kind === PLUGIN_SAYS.clock) {
      // the instance's time, and when this page heard it (clockNow)
      this.#clock = { time: new Float64Array(bytes.slice().buffer)[0], heard: performance.now() };
    } else if (kind === PLUGIN_SAYS.owner) {
      // whose a run from before this page is, as the page that started it said (run's label): said ahead of the table
      this.#on.owner?.(new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength).getInt32(0, true), utf8.decode(bytes.subarray(4)));
    } else if (kind === PLUGIN_SAYS.warp) {
      // the global time warp the instance keeps, in ms: said to a page that has just opened
      this.#on.warp?.(new Float64Array(bytes.slice().buffer)[0]);
    }
  }

  // A numbered message, as it was said, or from earlier: a record to the views (from earlier, its line or cue
  // alone), a line to its tab of the System log, what the runtime loaded as the web's runtime says it (on.host)
  #take(kind, body, earlier) {
    if (kind === PLUGIN_SAYS.record) {
      const r = this.#records.read(decode(body));
      if (!r) return;
      if (earlier) this.#on.earlier?.(r);
      else deliver(r, this.perf, this.#on, () => this.clockNow(), (x) => this.at(x));
    } else if (kind === PLUGIN_SAYS.loads) {
      const [address, number, name] = utf8.decode(body).split("\t");
      this.#on.host?.(address, Number(number), name);
    } else {
      const tab = { [PLUGIN_SAYS.engine]: "SuperSonic", [PLUGIN_SAYS.runtime]: "Runtime" }[kind] ?? "Host";
      this.#on.note?.(utf8.decode(body), tab);
    }
  }

  #report() {
    const s = this.status();
    const key = JSON.stringify(s);
    if (key === this.#lastStatus) return;
    this.#lastStatus = key;
    this.#on.status?.(s);
  }

  /** Runs a program as a new job in the plugin; the job id. `label` (text) says whose the run is: the instance
   *  keeps it and says it to a page that opens later (on.owner). */
  async run(code, { group = 0, label = undefined } = {}) {
    this.#t0 ??= this.clockNow();
    const job = await new Promise((resolve) => {
      this.#runs.push(resolve);
      this.#plugin.post({ t: "run", code, group, label });
    });
    if (job < 0) throw new Error("the program did not start");
    if (!this.running) { this.running = true; this.#on.state?.(true); }
    return job;
  }

  status() { return statusFrom(this.#table, this.#records); }

  takePerf() {
    const p = this.perf;
    this.perf = freshPerf();
    return p;
  }

  engineMetrics() { return null; }
  get audioContext() { return null; }
  runtimeHeapBytes() { return 0; }

  stopJob(job) { this.stopRun(job, 0); }
  stopRun(job, fade = 0) { this.#plugin.post({ t: "stopRun", job, fade }); }
  stopGroup(group, fade = 0) { this.#plugin.post({ t: "stopGroup", group, fade }); }
  groupUnder(group, parent) { this.#plugin.post({ t: "groupUnder", group, parent }); }
  /** Cues from outside a program reach the plugin through its host (not yet). */
  cue() {}

  /** Every job stops where it stands, and what is sounding fades out, as native's Stop. midiAllNotesOff goes to
   *  the plugin, whose sp_instance_stop sends All Notes Off to the host (app/plugin/core/instance.cpp). */
  stop({ midiAllNotesOff = false } = {}) {
    if (this.running) { this.running = false; this.#on.state?.(false); }
    this.#plugin.post({ t: "stop", midiAllNotesOff });
  }

  engineLost() {}
  /** The process table as the plugin last said it: PROCESS_FIELDS.length doubles per row. */
  processTable() { return this.#table; }
  threadName(uid) { return this.#records.thread(uid); }
  nodeName(node) { return this.#records.node(node); }
  /**
   * The instance's time: the audio its host has rendered so far, which stops while the host renders nothing. The
   * plugin says it every twentieth of a second of audio, and between tellings it runs on here, for no longer than
   * the plugin would leave it unsaid. The wall clock only until the plugin has first said it.
   */
  clockNow() {
    if (!this.#clock) return wallNtp();
    return this.#clock.time + Math.min((performance.now() - this.#clock.heard) / 1000, CLOCK_RUNS_ON_SECS);
  }

  /** In a plugin the host's tempo leads: what the page sets is not sent, and the host's comes as on.tempo. */
  setLinkBpm(bpm) { this.linkBpm = clampBpm(bpm); }
  followLinkBpm(bpm) { this.linkBpm = bpm; }
  /** The global time warp, in ms: the plugin's runtime takes it, as the web's worker does. */
  setTimeWarp(ms) { this.#plugin.post({ t: "timeWarp", ms }); }
  /** Volume and Drive: the plugin's runtime takes them, as the web's worker does. */
  setVolume(volume) { this.#plugin.post({ t: "volume", volume }); }
  setDrive(gain) { this.#plugin.post({ t: "drive", gain }); }
  hold() {}

  /** Seconds since the session's first run, for a record's time. */
  at(r) { return r.time - (this.#t0 ?? r.time); }
}
