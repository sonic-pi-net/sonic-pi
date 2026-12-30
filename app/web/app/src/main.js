// SPDX-License-Identifier: AGPL-3.0-or-later
// Sonic Pi for the web: the GUI. Native Sonic Pi v5's themes, highlighting,
// autocomplete, docs and quickstart cards, over the mruby runtime and
// SuperSonic (web/sonic_pi.js).
//
// The web build has no OSC in or out. MIDI comes in through Web MIDI and
// shows as cues. Time is one global timeline every thread shares.
import { showcase, VIEWS as SHOWCASE_VIEWS, dressAsPlugin, fillShown, silentEngine, heardScope } from "./showcase.js";   // first: a showcase's storage and audio context are in place before any other module looks (showcase.js)
import { tr, trc, trn, languages, languageName, LANGUAGE_KEY, SYSTEM, DEFAULT_LANGUAGE } from "./i18n.js";   // second: the language in use is loaded before any module that asks for a text (i18n.js)
import { SUPERSONIC_BASE, SUPERSONIC_VERSION, supersonicVersion, PROCESS_FIELDS, engineWasm, workerSettled, inPlugin, STOP_FADE, synthdefUrl, parseSynthdef } from "./runtime.js";
// the engine's side (sonic_pi.js, and with it SuperSonic): loaded with the runtime (startRuntime), so a page only read
// never fetches it; `sp` is the module once it has arrived, for what runs only with an engine (oscSchedule). A load
// that failed is forgotten, and the next load uses another address (?again=1): Chromium keeps a module's failed fetch
// for the life of the page, and a second import of the same address fails at once, with no request made.
let sp = null, engineModule = null, engineModuleFails = 0;
const needEngineModule = () => {
  const from = `./sonic_pi.js${engineModuleFails ? `?again=${engineModuleFails}` : ""}`;
  return (engineModule ??= import(from).then((m) => (sp = m), (e) => { engineModule = null; engineModuleFails += 1; throw e; }));
};
import { cardRings } from "./ui/card.js";
import { createCodeKeyboard } from "./keyboard.js";
import * as theme from "./theme.js";
import { newLevels, stepLevels, drawLevels, windowPeaks, toDb, faderAt, gainAt, PRE_LIMITER_TAP } from "./levels.js";
import { FLASH_BRIGHTNESS, FLASH_FADE } from "./flash.js";
import { createDueQueue } from "./due-queue.js";
import { LoopScopeState, sayHeard, drawLoopScope, SWEEP_WINDOW, SWEEP_SEARCH } from "./loopscope.js";
import { Scope } from "./scope.js";
import { CompletionAPI, synthAt } from "./completion/api.js";
import { createEditor, NUM_BUFFERS, STARTER, FORMER_STARTERS, LOG_SMALLER } from "./editor.js";
import { LOOK_TRAIL } from "./look-fade.js";
import { dragInsert } from "./drop-preview.js";
import { createWorkspace, NAME_MAX, DESCRIPTION_MAX } from "./workspace.js";
import { createBufferTabs } from "./buffer-tabs.js";
import { createSetsView } from "./sets-view.js";
import { animateWhileShown } from "./ui/shown.js";
import { showWelcome } from "./welcome.js";
import { isSet } from "./set-bundle.js";
import { createDocs, createInstrument } from "./docs.js";
import { createDeck, wrapped } from "./ui/deck.js";
import { pageFromMeta, pageFromSynthdef } from "./synth-meta.js";
import { createQuickstart } from "./quickstart.js";
import { createInsight, threadLabel } from "./insight.js";
import { versionLine, sonicPiVersion, buildName, targetVersion, targetKind } from "./versions.js";
import { loopName } from "./loop-name.js";
import { runPrefix as prefixFor, onBeatByDefault } from "./run-prefix.js";
import { lookWithout } from "./look-spans.js";
import { gamepadSection, padsFromCue, DEVICES_CUE } from "./gamepad-prefs.js";
import { createFlightRecorder } from "./flight.js";
import { createAudioTrail, trailText } from "./audio-trail.js";
import { createLogs, oscText } from "./logs.js";
import { createShortcuts, DEF, MODES, parseChord } from "./shortcuts.js";
import { createShortcutEditor } from "./shortcuts-ui.js";
import { createPageBar } from "./ui/pagebar.js";
import { installTooltips, placeTip } from "./tooltip.js";
import { encodeCode, encodeDigits, decodeCode, loadShareCodec } from "./share.js";
import { createShareMenu } from "./share-menu.js";
import { saveFile, filePicker } from "./file-dialogs.js";
import { createScreenAwake } from "./screen-awake.js";
import { createInfo } from "./info.js";
import { themedIcon } from "./themed-icon.js";
import { announce, Announcement, setSpeakTransport } from "./announce.js";
import { origin, deepActive, shadowFor, shadowPane, eachShadowRoot } from "./shadow.js";
import { pinched, visiblePage } from "./visible.js";
import { lineWindow, WINDOW } from "./line-window.js";
import { createLoadingStop } from "./loading-stop.js";
import { icon } from "./icons.js";
import { createAlive } from "./alive-lines.js";
import { explainRecord, makeKnown } from "./friendly.js";
import { createLicenceGate } from "./licence.js";
import { createResizeGrip } from "./plugin-grip.js";
import { placeOf, placeKept, keepPlace } from "./place.js";
import { BUFFERS_GROUP, BUFFER_GROUP, CARDS_GROUP, bufferRuns, cardRuns, scopesDue } from "./run-owners.js";
import { keptCards, readLabel } from "./ui/deck.js";
import { layoutOf } from "./metrics-layout.js";

const $ = (id) => document.getElementById(id);
const store = {
  get: (k, d = null) => { try { const v = localStorage.getItem(k); return v === null ? d : JSON.parse(v); } catch { return d; } },
  set: (k, v) => { try { localStorage.setItem(k, JSON.stringify(v)); } catch {} },
};
// the window never scrolls (style.css clips it): a browser without clip, scrolled by a scrollIntoView, is put back.
// Not while the page is pinched bigger: an iPhone then scrolls the window to follow the fingers
for (const t of [window, document.body]) t.addEventListener("scroll", () => { if (!pinched() && (document.scrollingElement.scrollTop || document.body.scrollTop)) { document.scrollingElement.scrollTop = 0; document.body.scrollTop = 0; } }, { passive: true });
// native's tooltips, in place of the browser's, for every control with a title (tooltip.js)
const tips = installTooltips(document.body);
eachShadowRoot((root) => tips.watch(root));   // and in the editor's and the panes' shadow roots (shadow.js)
// native's keyboard shortcuts, in the keymap the player picked (shortcuts.js; the keys, at the end); in a plugin its host
// keeps its own commands' keys, and is told which, so it has them without the page seeing them
const keys = createShortcuts({ store, holder: inPlugin ? "plugin" : "browser" });
if (inPlugin) window.__sonicPiPlugin?.post({ t: "hostKeys", keys: keys.hostKeys() });
const json = async (path) => {
  const r = await fetch(path);
  if (!r.ok) throw new Error(`${path}: ${r.status}`);
  return r.json();
};
const el = (tag, cls, text) => {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text != null) e.textContent = text;
  return e;
};

// ── Logs (native's Logs tab): each source says what it did from the moment the page loads ──

// In its shadow root (shadow.js). Hidden until its pane is opened, and again once it is closed (setPanel): what is
// said meanwhile waits in memory and is drawn when the pane shows, so a closed pane adds nothing to the document
// however long a session runs. SuperSonic first, the GUI last: the engine, then what feeds it, then the page (Sam, 13 Dec
// 2026; native's are GUI first).
const logs = createLogs(shadowPane($("logs-pane")), ["SuperSonic", "Host", "Runtime", "GUI"], { shown: false });
// What happened to the audio (audio-trail.js), kept on every page; and what the page before this one kept, when its
// audio would not come back and Restart Sonic Pi reloaded it: its trail and its logs' last lines, shown here
const audioTrail = createAudioTrail();
const beforeRestart = audioTrail.taken();
if (beforeRestart) {
  for (const [name, lines] of Object.entries(beforeRestart.logs ?? {})) {
    logs.add(name, `── before the restart (kept ${beforeRestart.kept}) ──`);
    for (const line of lines) logs.add(name, `  ${line}`);
    logs.add(name, "── this page ──");
  }
  logs.add("Host", `── the audio's trail before the restart: ${JSON.stringify(beforeRestart.state ?? {})} ──`);
  for (const line of beforeRestart.trail ?? []) logs.add("Host", `  ${trailText(line)}`);
}
const describe = (v) => {   // a value as a line of log: a string as is, an error with its stack, anything else as JSON
  if (typeof v === "string") return v;
  if (v instanceof Error) {   // its name and message, then its stack: WebKit's stack leaves the message out
    const stack = v.stack ?? "";
    return v.message && stack.includes(v.message) ? stack : `${v.name}: ${v.message}${stack ? `\n${stack}` : ""}`;
  }
  try { return JSON.stringify(v); } catch { return String(v); }
};
const bytes = (n) => (n >= 1048576 ? `${(n / 1048576).toFixed(1)} MB` : `${Math.round(n / 1024)} KB`);
// the page's console, as native's GUI log: everything it says still goes to the browser's too
for (const [method, prefix] of [["log", ""], ["info", ""], ["debug", ""], ["warn", "warning: "], ["error", "error: "]]) {
  const original = console[method].bind(console);
  console[method] = (...args) => { original(...args); logs.add("GUI", prefix + args.map(describe).join(" ")); };
}
addEventListener("error", (e) => logs.add("GUI", `error: ${e.error ? describe(e.error) : `${e.message} (${e.filename}:${e.lineno})`}`));
addEventListener("unhandledrejection", (e) => logs.add("GUI", `unhandled rejection: ${describe(e.reason)}`));
logs.add("GUI", `page loaded: ${navigator.userAgent}`);
logs.add("Host", `cross-origin isolated: ${self.crossOriginIsolated === true}, ${navigator.hardwareConcurrency ?? "?"} cores`);
document.addEventListener("visibilitychange", () => logs.add("Host", `page ${document.hidden ? "hidden" : "visible"}`));

// ── Data and themes ───────────────────────────────────────────────────────

// The themes first: the page's colours are the one thing it cannot draw without. The rest is fetched the first time
// something needs it, and a page that never does never fetches it: the reference (the docs pane, the quickstart,
// load_example, a page's live synth: needReference) and, with it, the completion (the editor, once it shows:
// needEditorData). Until then the completion offers nothing and a synth's defaults are unknown.
// Two sizes were once written on the page's root, where the theme keeps every variable for the next page's first paint
// (theme.js VARS_KEY, index.html). Each is now on the element that reads it (style.css @property --app-height,
// --drawer-size): a copy kept from before comes off the root here, before the theme keeps its variables again.
for (const was of ["--app-height", "--drawer-size"]) document.documentElement.style.removeProperty(was);
await theme.loadThemes("./");
let lang = { pages: [] }, synths = { pages: [] }, fx = { pages: [] }, samples = { groups: [] }, examples = { groups: [] }, quickstartData = null, support = null;
const ref = {};
const api = new CompletionAPI();
// A plugin's one MIDI port, in and out, is its host's (app/plugin/core/instance.cpp MIDI_PORT): the page is told its name.
const HOST_MIDI_PORT = globalThis.__sonicPiPlugin?.midiPort ?? "";
if (inPlugin && HOST_MIDI_PORT) api.updateMidiOuts([HOST_MIDI_PORT]);
// each synth's documented defaults, for how long a note it plays lasts
const synthOpts = new Map();
// what the docs say exists, for an error's "did you mean" (friendly.js): nothing, until the editor's data is in
let known = makeKnown({});
const once = (what, fn) => { let p = null; return () => (p ??= fn().catch((e) => { p = null; logs.add("Host", `${what} did not load: ${describe(e)}`); throw e; })); };
const needReference = once("the reference", () => Promise.all([
  json("data/reference/lang.json"),
  json("data/reference/synths.json"),
  json("data/reference/fx.json"),
  json("data/reference/samples.json"),
  json("data/reference/examples.json"),
  json("data/reference/quickstart.json"),
  json("data/runtime-support.json").catch(() => null),
]).then((all) => {
  [lang, synths, fx, samples, examples, quickstartData, support] = all;
  Object.assign(ref, { lang, synths, fx, samples, examples, support });
  for (const p of synths.pages) synthOpts.set(p.key, Object.fromEntries((p.opts || []).map((o) => [o.name, o.default])));
}));
const needEditorData = once("the editor's completion", () => Promise.all([json("data/completion.json"), needReference()]).then(([completion]) => {
  api.load(completion, { lang: lang.pages, synths: synths.pages, fx: fx.pages, samples: samples.groups });
  known = makeKnown(completion);
}));
// the docs pane, made once the reference it is made of has arrived; fn is given it
const withDocs = (fn = null) => needReference().then(() => { docs ??= createDocs($("docs-pane"), ref, paneHooks); fn?.(docs); });

// ── Status ────────────────────────────────────────────────────────────────

// The status bar's left end: the engine's state, and over it for a moment a message (toast), as native's
// statusBar()->showMessage(text, 2000) sits over its permanent widgets and then gives them back
let engineShown = { text: tr("loading"), err: false }, messageTimer = null;
const paintEngine = () => { $("status-engine").textContent = engineShown.text; $("status-engine").classList.toggle("err", engineShown.err); };
const setEngineStatus = (text, err = false) => {
  engineShown = { text, err };
  if (err || !messageTimer) { clearTimeout(messageTimer); messageTimer = null; paintEngine(); }   // a problem shows at once, over a message
  logs.add("Host", err ? `error: ${text}` : text);
  if (err) announce(text, true, Announcement.Error);
};
// native's showStatusAndAnnounce: a screen reader hears what the status bar would say, once Sonic Pi is up
let bootAnnouncementsReady = false;
const status = (text, assertive = false) => { if (bootAnnouncementsReady) announce(text, assertive); };
const versions = { runtime: null };
// what this build is made of: the Info overlay says (native's λ), the status bar does not
// The status bar line: "Sonic Pi 6 · Web", or "Sonic Pi 6.0 · VST" in a plugin (versions.js). The full version
// goes in About, as the build's name ("plugin-v6.0.0"). The version is this build's own: the build injects the
// web's (package.json's) and the date and commit it was built from as __SONIC_PI_VERSIONS__
// (scripts/lib/versions.mjs); a plugin's comes from bridge.js.
const PLUGIN_FORMAT = inPlugin ? (globalThis.__sonicPiPlugin?.format ?? "VST") : "";
const OWN_VERSION = inPlugin ? (globalThis.__sonicPiPlugin?.version ?? "?") : __SONIC_PI_VERSIONS__.version;
const SONIC_PI = sonicPiVersion(OWN_VERSION, PLUGIN_FORMAT);
const BUILD_NAME = buildName(OWN_VERSION, PLUGIN_FORMAT);
const VERSION_LINE = versionLine(OWN_VERSION, PLUGIN_FORMAT);
const TARGET_VERSION = targetVersion(PLUGIN_FORMAT, __SONIC_PI_VERSIONS__.build);
$("status-version").textContent = VERSION_LINE;   // build-site.mjs already wrote the web line into the HTML; this also covers the VST
// In a plugin: a corner to drag for its size, for a host that gives its window no handles (plugin-grip.js)
if (inPlugin && window.__sonicPiPlugin) { document.body.classList.add("in-plugin"); createResizeGrip({ plugin: window.__sonicPiPlugin, document }); }
// In a plugin: its licence. Unlicensed, a screen over the page asks for one (licence.js; the plugin itself runs no code
// until it has one); licensed, the About card says whose it is, with the versions. Not on the page itself: the page
// is on show when its player performs or records, and their name is not everyone's to read.
if (inPlugin && window.__sonicPiPlugin) createLicenceGate({
  plugin: window.__sonicPiPlugin, document, logo: typeof __SONIC_PI_LOGO__ === "string" ? __SONIC_PI_LOGO__ : "",
  onStanding: (standing) => {
    document.body.classList.toggle("unlicensed", !standing.licensed);
    $("about-licence").hidden = !standing.licensed;
    $("about-v-licensee").textContent = standing.licensed ? standing.name : "";
  },
});
$("about-v-language").textContent = SONIC_PI;
$("about-v-build").textContent = BUILD_NAME;
$("about-l-target").textContent = targetKind(PLUGIN_FORMAT);
$("about-v-target").textContent = TARGET_VERSION;
$("about-close").innerHTML = icon("x");   // the shortcuts' close (shortcuts-ui.js)
const paintVersions = () => { $("info-versions").textContent = VERSION_LINE; };
paintVersions();
supersonicVersion().then(paintVersions, () => {});   // the local build's version.json (unreadable: the engine's boot says so)

// ── Sound: the runtime loads now, the engine boots on the first gesture ───

let session = null;
let booting = null;
let engineRef = null;    // the engine itself: the inline scopes read the loop taps out of its shared memory
let pluginPads = null;   // in a plugin: the controllers' names as the runtime last cued them ("/gamepad/devices"), null before any
const jobBuffer = new Map(); // job → the buffer it ran from
const programs = new Map();  // job → what it ran, for flight reports
// The runtime's worker and its wasm (1.7 MB, compiled on arrival): started when the editor shows or something is about
// to play (a card pointed at, touched or focused on a page of the site), so a page that is only read never loads it.
// A load that failed (its server not reached) stays failed, so a pointer moving over the cards does not start a load
// at every move. A Run, or the editor shown again, calls with `again`: the failed load is forgotten, its worker with
// it, and the runtime loads from the start.
let runtimeReady = null, runtimeFailed = false;
// The runtime's worker, started at once: its module and its wasm on their way while sonic_pi.js (and SuperSonic's
// client with it) is still arriving, not after. `alive` resolves true once the worker's module runs (live-worker.js
// says so first thing), false if it cannot: the engine hands its egress only to a worker that is there to take it.
let liveWorker;
const silentShowcase = !!showcase && !showcase.loud;   // no engine and no audio context: showcase.js silentEngine
function startWorker() {
  if (liveWorker !== undefined) return liveWorker;
  liveWorker = null;
  // in a plugin the runtime is the plugin's; a silent showcase's runs on the page, beside its stand-in engine
  if (inPlugin || silentShowcase || typeof Worker !== "function") return null;
  try {
    const worker = new Worker(new URL("live-worker.js", location.href), { type: "module", name: "sonic-pi runtime" });
    const alive = new Promise((ok) => {
      worker.addEventListener("message", ({ data }) => { if (data?.type === "alive") ok(true); });
      worker.addEventListener("error", () => ok(false));
    });
    liveWorker = { worker, alive, settled: workerSettled(worker) };   // its ready, heard from now (loadLiveRuntime)
  } catch { /* no module workers: the runtime runs on the page (loadLiveRuntime) */ }
  return liveWorker;
}
const startRuntime = ({ again = false } = {}) => {
  if (again && runtimeFailed) {
    runtimeFailed = false;
    runtimeReady = null;
    liveWorker?.worker.terminate();
    liveWorker = undefined;
  }
  return (runtimeReady ??= loadRuntime());
};
const loadRuntime = () => (() => {
  if (!silentShowcase) engineWasm();   // the engine's wasm too: whatever starts the runtime is a sign that sound is wanted
  const w = startWorker();
  return needEngineModule().then((m) => m.loadLiveRuntime("./", { worker: w?.worker ?? null, settled: w?.settled ?? null, onPage: silentShowcase }));
})().then((r) => {
  versions.runtime = r.version;
  logs.add("Runtime", `mruby runtime ${r.version} loaded, ${r.worker ? "in a worker of its own" : "on the page"}`);
  paintVersions();
  // Ready only over the first "loading": the runtime loads beside the engine (ensureSession), and once the engine
  // has said booting, running or failed, that is what the status shows. A runtime that finished after a failed boot
  // said ready over the error, and a screen reader heard it too.
  if (engineShown.text === tr("loading")) {
    setEngineStatus(tr("ready"));
    announce(tr("Sonic Pi is ready"));
  }
  bootAnnouncementsReady = true;
  return r;
}).catch((e) => {
  runtimeFailed = true;
  setEngineStatus(tr("Error - the runtime could not load"), true);
  logs.add("Runtime", `error: ${describe(e)}`);
  showError({ class: "RuntimeLoadError", message: String(e.message ?? e) });
  throw e;
});
// the editor showing: its runtime, and its completion, on their way (again, if they did not load the last time)
const wakeEditor = () => { startRuntime({ again: true }).catch(() => {}); needEditorData().catch(() => {}); };

const scopeBox = $("scope-container");
const heard = showcase?.heard ? heardScope(showcase.heard) : null;   // what a silent showcase's scope shows
const scope = new Scope($("scope-canvas"), { mode: !showcase && window.matchMedia("(max-width: 760px)").matches ? "wave" : "bars", ...store.get("sp-scope", {}) });   // a phone's band is a wave: bars at that height read as dashes. A showcase is always bars: a narrow one shows no scope, and it may be widened after it has opened

// what SuperSonic says, from before it boots
function listenEngine(engine) {
  const on = (event, fn) => engine.on?.(event, fn);
  logOsc(engine);   // the Debug pane's OSC logs, from the boot on (oscLogs)
  // In the plugin the engine's lines come from the plugin (PluginSession's notes, under this tab), with the lines
  // from before the editor opened. The engine's 'debug' events carry the same lines, so they are not added there.
  if (!inPlugin) on("debug", (m) => logs.add("SuperSonic", String(m?.text ?? "").replace(/\n$/, "")));
  on("error", (e) => logs.add("SuperSonic", `error: ${describe(e)}`));
  on("shutdown", () => logs.add("SuperSonic", "shutting down"));
  on("reload:start", () => logs.add("SuperSonic", "reloading"));
  on("reload:complete", (d) => logs.add("SuperSonic", `reloaded${d?.success === false ? `: failed${d?.error ? ` (${describe(d.error)})` : ""}` : ""}`));
  on("audiocontext:statechange", (d) => audioTrail.note("context", { state: d?.state }));
  on("statechange", (d) => audioTrail.note("engine", { state: d?.state, previous: d?.previous, reason: d?.reason, ...(d?.error ? { error: describe(d.error) } : {}) }));
  on("reload:start", () => { audioTrail.note("reload", { context: engine.audioContext?.state ?? null, ours: engine.audioContext === audioContext }); watchReload(engine); });
  on("reload:complete", (d) => audioTrail.note("reloaded", { success: d?.success !== false, ...(d?.error ? { error: describe(d.error) } : {}), context: engine.audioContext?.state ?? null }));
  on("resumed", () => audioTrail.note("resumed"));
  on("error", (e) => audioTrail.note("error", { error: describe(e) }));
  on("ready", (d) => logs.add("Host", `SuperSonic ready: ${describe(d?.bootStats ?? {})}`));
  on("audiocontext:statechange", (d) => logs.add("Host", `audio context ${d?.state}`));
  on("audiocontext:interrupted", () => logs.add("Host", "audio context interrupted"));
  // The browser can suspend the audio context (a backgrounded tab, an iOS
  // interruption) or take the worklet away altogether. Recovery is SuperSonic's
  // recover(): a resume if the worklet still answers, else a reload — the
  // worklet and engine made again, its synthdefs and buffers put back. It
  // needs a gesture, so the status says so and the next tap or key does it.
  on("audiocontext:suspended", () => audioLost("suspended"));
  on("audiocontext:interrupted", () => audioLost("interrupted"));
  on("audiocontext:statechange", (d) => { if (d?.state === "running") audioBack(); });
  on("audiocontext:resumed", audioBack);
  on("resumed", audioBack);
  on("reload:start", audioReloading);
  on("reload:complete", (d) => { if (d?.success !== false) audioReloaded(); else audioBroken(); });
  on("loading:start", (d) => { logs.add("Host", `loading ${d?.type} ${d?.name}`); if (d?.type !== "wasm") loadingStop?.begin(`${d?.type}:${d?.name}`, loadWeight(d)); });
  on("loading:complete", (d) => { logs.add("Host", `loaded ${d?.type} ${d?.name}${d?.size ? ` (${bytes(d.size)})` : ""}`); loadingStop?.end(`${d?.type}:${d?.name}`); });
  on("buffer:pool:grown", (d) => logs.add("Host", `buffer pool grew to ${bytes(d?.totalCapacity ?? 0)}`));
}

// ── Recovery: the audio context suspended, or the worklet gone ───────────
// Only a tap may start a browser's audio again (iOS: a call, another app, the tab away). So the page asks for one, on
// a card over everything, and that tap is the recovery: SuperSonic's recover(), inside it — a resume if the worklet
// still answers, else a reload. One way back, asked for plainly: a tap or key meant for the code is never taken as a
// resume. What the engine itself does on the page's lifecycle is Clockwork's (pageLifecycle, bootEngine).
const RESUME_LABEL = globalThis.matchMedia?.("(pointer: coarse)").matches ? tr("Tap to resume") : tr("Resume audio");
$("resume-go").textContent = RESUME_LABEL;
const resumeCard = {
  why: "",
  broken: false,   // a recovery that failed outright: the engine is gone, and starting the page again is the way back
  show(why, { broken = false } = {}) {
    this.why = why;
    this.broken = broken;
    $("resume-why").textContent = why;
    $("resume-title").textContent = broken ? tr("Audio stopped") : tr("Audio paused");
    $("resume-go").textContent = broken ? tr("Restart Sonic Pi") : RESUME_LABEL;
    $("resume-go").disabled = false;
    if ($("resume-overlay").hidden) {
      $("resume-overlay").hidden = false;
      document.body.classList.add("audio-paused");   // the editor's popups stay under the card (style.css)
      $("resume-go").focus({ preventScroll: true });
      setEngineStatus(tr("audio paused: tap to resume"), true);
      logs.add("Host", `audio paused (${why}): asking for a tap`);
    }
  },
  hide() {
    if ($("resume-overlay").hidden) return;
    $("resume-overlay").hidden = true;
    document.body.classList.remove("audio-paused");
    setEngineStatus(tr("ready"));
  },
  get shown() { return !$("resume-overlay").hidden; },
};
$("resume-go").addEventListener("click", async () => {
  if (resumeCard.broken) { keepAudioTrail("restart"); location.reload(); return; }   // the buffers are kept (the editor's store): the page comes back as it was
  if (!engineRef) return resumeCard.hide();
  const go = $("resume-go");
  go.disabled = true;
  go.textContent = tr("Resuming…");
  const t0 = performance.now();
  audioTrail.note("tap", audioState());
  recovering = true;   // the card stays until the recovery has finished, whatever the context says on the way (audioBack)
  const ok = await engineRef.recover().catch((e) => { logs.add("Host", `recovery failed: ${describe(e)}`); audioTrail.note("recover threw", { error: describe(e) }); return false; })
    .finally(() => { recovering = false; });
  audioTrail.note("tapped", { ok, ms: Math.round(performance.now() - t0), ...audioState() });
  logs.add("Host", `resume on a tap: ${ok ? "sound back" : "failed"} (${Math.round(performance.now() - t0)} ms; ${JSON.stringify(audioState())})`);
  if (ok && engineRef.audioContext?.state === "running") audioBack();
  else if (engineRef.getEngineState?.() === "error" || engineRef.audioContext?.state === "closed") audioBroken();
  else resumeCard.show(tr("The audio did not come back yet. Try again."));
});
// A recovery under way (the tap on the card): the card stays up, saying Resuming…, until it has finished. The context
// can say it is running long before the audio is (iOS, after an interruption: running, and nothing rendering), and
// a card put away then has the player pressing Run into an engine still being rebuilt, or one that never comes back.
let recovering = false;
function audioLost(how) {
  if (!engineRef) return;
  audioTrail.note("lost", { how, ...audioState() });
  if (recovering) return;   // the tap's own answer says what comes next
  resumeCard.show(how === "interrupted" ? tr("Another app or a call took the audio.")
    : how === "stopped" ? tr("The browser stopped Sonic Pi's audio.")
    : tr("The browser paused Sonic Pi's audio."));
}
// A reload that failed (Clockwork took down what it built): nothing left to resume. Starting the page again is the
// way back, and says so rather than offering a tap that cannot work.
function audioBroken() {
  audioTrail.note("broken", audioState());
  resumeCard.show(tr("Audio systems restarted."), { broken: true });
  keepAudioTrail("broken");   // Restart Sonic Pi reloads the page: what led here goes with it, to the page after
}
// A reload the tap's recovery asked for: the quick resume failed, so our context is past saving, and the engine moves
// to one Clockwork's recover() made in the tap. Ours is closed, as the engine's own would be: iOS, after an
// interruption, lets no new context render while the dead one is still open (a phone's flight reports, 2026-09-28:
// with ours left open the new one never started; closed, the audio was back a second after the tap). Clockwork leaves a
// context the host made to the host. And the reload is watched for the trail: the context it leaves and the one it
// moves to, each's state and clock, every half second until it ends.
function watchReload(engine) {
  const old = engine.audioContext, t0 = performance.now();
  if (recovering && old && old === audioContext) {
    audioTrail.note("closing ours", { state: old.state, clock: Math.round(old.currentTime * 1000) / 1000 });
    old.close().then(() => audioTrail.note("closed ours"), (e) => audioTrail.note("closing ours failed", { error: describe(e) }));
    audioContext = null;
  }
  const look = () => {
    const now = engine.audioContext, t = (c) => (c ? Math.round(c.currentTime * 1000) / 1000 : null);
    audioTrail.note("reloading", { ms: Math.round(performance.now() - t0), engine: engine.getEngineState?.() ?? null, moved: !!now && now !== old,
      now: now?.state ?? null, nowTime: t(now), old: old?.state ?? null, oldTime: t(old), processed: engine.getMetricsArray?.()?.[0] ?? null });
    if (engine.getEngineState?.() === "restarting" && performance.now() - t0 < 20000) setTimeout(look, 500);
  };
  setTimeout(look, 250);
}
// The audio as it stands, for the trail: the context's state and clock, the engine's state, and its audio thread's
// process count (moving on, it is running)
function audioState() {
  const ac = engineRef?.audioContext;
  return {
    context: ac?.state ?? null,
    contextTime: ac ? Math.round(ac.currentTime * 1000) / 1000 : null,
    engine: engineRef?.getEngineState?.() ?? null,
    processed: engineRef?.getMetricsArray?.()?.[0] ?? null,
    visible: document.visibilityState,
  };
}
// What the page after this one takes (audio-trail.js): the trail, the logs' last lines, and where the audio stands.
// Kept again as the page goes (pagehide), with the last lines, under the reason it was first kept for
let keptFor = null;
function keepAudioTrail(why) {
  keptFor ??= why;
  why = keptFor;
  audioTrail.keep({ why, state: { ...audioState(), userAgent: navigator.userAgent }, logs: Object.fromEntries(["Host", "SuperSonic", "Runtime", "GUI"].map((n) => [n, logs.recent(n, 150)])) });
}
function audioBack() {
  if (recovering) return;   // the context running is not yet the audio back: the tap's recovery says when it is
  resumeCard.hide();
  if (restartToSay) sayRestarted();   // a reload that came back suspended, now resumed
}
// The engine is reloading: everything that was playing went with the old
// worklet, and the runtime must not keep scheduling into the one being built
// (each sound would be refused, its groups gone), so a Stop now, and the runtime
// told that its studio went too: the next Run makes it again. Nothing is played again
// by itself once the audio is back: a Run starts the code from its beginning, not
// where it was, and that is the player's to ask for; the page says so (sayRestarted).
let audioRestarted = false;
let restartToSay = false;   // the engine was rebuilt: once the audio is back, the page says to press Run
function audioReloading() {
  restartToSay = true;
  stop();
  session?.engineLost();
  setEngineStatus(tr("audio restarting…"), true);
}
// The engine reloaded. Its own state came back through restoreClientState
// (synthdefs, buffers, the piano table); the shared memory and the worker's
// channel into it survive a reload, and the scopes read the engine, not its
// node. What is the page's: live_audio's input went into the old worklet
// node, so it goes into the new one.
function audioReloaded() {
  audioIn.reconnect();
  if (recovering) return;   // a reload the tap's recovery asked for: its answer puts the card away, or not
  // a context made without a gesture (iOS) starts suspended and says nothing: the card asks for the tap
  if (engineRef.audioContext?.state !== "running") { audioLost("suspended"); return; }
  resumeCard.hide();
  sayRestarted();
}
// The audio back after the engine was rebuilt: the status just says ready, the toast says what happened
function sayRestarted() {
  restartToSay = false;
  audioRestarted = true;
  setEngineStatus(tr("ready"));
  toast(tr("Welcome back!"), true);
  logs.add("Host", "audio restarted: press Run to play again");
}
// Back to the tab: if the context says running but the audio thread has stopped counting (the worklet gone, with no
// state change to tell of it), the card asks for the tap that recovers it. Nothing is started here: without a tap it
// would be refused, or build a context born suspended.
document.addEventListener("visibilitychange", async () => {
  audioTrail.note(document.hidden ? "hidden" : "shown", engineRef ? audioState() : {});
  if (document.hidden || !engineRef || resumeCard.shown || inPlugin) return;
  if (engineRef.audioContext && engineRef.audioContext.state !== "running") { audioLost(engineRef.audioContext.state); return; }
  const alive = await audioThreadAlive();
  audioTrail.note("thread check", { alive, ...audioState() });
  if (!alive) { logs.add("Host", "back to the tab: the audio thread has stopped"); audioLost("stopped"); }
});
// Back from the browser's back/forward cache: the engine was shut down when the page went (Clockwork's pagehide, so
// nothing plays on with no page), and this page's session is built on it. The page starts again: the buffers are
// kept, and the next tap boots the sound as a first visit's does.
// the page going (a reload by hand, the tab closed) while a card says the audio has gone: what led there goes too
window.addEventListener("pagehide", () => { audioTrail.note("pagehide"); if (resumeCard.shown) keepAudioTrail("pagehide"); });
window.addEventListener("pageshow", (e) => {
  if (e.persisted) audioTrail.note("pageshow", { persisted: true });
  if (e.persisted && engineRef?.getEngineState?.() === "stopped") location.reload();
});
/** Whether the engine's audio thread is running: its process count (Clockwork's metrics, slot 0) moving on. */
async function audioThreadAlive() {
  const count = () => engineRef?.getMetricsArray?.()?.[0] ?? null;
  const a = count();
  if (a == null || engineRef.audioContext?.state !== "running") return engineRef?.audioContext?.state === "running";
  await new Promise((r) => setTimeout(r, 250));
  const b = count();
  return b == null || b !== a;
}

// live_audio's input: the browser's microphone or line in, asked for the first time a program wants it
// (Scheduler#record_audio_in: how many channels, from input 1), with the browser's voice processing off, as a sound
// card's input is. Mono sources are spread across both of the engine's two inputs (live_audio's stereo: reads 1 and 2).
const audioIn = (() => {
  let stream = null, source = null, spread = null, asking = null, refused = false;
  const connect = () => {
    const engine = engineRef, ac = engine?.audioContext ?? engine?.node?.context;
    if (!stream || !ac || !engine.node) return;
    if (source?.context !== ac) {
      source?.disconnect(); spread?.disconnect();
      source = ac.createMediaStreamSource(stream);
      spread = new GainNode(ac, { channelCount: 2, channelCountMode: "explicit", channelInterpretation: "speakers" });
      source.connect(spread);
    }
    spread.disconnect();
    spread.connect(engine.node.input ?? engine.node);   // the engine's node is a wrapper: its input is the worklet itself
  };
  return {
    want(channels) {
      if (stream) return connect();
      if (asking || refused) return;
      asking = navigator.mediaDevices?.getUserMedia?.({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false, channelCount: { ideal: Math.max(2, channels) } } })
        ?.then((s) => {
          stream = s;
          const t = s.getAudioTracks()[0], set = t?.getSettings?.() ?? {};
          const ac = engineRef?.audioContext ?? engineRef?.node?.context;
          const ms = (x) => (x == null ? "?" : `${Math.round(x * 1000)} ms`);
          // where the time goes: the browser's own input and output buffering (the engine adds none: it reads the
          // input in the same 128-frame block it plays), and whether the device's rate differs from the engine's
          logs.add("Host", `live audio: ${t?.label || "input"} (${set.channelCount ?? "?"} ch, ${set.sampleRate ?? "?"} Hz, input latency ${ms(set.latency)}); ` +
            `engine ${ac?.sampleRate ?? "?"} Hz, base latency ${ms(ac?.baseLatency)}, output latency ${ms(ac?.outputLatency)}`);
          connect();
        })
        .catch((e) => {
          refused = true;   // not asked again this session: the browser remembers a refusal, and a prompt a loop repeats is noise
          showError({ class: "LiveAudioError", message: tr("live_audio: %1", e?.name === "NotAllowedError" ? tr("the browser was not allowed to use the microphone. Allow it in the site's settings (the address bar), then reload") : e?.name === "NotFoundError" ? tr("no microphone or audio input was found") : tr("the audio input could not be opened: %1", describe(e))) });
        })
        .finally(() => { asking = null; });
      if (!asking) showError({ class: "LiveAudioError", message: tr("live_audio: this browser gives no access to audio input here (it needs a secure https:// page)") });
    },
    reconnect: connect,
  };
})();

// The audio context, made and started inside the tap that first asks for sound, before anything is awaited: a browser
// (iOS above all) lets audio start only within a gesture, and the engine's code (sonic_pi.js, SuperSonic, the runtime)
// arrives long after the tap has ended. The engine is handed this one (bootEngine's audioContext) rather than making
// its own too late. A tap on a card's Play before the page's script had run made it already (build-site.mjs:
// window.spAudioContext). Its options are the ones SuperSonic's own would have (48 kHz, the latency preference).
let audioContext = null;
function audioInGesture() {
  if (inPlugin) return null;   // the host the plugin is in makes the sound
  if (audioContext?.state === "closed") audioContext = null;
  try { audioContext ??= window.spAudioContext ?? new AudioContext({ latencyHint: lowLatency.on ? 0 : "interactive", sampleRate: 48000 }); }
  catch (e) { logs.add("Host", `no audio context: ${describe(e)}`); return null; }
  if (audioContext.state !== "running") audioContext.resume().catch(() => {});
  return audioContext;
}
// A context made in a press that is not yet a gesture to iOS (a touch's pointerdown: a live synth's key plays on it)
// starts on the lift that follows. Only while the engine boots: after that, sound that stops asks for its tap on the
// resume card, and a tap meant for the code is never taken as one.
for (const type of ["pointerup", "touchend", "click", "keydown"]) addEventListener(type, () => {
  if (booting && !engineRef && audioContext && audioContext.state !== "running") audioContext.resume().catch(() => {});
}, { capture: true, passive: true });

// The bar's stop while a run waits on what it needs (loading-stop.js): the engine and the runtime (a weight of 3 each,
// their megabytes), each synth (small) and each sample (by its size, where SuperSonic knows it). Made with the stop's
// rings, below; a Stop pressed while it loads calls off the run it was loading for (play: stops)
let loadingStop = null, stops = 0;
const loadWeight = (d) => (d?.type === "sample" ? (d.size ? Math.min(3, Math.max(0.4, d.size / 400000)) : 1) : 0.3);

// A tap that heads for the code (Launch Sonic Pi, the Code tab) starts the engine while it is a tap: a browser only
// lets audio start inside a gesture, and by the first Run it has booted, so that Run sounds at once
function warmEngine() { if (!session) ensureSession().catch(() => {}); }
async function ensureSession() {
  if (session) return session;
  if (!silentShowcase) audioInGesture();   // now, in the press, before anything is awaited
  booting ??= (async () => {
    scopeBox.classList.add("booting");
    loadingStop?.begin("engine", 3);
    loadingStop?.begin("runtime", 3);
    setEngineStatus(tr("booting SuperSonic..."));
    status(tr("Starting the audio engine…"));   // native's splash says "Sonic Pi is starting": the first Run's wait is not silence
    // The runtime and the engine start side by side: over a slow link each is seconds of downloads and round trips,
    // and neither needs the other until the engine hands its egress to the runtime's worker (bootEngine), which holds
    // it until its runtime is up (live-worker.js). The engine's wasm is fetched now, beside everything else.
    const wasmBytes = silentShowcase ? null : engineWasm();
    const runtimeP = startRuntime({ again: true });   // first: a runtime that did not load the last time starts with a new worker
    const w = startWorker();
    runtimeP.then(() => loadingStop?.end("runtime"), () => {});   // awaited below, once the engine is up
    const m = await needEngineModule();
    const worker = w && (await w.alive) ? w.worker : null;
    const bytes = await wasmBytes;
    // SuperSonic reserves its shared memory's whole ceiling up front (its area for samples, 768 MB by default, is
    // most of it). A phone's browser gives a page far less, and iOS says "Out of memory" at the reservation
    // — a reload, with the last page's memory not yet let go, the more so. So a phone reserves a slice of that.
    // Said as SuperSonic's own option (maxBufferMemory), which sizes the reservation and tells its sample pool where
    // it ends: given the reservation alone the pool believes it has the default, asks the memory to grow past its
    // ceiling, and the browser's refusal is what a load fails with. A sample that does not fit is refused.
    const phone = window.matchMedia("(max-width: 760px)").matches || (navigator.maxTouchPoints > 1 && /iPhone|iPad|Android/.test(navigator.userAgent));
    const engine = silentShowcase ? silentEngine() : await m.bootEngine({
      ...(bytes ? { wasmBytes: bytes } : {}),   // fetched above, beside the runtime (no bytes: SuperSonic fetches its own)
      ...(audioInGesture() ? { audioContext } : {}),   // the one the press started (above)
      ...(phone ? { maxBufferMemory: 96 * 1024 * 1024 } : {}),
      // a phone's hidden tab is one the system may freeze or kill at any moment: its sound suspends while hidden, and
      // coming back asks for the tap that resumes it (the resume card), rather than playing on with no page to stop it
      ...(phone ? { pageLifecycle: { hidden: "suspend" } } : {}),
      // the smallest output buffer the browser allows, in place of its "interactive" one: less delay, more risk of
      // glitches on a loaded machine
      ...(lowLatency.on ? { audioContextOptions: { latencyHint: 0 } } : {}),
    }, { beforeInit: listenEngine, runtime: worker ? { worker } : null });
    loadingStop?.end("engine");
    const runtime = await runtimeP;
    // the worker's runtime could not load and the page's runs instead: the engine's egress went to a worker with no
    // runtime behind it, so what the engine says back (MIDI in, a controller) does not reach it. Rare; said, not hidden
    if (worker && runtime.worker !== worker) logs.add("Host", "the runtime runs on the page, not in its worker: MIDI and controller input will not arrive");
    const ac = engine.audioContext ?? engine.node?.context;
    const ms = (x) => (x == null ? "?" : `${(x * 1000).toFixed(1)} ms`);
    // outputLatency reads 0 until the audio has run a moment
    if (!silentShowcase) setTimeout(() => logs.add("Host", `audio: ${ac?.sampleRate ?? "?"} Hz, ${lowLatency.on ? "low latency" : "interactive"}; base latency ${ms(ac?.baseLatency)}, output latency ${ms(ac?.outputLatency)}`), 1000);
    groupsDeclared.clear();   // the runtime is new: its groups are told again as they are used
    runLabels.clear(); cardsLive = []; scopesWaiting = [];
    session = sp.createLiveSession(runtime, engine, {
      output, log, error: showError, status: showJobs, state: () => {}, record: onRecord, midi: midiSend,
      host: (address, number, name) => {
        if (address === "/sonic-pi/audio-in") return audioIn.want(number);   // live_audio: the sound card's input, opened on first use
        logs.add("Runtime", { "/sonic-pi/synthdef": `load synthdef ${name}`, "/sonic-pi/sample": `load sample ${name} into buffer ${number}`, "/sonic-pi/sample_free": `free buffer ${number} (${name})` }[address] ?? `${address} ${number} ${name}`);
      },
      fail: (msg) => logs.add("SuperSonic", `/fail ${msg.slice(1).map(describe).join(" ")}`),     // a message the engine refused, as it said it
      note: (text, tab = "Host") => logs.add(tab, text),   // a line from the plugin, under its tab (PluginSession)
      // the plugin's host's tempo, which its runtime keeps, and whether the host plays
      tempo: (bpm, playing) => { hostLeadsTempo(); setLinkBpm(bpm, true); hostTransport(playing); },
      armed: hostRan,   // a run the plugin started as its host began to play: an armed buffer's
      owner: (job, text) => { const label = readLabel(text); if (label) runLabels.set(job, label); },   // a card's run from before this page: the card's again once the table says it is live (showJobs)
      warp: (ms) => { if (Number.isFinite(ms)) linkState.warp = warpInRange(ms); paintWarp(); },   // the time warp the plugin kept while its editor was closed
      // a record from before the page (a plugin's editor opened after it ran): its line in the log, its cue
      earlier: (r) => {
        if (r.kind === "output") output(r); else if (r.kind === "log") log(r); else if (r.kind === "cue") addCue(r.address, r.val, r.t);
        else if (isLoopScope(r)) scopesWaiting.push({ node: r.node, name: loopName(r.name), slot: r.args.scope_num, job: r.job });   // a loop still playing: its scope
      },
      synthMeta: registerSynths,   // a program's own synths (load_synthdef), as the runtime now knows them
      // Which names are Sonic Pi's own. A program's `synth :whoosh` has the preloader ask for `sonic-pi-whoosh`
      // before load_synthdef has said where that synth comes from, and that 404 is expected — only a synth this
      // build ships is worth telling the player about when it will not load.
      builtIn: (name) => (name.startsWith("sonic-pi-fx_")
        ? fx.pages.some((p) => p.key === name.slice("sonic-pi-fx_".length))
        // a synth of the player's own (load_synthdef) is not one of ours, however the docs list it
        : synths.pages.some((p) => p.key === name.slice("sonic-pi-".length) && !p.user)),
    });
    // what the Link strip is set to (START_BPM, or what the player set before the engine booted); a session starts at 60
    if (linkState.bpm !== 60) session.setLinkBpm(linkState.bpm);
    if (linkState.warp) session.setTimeWarp(linkState.warp);
    // and Volume and Drive as the strip has them (the runtime starts at 100% and 100%)
    session.setVolume(volume / 100);
    session.setDrive(drive / 100);
    // a silent showcase has no engine: nothing to read MIDI, a controller or metrics from, and its scope shows a
    // recording of the piece, if the framing page has one (showcase.js heardScope)
    if (heard) scope.attach(heard);
    if (!silentShowcase) {
      engineRef = engine;
      if (debugOn) showDebug(true);   // the Debug pane, open before the engine was: its metrics now
      // the MIDI the player had on last time, now there is a front to hang it on; a plugin's MIDI is its host's (HOST_MIDI_PORT)
      if (!inPlugin && store.get("sp-midi", false)) enableMidi();
      startGamepads();
      scope.attach(engine);
      attachNavScope(engine);
      attachLevels(engine);
    }
    setEngineStatus(tr("running"));
    return session;
  })();
  try {
    return await booting;
  } catch (e) {
    booting = null;
    loadingStop?.cancel();
    setEngineStatus(tr("Error - SuperSonic failed to boot"), true);
    showError({ class: "BootError", message: String(e.message ?? e) });
    return null;
  } finally {
    scopeBox.classList.remove("booting");
  }
}

/** Runs code as its own job; the job id, or null. */
let startingBuffer = null; // the buffer of a run whose head is running now
// job -> the editor's id for the code it ran (editor.js ranCode), for its flashes to follow the edits made since
const jobRan = new Map();
let startingRan = null;
// the length of what a run of a buffer has ahead of its line 1 (runPrefix): a column there counts it (lookAt)
const jobPrefix = new Map();
let startingPrefix = 0;
let lastRun = null;        // { buffer, code, prefix } of the last run started
// Groups (run-owners.js): a buffer's runs are its own group under the buffers', the cards' runs all in the cards'.
const groupsDeclared = new Set();   // told to this session (a new session starts over)
const declareGroup = (s, group, parent) => { if (!groupsDeclared.has(group)) { groupsDeclared.add(group); s.groupUnder(group, parent); } };
// native's "Enable external synths and FX" (Studio preferences): every run starts use_external_synths true, on the
// program's first line, so its line numbers stay its own
const externalSynths = { on: store.get("sp-external-synths", false) };
// native's Safe mode (Synths and FX, on by default): use_arg_checks before every run, so an opt's value out of its range
// is an error; on the web it also makes a sample there is none of an error
const safeMode = { on: store.get("sp-safe-mode", true) };
// The "Send All Notes Off on Stop" setting, on by default, as in the desktop app's Preferences > MIDI. stop() passes it
// to the session only when there is MIDI out: always in the plugin, and on the web once MIDI is enabled.
const midiNotesOffOnStop = () => store.get("sp-midi-notes-off-on-stop", true);
// In a plugin, post the chords bound to Stop and this setting to the plugin. route() in plugin/core/mac.mm calls
// sp_editor_stop when one of those chords is pressed, so Stop works when this page is not responding. Posted again
// when the keymap or the setting changes.
const sendStopKeys = () => window.__sonicPiPlugin?.post({ t: "stopKeys", keys: keys.stopKeys(), midiAllNotesOff: midiNotesOffOnStop() });
if (inPlugin) { sendStopKeys(); keys.onChange(sendStopKeys); }
// the web's own, on by default and apart from Safe mode (native says nothing of it): an opt no synth, FX or sample
// takes is warned of, as the misspelling it most likely is
const unknownOpts = { warn: store.get("sp-warn-unknown-opts", true) };
// native's Logging switches, with its defaults (mainwindow.cpp): a line in the log for each synth and sample, none for
// each cue (the cues pane has them), and the log cleared at each Run. The first two go in every run's prefix.
const logPrefs = { synths: store.get("sp-log-synths", true), cues: store.get("sp-log-cues", false), clearOnRun: store.get("sp-clear-log-on-run", true) };
// On by default: an instrument should be as quick as the browser will allow. Turning it off asks for a larger
// buffer, which is the cure for a machine that crackles under a heavy patch — and nothing at all in Safari, which
// gives its smallest buffer either way.
const lowLatency = { on: store.get("sp-low-latency", true) };   // read at the engine's boot
// "Run on next beat", on by default in a plugin and off on the web: a buffer's run waits for the next beat of
// the session's count, which in a DAW is the DAW's while it plays (run-prefix.js).
const runOnBeat = { on: store.get("sp-run-on-beat", onBeatByDefault({ inPlugin })) };
// What every run opens with, for the player's settings: on line 1, so every line keeps its number. `buffer`: the
// run is a buffer's, and waits for the beat when that is asked for.
const runPrefix = (buffer = false, byTransport = false) => prefixFor({ safe: safeMode.on, warnUnknownOpts: unknownOpts.warn, externalSynths: externalSynths.on, logSynths: logPrefs.synths, logCues: logPrefs.cues, onBeat: runOnBeat.on, buffer, byTransport });
async function play(code, { buffer = null, scopeSlot = null, label = null, group = buffer != null ? BUFFER_GROUP + buffer : scopeSlot != null ? CARDS_GROUP : 0 } = {}) {   // a card's run is the one with a scope slot of its own
  // the code the editor has now, if this is it (a buffer's Run: a card's code is its own), taken before the session
  // is waited for, as the code was
  const ran = buffer != null && buffer === editor.active && code === editor.getCode() ? editor.ranCode() : null;
  const asked = stops;
  document.dispatchEvent(new CustomEvent("sp-run"));   // a showcase out loud on the page gives way to it (site.js mountShowcase)
  loadingStop?.expect();   // this run waits for its first sound: what loads under it holds the comet till then
  const s = await ensureSession();
  if (!s || stops !== asked) return null;   // Stop, pressed while it was starting, calls the run off
  try {
    startingBuffer = buffer;
    startingRan = ran;
    if (buffer != null) declareGroup(s, group, BUFFERS_GROUP);
    const run = scopeSlot != null ? wrapped(code, scopeSlot) : code;   // a card's code runs inside with_fx :scope_out (ui/deck.js wrapped)
    // on line 1, so every line keeps its number (native puts its use_arg_checks on a line of its own); the error card
    // takes the prefix's length off a column on line 1
    const prefix = runPrefix(buffer != null);
    lastRun = { buffer, code, prefix: prefix.length };   // a syntax error names no job: the error card reads the code from here
    startingPrefix = prefix.length;
    const job = await s.run(prefix + run, { group, ...(label && { label: JSON.stringify(label) }) });   // a plugin's card says whose the run is (ui/deck.js)
    jobPrefix.set(job, prefix.length);
    if (jobPrefix.size > 64) jobPrefix.delete(jobPrefix.keys().next().value);
    if (buffer != null) { jobBuffer.set(job, buffer); paintLoopScopes(); }
    if (ran != null) { jobRan.set(job, ran); if (jobRan.size > 64) jobRan.delete(jobRan.keys().next().value); }
    programs.set(job, { job, buffer, code, prefix: prefix.length, started: new Date().toISOString() });
    if (programs.size > 20) programs.delete(programs.keys().next().value);
    refreshJobs();
    return job;
  } catch (e) {
    showError({ class: "RunError", message: String(e.message ?? e) });
    return null;
  } finally {
    startingBuffer = null;
    startingRan = null;
  }
}

// The session reports status only when it changes; a job that ends inside
// its own run (a single play) changes nothing it has reported. Ask directly.
function refreshJobs() {
  if (session) showJobs(session.status());
}
setInterval(refreshJobs, 500);

const realTime = "use_real_time\nuse_debug false\n";
const caretSynth = () => synthAt(editor.getCode(), editor.view.state.selection.main.head);

// ── Live loop scopes ──────────────────────────────────────────────────────
// As native's: every live_loop plays through a scope_out of its own, whose
// stream the page reads out of the engine's shared memory (SuperSonic's
// getScope, in SAB mode) and the editor draws after the loop's header line.
// The fx record says which loop got which slot; its fx_free, or the job
// ending, takes the scope down again.
const loopScopes = new Map();        // fx node → { name, slot, job, buffer, code }
const loopScopePrefs = { show: store.get("sp-loop-scopes", true), scroll: store.get("sp-loop-scope-scroll", false) };
const scopeFrame = (slot, frames) => engineRef?.getScope?.(slot, frames) ?? null;
const isLoopScope = (r) => r.kind === "synth" && r.synth === "sonic-pi-fx_scope_out" && r.node != null && r.args?.scope_num != null && loopName(r.name) != null;
// A plugin's page opened on loops already playing: its instance says each one's scope record again (instance.cpp
// Keep::Scope), ahead of the table. They wait here until a status says their run is going (run-owners.js scopesDue).
let scopesWaiting = [];
const loopScopesNow = () => ({ ...loopScopePrefs, show: loopScopePrefs.show && !motionPrefs.reduce });   // none under Reduce animations
function paintLoopScopes() {
  editor.setLoopScopes(loopScopesNow().show
    ? [...loopScopes.values()].filter((s) => (s.buffer ?? jobBuffer.get(s.code ?? s.job)) === editor.active).map(({ name, slot }) => ({ name, slot }))
    : []);
}
// A loop taken over (another buffer's Run, or a card's) runs on in its thread, but with the code of the run that took
// it: what it records names that run (scheduler.rb Process#code_job), and its scope goes with it, to that run's buffer
// or, for a card's, out of them all. Its job stays the thread's run, whose end takes the scope down.
function followLoop(r) {
  const name = loopName(r.name);
  if (name == null || r.job == null) return;
  let moved = false;
  for (const s of loopScopes.values()) {
    if (s.name !== name || (s.code ?? s.job) === r.job) continue;
    s.code = r.job;
    s.buffer = jobBuffer.get(r.job) ?? startingBuffer;   // as the fx record's: the run's head may not have said its buffer yet
    moved = true;
  }
  if (moved) paintLoopScopes();
}

// Threads held on a sync, marked at the line they wait on (editor.js waitField):
// the status says which threads wait where; the active buffer's lines get a mark
let lastThreads = [], lastWaits = "";
function paintWaits(threads = lastThreads) {
  lastThreads = threads;
  const byLine = new Map();
  for (const t of threads) {
    if (t.state !== "waiting" || !t.line || (jobBuffer.get(t.job) ?? -1) !== editor.active) continue;
    const w = byLine.get(t.line) ?? { line: t.line, key: String(t.on ?? ""), who: [] };
    w.who.push(threadLabel(t.id, t.name));
    byLine.set(t.line, w);
  }
  const list = [...byLine.values()].map((w) => ({ ...w, who: w.who.join(", ") }));
  const key = JSON.stringify(list);
  if (key === lastWaits) return;
  lastWaits = key;
  editor.setWaits(list);
}

const hooks = {
  run: () => run(),
  needData: () => needEditorData(),   // the completion's data, fetched when a list needs it (completion/cm.js whenData)
  webSupport: (name) => support?.why?.[name] ?? null,   // what the web build says of a function it does not have (the completion pane)
  cueValue: (path) => api.cueValue(path),   // what a cue last carried, for the completion pane (a cue has no docs)
  scopeFrame,
  loopScopeScroll: () => loopScopePrefs.scroll,
  stop: () => stop(),
  showDocs: (word, hint) => {
    openDrawer("docs");
    withDocs((d) => { if (!d.showFor(word, hint)) toast(tr("no docs for %1", word)); });
  },
  onBuffer: () => { paintLoopScopes(); paintWaits(); if (shownError) paintFix(); },   // the tabs draw themselves (buffer-tabs.js)
  onCaret: (line, position) => { $("caret-pos").textContent = tr("Line: %1,  Position: %2", line, position); },
  onSetDropped: (text, fileName) => arrive(text, fileName.replace(/\.(rb|txt|sonicpi)$/i, ""), fileName),   // a set dropped on the code opens as a set
  onLinkDropped: (link) => openLink(link),   // a Sonic Pi link dropped on the code opens as the link does
  // the paths of files dropped on the code, and of files still being dragged over it, which only the plugin can give
  // (bridge.js); null in a browser
  droppedPaths: (files) => window.__sonicPiPlugin?.droppedPaths?.(files) ?? null,
  draggedPaths: () => window.__sonicPiPlugin?.dragging ?? null,
  givesPaths: () => typeof window.__sonicPiPlugin?.droppedPaths === "function",
  playNote: (n, { synth, fx } = {}) => {
    if (fx) return play(`${realTime}with_fx :${fx} do\n  synth :prophet, note: ${n}, release: 1.2, cutoff: 90\nend`);   // an FX's keys: a note through it
    const s = synth ?? caretSynth();
    return play(`${realTime}${s ? `use_synth :${s}\n` : ""}play ${n}, release: 0.8`);
  },
  playChord: (notes) => play(`${realTime}play [${notes.join(", ")}], release: 2`),
  playScale: (notes) => play(`${realTime}[${notes.join(", ")}].each do |n|\n  play n, release: 0.4\n  sleep 0.3\nend`),
  // resolved once the sample is in, for the button that plays it to stop saying it is loading (docs.js renderSamples)
  playSample: async (name) => { const job = await play(`${realTime}sample :${name}`); if (job != null) await session?.bridge?.sampleReady?.(name); return job; },
};

// ── Editor and buffers ────────────────────────────────────────────────────

// ── The workspace (workspace.js): every set and its buffers, which shows, what arriving code does ──
// The one place they live: the editor shows a buffer of it, the tabs and the sets draw from it, and it keeps itself in
// the browser's storage. New sets have eight buffers; sets from native, or from before sets had sizes, their ten.
const workspace = createWorkspace({
  storage: { get: (k) => { try { return localStorage.getItem(k); } catch { return null; } }, set: (k, v) => localStorage.setItem(k, v), remove: (k) => { try { localStorage.removeItem(k); } catch {} } },
  starter: showcase?.code ?? STARTER, formerStarters: FORMER_STARTERS, defaultSize: 8,   // a showcase opens holding its piece
  warn: (text) => toast(text, true, 6000),
});
addEventListener("pagehide", () => workspace.flush());   // what was typed in the last moment, kept as the page goes
const editor = createEditor($("editor-mount"), { api, hooks, workspace });

// ── The buffer tabs (buffer-tabs.js), and the sets' chip in them (sets-view.js) ──
// A tap on a pad, or its shortcut: a switch, and with jam on what the mode says (run it, as Run does, layering; exec:
// stop what the buffers are playing, then run; show: only switch). A tap on the pad already showing runs it again.
const JAM_FADE = 0.05;   // seconds an exec's stop takes: a drum pad's cut, without the click
async function stopAndRun() {
  session?.stopGroup(BUFFERS_GROUP, JAM_FADE);   // every buffer's runs (Scheduler#stop_group): the cards play on
  await run();
}
function pickBuffer(i) {
  if (!workspace.showBuffer(i)) return;   // past the set's last buffer
  if (!tabs.jam.on) return;
  if (tabs.jam.mode === "run") run();
  else if (tabs.jam.mode === "exec") stopAndRun();
}
// ── Run with the host's transport (a plugin) ──────────────────────────────
// A buffer can be armed for its host: the host's Play runs every armed buffer of the set showing, on top of whatever
// plays (as Run does), and its Stop stops those buffers' runs. A buffer not armed is run and stopped by hand alone.
// Which are armed is kept with the page's storage, which in a plugin is the host's project: by set, the buffers' numbers.
// The plugin's instance does the running and the stopping (instance.h sp_instance_armed), so they need no editor: the
// page keeps the armed buffers in its storage as the instance reads them, each with its code as it is to run, and
// writes them again whenever a light, a buffer's code, the set or a setting a run opens with changes.
const ARMED_KEY = "sp-daw-armed";   // instance.rs ARMED_KEY
const hostRuns = {
  all: () => store.get("sp-host-runs", {}) ?? {},
  marked() { return (this.all()[workspace.set().id] ?? []).filter((i) => i < workspace.size); },
  has(i) { return this.marked().includes(i); },
  get playing() { return hostPlaying === true; },
  toggle(i) {
    const now = new Set(this.all()[workspace.set().id] ?? []);
    if (!now.delete(i)) now.add(i);
    this.keep([...now]);
  },
  /** Every buffer of the set armed, or none. */
  setAll(on) { this.keep(on ? Array.from({ length: workspace.size }, (_, i) => i) : []); },
  keep(list) {
    store.set("sp-host-runs", { ...this.all(), [workspace.set().id]: list.sort((a, b) => a - b) });
    saveArmed();
    tabs.paint();
    setsView.paint();
  },
};
let armedSaved = "";      // what the instance last had, as it was written
let armedRuns = new Map();   // buffer → { code, prefix } as the instance has it: what a run of its is
function saveArmed() {
  if (!inPlugin) return;
  const prefix = runPrefix(true, true);
  // the buffer showing as it reads now, any other as it was left
  const codeOf = (i) => (i === editor.active ? editor.getCode() : workspace.text(i));
  const list = hostRuns.marked().map((i) => ({ buffer: i, group: BUFFER_GROUP + i, parent: BUFFERS_GROUP, fade: STOP_FADE, code: prefix + codeOf(i) }));
  armedRuns = new Map(list.map((a) => [a.buffer, { code: a.code.slice(prefix.length), prefix: prefix.length }]));
  const text = JSON.stringify(list);
  if (text === armedSaved) return;
  armedSaved = text;
  store.set(ARMED_KEY, list);
}
let armedSoon = 0;
const saveArmedSoon = () => { clearTimeout(armedSoon); armedSoon = setTimeout(saveArmed, 150); };
let hostPlaying = null;   // not yet said: the first word is where the host stands, not a start or a stop
function hostTransport(playing) {
  if (hostPlaying === playing) return;
  hostPlaying = playing;
  tabs.paint();   // the armed buffers' lights, which pulse while the host plays
}
// A run the plugin started as its host began to play: an armed buffer's, known here as one the page ran is (play).
function hostRan(job, buffer) {
  const ran = armedRuns.get(buffer);
  if (job < 0 || !ran) return;
  lastRun = { buffer, code: ran.code, prefix: ran.prefix };
  jobBuffer.set(job, buffer);
  paintLoopScopes();
  programs.set(job, { job, buffer, code: ran.code, prefix: ran.prefix, started: new Date().toISOString() });
  if (programs.size > 20) programs.delete(programs.keys().next().value);
  refreshJobs();
}
const tabs = createBufferTabs({ root: $("buffer-tabs"), workspace, title: (i, synced) => keys.title(synced ? tr("Code buffer %1, synced to the DAW", i) : tr("Code buffer %1", i), `Tab${i}`), onPick: pickBuffer, store, transport: inPlugin ? hostRuns : null });
workspace.subscribe(saveArmedSoon);   // an edit, another buffer shown, another set
saveArmedSoon();                      // and as the page opens: its settings may be newer than what was saved

// native's auto-indent on run (on by default): the buffer is re-indented before it is read
const editorPrefs = { autoIndent: store.get("sp-auto-indent-on-run", true) };
// native's flash settings: the code a sound came from washed as it plays, and how strongly the wash lies
// (settingswidget.cpp; flash.js)
const flashPrefs = { code: store.get("sp-flash-code", true), rings: store.get("sp-flash-glow-code", false),   /* off unless asked for: Sam, 12 Dec 2026 (the earlier key, sp-flash-rings, came on by default and is left behind) */ run: store.get("sp-flash-run", true), brightness: store.get("sp-flash-brightness", FLASH_BRIGHTNESS), fade: store.get("sp-flash-fade", FLASH_FADE.ms),
  bright: store.get("sp-flash-run-bright", true), border: store.get("sp-flash-run-border", true), glow: store.get("sp-flash-run-glow", false),
  look: store.get("sp-flash-look", true),
  lookTrail: store.get("sp-flash-look-trail", LOOK_TRAIL.ms),   // List element trail: how long the element a list's light leaves takes to fade out, ms
  lookInvert: store.get("sp-flash-look-invert", false),   // Invert list elements: a lit element in the text's colour with the ground's letters, not a box round it
  style: store.get("sp-flash-style", "clockwork") };   // Flash style: "clockwork", dashed shapes that tick on each hit and stay lit while their sound or loop goes on; "standard", a plain wash that fades   // the element a written list gives, lit where it is written (lookAt)
theme.setFlashBrightness(flashPrefs.brightness);
editor.setFlashFade(flashPrefs.fade);
editor.setRunFlash(flashPrefs);
const applyFlashStyle = () => $("editor-mount").classList.toggle("flash-standard", flashPrefs.style === "standard");   // how each style looks is the stylesheet's
applyFlashStyle();
editor.setLookTrail(flashPrefs.lookTrail);
theme.onChange(() => editor.lookColoursChanged());   // an inverted list element's ground is the colour it is written in
$("editor-mount").classList.toggle("look-invert", flashPrefs.lookInvert);
editor.setFlashGlow(flashPrefs.rings);   // the hit's glow round a lit shape (flash-fade.js)
// native's Accessibility menu: "Speak Run and Stop" (announce.js) and "Reduce Animations"
const a11yPrefs = { speakTransport: store.get("sp-speak-transport", true) };
setSpeakTransport(a11yPrefs.speakTransport);
const reduceMotionMedia = window.matchMedia("(prefers-reduced-motion: reduce)");
const motionPrefs = { reduce: store.get("sp-reduce-motion", null) ?? reduceMotionMedia.matches };
// Run's flash on a card's code (ui/card.js kick), as on the editor's: its look (run-kick.js), none under Reduce animations
const cardRunFlash = () => (motionPrefs.reduce || !flashPrefs.run ? null : { border: flashPrefs.border, glow: flashPrefs.glow, plain: !flashPrefs.bright });   // Flash code on run, off: none
// stills the scope (native's reduce_motion leaves it paused) and the run and line flashes, and puts away the live
// loops' scopes and the bar's; style.css stops the rest
function setReduceMotion(on, chosen = false) {
  motionPrefs.reduce = on;
  if (chosen) store.set("sp-reduce-motion", on);
  document.body.classList.toggle("reduce-motion", on);
  scope.paused = on;
  paintLoopScopes();
}
setReduceMotion(motionPrefs.reduce);
reduceMotionMedia.addEventListener("change", (e) => { if (store.get("sp-reduce-motion", null) == null) setReduceMotion(e.matches); });

// the Run button's glyph lights in the accent as a run goes, and fades back: two names for the one flash, so a Run
// straight after another starts it again (as the editor's own kick does)
let runFlashB = false;
function flashRunButton() {
  const b = $("btn-run");
  b.classList.remove("run-flash-a", "run-flash-b");
  b.classList.add((runFlashB = !runFlashB) ? "run-flash-b" : "run-flash-a");
}

async function run() {
  clearError();
  if (logPrefs.clearOnRun) clearLog();   // as native's Run clears its log: the log, not the cues
  if (editorPrefs.autoIndent) editor.command("Align");
  if (!motionPrefs.reduce) { if (flashPrefs.run) editor.flash({ edges: flashPrefs.style === "clockwork" }); flashRunButton(); }   // Flash code on run (the Run button's own flash stays: it says the press was taken)
  announce(tr("Run started"), false, Announcement.Transport);
  const from = logEnd();   // the run's lines come after this
  helpHint?.ran?.();
  const job = await play(editor.getCode(), { buffer: editor.active });
  if (job != null && audioRestarted) { audioRestarted = false; setEngineStatus(tr("running")); }
  if (job != null) announceRun(job, from);
  logs.add("Runtime", job != null ? `run ${job} started from buffer ${editor.active}` : `a run from buffer ${editor.active} did not start`);
}

function stop() {
  helpHint?.stopped?.();
  document.dispatchEvent(new CustomEvent("sp-stop"));   // and whatever else on the page sounds (a showcase out loud)
  stops++;   // a run still waiting for the engine to start does not start (play)
  loadingStop?.cancel();
  insight.stopped(session?.clockNow() ?? null);
  session?.stop({ midiAllNotesOff: midiNotesOffOnStop() && (inPlugin || !!midi) });
  alive.notesOff();   // a held MIDI note's line let go: a stopped run's note-off may never be sent (alive-lines.js)
  loopScopes.clear();
  paintLoopScopes();
  paintWaits([]);
  clearLooks();
  lastJobs = "";
  docs?.jobs([]);
  for (const d of cardDecks()) d.runs([]);
  logInfo("Stopping all runs");
  logs.add("Runtime", "stopped all runs");
  announce(tr("Stopped"), false, Announcement.Transport);
}

$("btn-run").addEventListener("click", run);
$("btn-stop").addEventListener("click", stop);
document.querySelector("#site-nav .sn-stop").addEventListener("click", stop);   // the bar's quiet stop (siteNav is named further down)
// a toggled button tells a screen reader so, as native's checkable actions do: its "on" class, as aria-pressed
for (const b of [$("btn-scope"), $("btn-info"), $("btn-help"), $("btn-prefs"), $("btn-zen"), ...$("drawer-rail").querySelectorAll("[data-drawer]")]) {
  const paint = () => b.setAttribute("aria-pressed", String(b.classList.contains("on")));
  new MutationObserver(paint).observe(b, { attributes: true, attributeFilter: ["class"] });
  paint();
}
$("btn-size-up").addEventListener("click", () => editor.setFontSize(editor.fontSize() + 1));
$("btn-size-down").addEventListener("click", () => editor.setFontSize(editor.fontSize() - 1));
// Run, Stop and the rest are native's shortcuts, wherever the focus is (the keys, at the end)
// Escape, and Emacs's Ctrl-G, put away what is up: the preferences and the error card. Not when the editor's own
// popup has taken the key (its completion, its search): that closes first, and the next press clears the error.
document.addEventListener("keydown", (e) => {
  if (shortcutEditor.isOpen || e.defaultPrevented) return;
  const quit = e.key === "Escape" || (e.ctrlKey && !e.metaKey && !e.altKey && (e.key === "g" || e.key === "G"));
  if (!quit) return;
  if (e.key === "Escape") showPrefs(false);
  if (shownError) clearError();
});

// ── Log, cues, errors ─────────────────────────────────────────────────────

const logBox = $("log"), cueBox = $("cues");
let lastHead = "", lastLine = null;

// A pane's lines live in a buffer; the document holds the window you can see (line-window.js).
const MAX_LOG = 4000;        // lines a pane remembers

// The window is drawn in the box's shadow root (shadow.js: lines arriving as a program plays are out of sight of a
// page-wide watcher's), and the box itself scrolls. An empty pane stays blank.
const panes = new Map();     // box → its pane (line-window.js)
const paneOf = (box) => {
  let pane = panes.get(box);
  if (!pane) panes.set(box, (pane = lineWindow(box, shadowPane(box), { max: MAX_LOG })));
  return pane;
};
let painting = false;

function paintPanes() {
  painting = false;
  for (const pane of panes.values()) pane.take();
}

function append(box, entry) {
  paneOf(box).add(entry);
  if (!painting) { painting = true; requestAnimationFrame(paintPanes); }
}

for (const box of [logBox, cueBox]) paneOf(box);   // its shadow root, and the watch for the player's scrolling, from the start

const clearPane = (box) => paneOf(box).clear();

// Native's times: to four places, trimmed, a whole second as 270.0
const fmtTime = (t) => { const x = Math.round(t * 10000) / 10000; return Number.isInteger(x) ? x.toFixed(1) : String(x); };
// What comes next in the log stands apart from what came before (a run started or stopped, an error): what was being
// gathered goes in first, and the next line has a header of its own. A block before it still counts its repeats
// (putBlock): they are its run's.
const breakLog = () => { putBlock(); lastHead = ""; lastLine = null; lastBlock = null; };
// The log emptied (its Clear, a Run with Clear log on run): what was being gathered for it goes too
const clearLog = () => { block = null; clearPane(logBox); breakLog(); repeats.clear(); };
const headText = (job, t, name) => `{run: ${job}, time: ${fmtTime(t ?? 0)}${name ? `, thread: :${name}` : ""}}`;
// A header, null when the record goes on under the last one (the same thread at the same time). Said more than once
// (putBlock), it says how many times, and the time of the latest.
function logHead(r) {
  const head = headText(r.job, r.t, r.name);
  if (head === lastHead) return null;
  lastHead = head;
  lastLine = null;
  const entry = { job: r.job, t: r.t, name: r.name, count: 1, make: () => {
    const n = el("div", "log-head", headText(entry.job, entry.t, entry.name));
    if (entry.count > 1) n.appendChild(el("span", "log-count", ` ×${entry.count}`));
    return n;
  } };
  append(logBox, entry);
  return entry;
}

// One of Sonic Pi's own samples by its name, as the code calls it: the runtime says its folder and its file
// (sample "<samples>", "bd_haus.flac"), on two lines
const sampleByName = (text) => text.replace(/^sample "<samples>",\s*"([^"]+)\.\w+"/, "sample :$1");

// A line under its header: the one before it becomes ├─, as native draws the tree
function logLine(text, cls) {
  // the line before this one becomes ├─ — said on the entry, and on its node when it is one you can see
  if (lastLine) { lastLine.mid = true; lastLine.node?.classList.add("mid"); }
  const body = sampleByName(String(text)).replace(/\n[ \t]+/g, "\n");   // the runtime's continuation indent, set for its own column: the line wraps to ours
  const line = { mid: false, make: () => el("div", line.mid ? `${cls} mid` : cls, body) };   // itself, not whatever lastLine is by then
  lastLine = line;
  append(logBox, line);
}

// A thread's lines at one time are a block: its header and the lines under it. The runtime's
// records come a batch to a task (web/sonic_pi.js deliver), so a block is gathered as they come and put in the log
// once the task is done (a microtask), before anything is drawn.
// A block that says just what one of its thread's last few blocks said, while that one is still near the log's end,
// is not put in again: that one counts it (×2, ×3 ...) and shows the latest time. A live loop that plays the same
// each time round has one block, counting; one that goes round a ring of four has four. The log moves on when
// something changes.
const REPEAT_NEAR = 40;    // entries from the log's end (its lines and the headers): one still on show
const REPEAT_KEEP = 8;     // a thread's blocks looked back at: a loop that comes back to the same within 8 times round
const repeats = new Map(); // "job thread" → its last blocks in the log, oldest first: { says, head }
let block = null;          // being gathered: { r, head, items: [{ r, out }] }
let lastBlock = null;      // the block last put in, which a later task's lines at its time go on under

function gather(r, out) {
  const head = headText(r.job, r.t, r.name);
  if (block && block.head !== head) putBlock();
  if (!block) { block = { r, head, items: [] }; queueMicrotask(putBlock); }
  block.items.push({ r, out });
}

// An entry within REPEAT_NEAR of the log's end, among those drawn or still to be
function nearEnd(entry) {
  const p = paneOf(logBox), coming = p.pending.lastIndexOf(entry);
  if (coming >= 0) return p.pending.length - coming <= REPEAT_NEAR;
  const at = p.rows.lastIndexOf(entry);
  return at >= 0 && p.rows.length - at + p.pending.length <= REPEAT_NEAR;
}

function putBlock() {
  const b = block;
  if (!b) return;
  block = null;
  const key = `${b.r.job} ${b.r.thread}`, says = b.items.map(({ r, out }) => `${out ? "puts" : "log"} ${r.text}`).join("\0");
  const kept = repeats.get(key) ?? [];
  const same = b.head !== lastHead && kept.find((k) => k.says === says && nearEnd(k.head));
  if (same) {
    // counted on the block said before, and shown on it where it is drawn: its header's text and count
    const t = b.r.t, n = ++same.head.count;
    same.head.t = t;
    const h = same.head.node;
    if (h) {
      h.firstChild.nodeValue = headText(same.head.job, t, same.head.name);
      let c = h.querySelector(".log-count");
      if (!c) h.appendChild((c = el("span", "log-count")));
      c.textContent = ` ×${n}`;
    }
    return;
  }
  const head = logHead(b.r);
  for (const { r, out } of b.items) logLine(r.text, out ? "log-line log-out" : "log-line");
  if (!head) {
    // more lines of the last block, from a later task: they are part of what it says
    if (lastBlock?.key === key) lastBlock.says += `\0${says}`;
    return;
  }
  lastBlock = { key, says, head };
  kept.push(lastBlock);
  if (kept.length > REPEAT_KEEP) kept.shift();
  repeats.set(key, kept);
}

function log(r) { gather(r, false); }
function output(r) { gather(r, true); }

const infoEntry = (text) => ({ make: () => {
  const line = el("div", "log-info");
  line.appendChild(el("span", "", `=> ${text}`));
  return line;
} });
function logInfo(text) {
  breakLog();
  append(logBox, infoEntry(text));
}

// The log's last entry, drawn or still to be, or null for none: where what comes next begins
const logEnd = () => { const p = paneOf(logBox); return p.pending.at(-1) ?? p.rows.at(-1) ?? null; };

// "=> Starting run N", above the run's first header. The run's number comes back once the runtime has started it,
// and what it played first can be in the log by then: still to be drawn (pending), or drawn. Drawn, the line goes in
// above that header's node, and into the window there (line-window.js keeps the window a run of the buffer's lines), with
// none of the lines around it put in again. With nothing of the run's in the log yet, it goes at the end, as any.
// Looked for after `from`, the log's end as the run began: a run before it with the same number (a session started
// again counts from 0) is not this one.
function announceRun(job, from) {
  putBlock();
  const p = paneOf(logBox), info = infoEntry(`Starting run ${job}`), ofRun = (e) => e.job === job;
  const inPending = from ? p.pending.indexOf(from) : -1;
  const rowsFrom = inPending >= 0 ? p.rows.length : from ? p.rows.indexOf(from) + 1 : 0;
  const atRows = p.rows.findIndex((e, i) => i >= rowsFrom && ofRun(e));
  if (atRows >= 0) {
    const first = p.rows[atRows];
    p.rows.splice(atRows, 0, info);
    if (atRows < p.first) p.first++;
    const shownAt = p.shown.indexOf(first);
    if (first.node && shownAt >= 0) { first.node.before((info.node = info.make())); p.shown.splice(shownAt, 0, info); }
    p.draw();
    return;
  }
  const atPending = p.pending.findIndex((e, i) => i > inPending && ofRun(e));
  if (atPending >= 0) return void p.pending.splice(atPending, 0, info);
  logInfo(`Starting run ${job}`);
}

// A cue as native lists it: its path, then its data ([] for none)
// Column widths for the cue log, in characters. linedUp() returns the longest of the last 20 lengths that is less
// than 10 characters longer than `length`, or `length` itself. addCue calls it for the address and for the value, so
// consecutive similar cues get the same widths and line up. The desktop app pads addresses in a similar way (CueGui
// in app/gui/qt_api_client.cpp).
const recentCues = { address: new Array(20).fill(0), value: new Array(20).fill(0) };
let cuesSeen = 0;
const linedUp = (lengths, length) => Math.max(length, ...lengths.filter((other) => other - length < 10));
function addCue(path, data, t = null) {
  // whatever sent it — a program's cue, a live loop going round, a knob on a MIDI controller — the completion
  // learns the path here, since this is the one place they all pass through (sync takes a cue path: api.js)
  api.addCuePath(path, data);
  // in a plugin, the controllers there are: the runtime cues their names as one comes or goes (Preferences lists them)
  if (inPlugin && path === DEVICES_CUE) { pluginPads = padsFromCue(data); buildPrefs(); }
  const when = t == null ? new Date().toLocaleTimeString() : `time: ${fmtTime(t)}`;
  const text = data || "[]", length = Array.from(String(path)).length, valueLength = Array.from(text).length;
  const padded = linedUp(recentCues.address, length), asked = linedUp(recentCues.value, valueLength);
  const slot = cuesSeen++ % recentCues.address.length;
  recentCues.address[slot] = length;
  recentCues.value[slot] = valueLength;
  append(cueBox, { make: () => {
    const row = el("div", "cue-row");
    // --pad and --chars are the widths, in characters, of .cue-path and .cue-data (style.css); the log font is fixed-width
    row.style.setProperty("--pad", padded);
    row.style.setProperty("--chars", asked);
    // Allow a line break before each "/" except the first (a <wbr>, which adds nothing to copied text). Each "/" and
    // the character after it go in a nowrap span (.cue-join): browsers otherwise break after a slash, which left the
    // first "/" alone on a line.
    const cell = el("span", "cue-path");
    for (const part of String(path).split(/(?=\/)/)) {
      if (cell.firstChild) cell.appendChild(document.createElement("wbr"));
      const letters = Array.from(part);
      if (letters[0] === "/" && letters.length > 1) cell.append(el("span", "cue-join", letters.slice(0, 2).join("")), letters.slice(2).join(""));
      else cell.append(part);
    }
    cell.title = when;
    row.append(cell, el("span", "cue-data", text));
    return row;
  } });
}
// The cues' columns are counted in characters (--pad and --chars, above) of the width this browser lays one out at in
// the pane: --cue-ch, measured, not 1ch (style.css .cue-path). Safari on Sam's iPad lays Hack out about 15% wider than
// its own ch (14 Dec 2026), so an address given 17ch was too narrow for its 17 characters and wrapped before its last
// "/". Ten characters against a 100px ruler, both in the pane (its font, its size, its zoom: the log's size is a zoom,
// which takes the ruler too), and measured again whenever the characters change width: the font arriving.
{
  const probe = el("div", "cue-measure"), chars = el("span", "", "0".repeat(10)), ruler = el("span");
  probe.append(chars, ruler);
  shadowFor(cueBox).appendChild(probe);
  new ResizeObserver(() => {
    const w = chars.getBoundingClientRect().width, r = ruler.getBoundingClientRect().width;
    if (w > 0 && r > 0) cueBox.style.setProperty("--cue-ch", `${(10 * w) / r}px`);   // a pane put away has nothing to measure: it is measured as it comes back
  }).observe(chars);
}

$("log-clear").addEventListener("click", clearLog);
$("cue-clear").addEventListener("click", () => clearPane(cueBox));

let errorLine = null;
let shownError = null;   // what the card says (friendly.js), for Jump, Fix it and Copy
// backticked code in an explanation, set as code; the rest as text
function codeSpans(node, text) {
  node.replaceChildren();
  String(text).split("`").forEach((part, i) => { if (part) node.append(i % 2 ? el("code", "", part) : part); });
}
// the line of code with the place marked, as the editor marks it: the rest recedes, a word gets the zigzag, a single
// character or a point a ^ beneath
function paintErrorCode(box, number, text, from, to) {
  box.replaceChildren(el("span", "err-code-num", String(number)));
  const code = el("span", "err-code-text");
  code.append(text.slice(0, from));
  if (to - from > 1) code.append(el("span", "err-code-mark", text.slice(from, to)));
  else if (to > from) code.append(el("span", "err-code-point", text.slice(from, to)));
  else code.append(el("span", "err-code-caret"));
  code.append(text.slice(Math.max(from, to)));
  box.append(code);
}
const plainText = (t) => String(t).replaceAll("`", "");

// A program's own synths (load_synthdef and the .json beside its .scsyndef): each a synth as a built-in is — in the docs
// under Your synths, offered by completion, played on its page's live synth — or, with no metadata, a page made from its
// synthdef's controls. A mistake in the metadata is said as an error is, pointing at the file.
function registerSynths(metas) {
  for (const x of metas) {
    if (x.error) { showError({ class: "SynthMetadataError", message: x.error }); continue; }
    const page = x.meta ? pageFromMeta(x.meta, x.url) : x.derived ? pageFromSynthdef(x.name, x.derived, x.url) : null;
    if (!page) continue;
    const at = synths.pages.findIndex((p) => p.key === page.key);
    if (at >= 0) synths.pages[at] = page; else synths.pages.push(page);
    api.addSynth(page);
    logs.add("Runtime", page.derived ? `:${page.key} has no ${page.key}.json beside it: its controls from its synthdef` : `:${page.key}: its metadata installed, a standard synth`);
  }
  docs?.refreshList();
}

// explainRecord (friendly.js) with the current `known`. showError and the card decks (deck.error) both call it.
const explain = (r, at) => explainRecord(r, at, known);

function showError(r, { warning = false } = {}) {
  // a card's own run (the docs' demos, the cards, the site's): its error is the card's to say, on the card (ui/deck.js),
  // not the editor's pane over the code with a line of a buffer marked that has nothing to do with it. A run whose
  // job is not known yet, while a card is starting and no buffer is, is the card's too (the deck keeps it for it).
  if (r.job == null || jobBuffer.get(r.job) == null) {
    const deck = cardDecks().find((d) => d.owns(r.job)) ?? (startingBuffer == null ? cardDecks().find((d) => d.starting) : null);
    if (deck) { if (!warning) deck.error(r, explain); return; }
  }
  const buffer = (r.job != null ? jobBuffer.get(r.job) : undefined) ?? startingBuffer ?? undefined;
  // a heads-up (the code playing on) takes the card only from a buffer's run, and never from an error on show
  if (warning && (buffer == null || (shownError && !shownError.warning))) return;
  // the code as it ran: the buffer's, less what play() put before it on line 1
  const ran = (r.job != null ? programs.get(r.job) : null) ?? (lastRun?.buffer === buffer ? lastRun : null);
  const code = buffer != null ? ran?.code ?? null : null;
  const e = explain(r, { code: code ?? "", prefix: ran?.prefix ?? 0 });
  const syntax = e.syntax;
  const line = code != null && e.line ? e.line : e.at;
  const where = [buffer != null ? tr("buffer %1", buffer) : null, line ? tr("line %1", line) : null].filter(Boolean).join(", ");
  const title = r.title ?? (warning ? tr("Heads up") : syntax ? tr("Syntax Error") : tr("Runtime Error"));   // a link's own: Link Error (loadFromHash)
  shownError = { ...e, buffer, line, where, title, code, thread: r.name, warning };

  const card = $("error-pane");
  card.classList.toggle("syntax", syntax);
  card.classList.toggle("warning", warning);
  // the line in the editor and the strip under it in the card's colour
  $("editor-column").style.setProperty("--err-mark", warning ? "var(--KeywordForeground)" : syntax ? "var(--MarkerBackgroundSyntax)" : "var(--MarkerBackground)");
  $("err-title").textContent = title;
  $("err-where").textContent = where;
  codeSpans($("err-message"), e.headline);
  $("err-hint").hidden = !e.hint;
  if (e.hint) codeSpans($("err-hint"), e.hint);
  const text = code != null && line ? code.split("\n")[line - 1] : null;
  $("err-code").hidden = text == null;
  if (text != null) paintErrorCode($("err-code"), line, text, e.from ?? 0, e.to ?? 0);
  paintFix();
  $("err-example").hidden = !e.example;
  if (e.example) $("err-example").querySelector("code").textContent = e.example.code;
  $("err-details").textContent = `${e.reason}${r.name ? `\n${tr("thread: :%1", r.name)}` : ""}`;
  $("err-details").hidden = true;
  $("err-more").textContent = tr("Details");
  card.hidden = false;

  const said = plainText(`${e.headline}${e.hint ? ` ${e.hint}` : ""}`);
  announce(where ? tr("%1, %2. %3", title, where, said) : tr("%1. %2", title, said), true, Announcement.Error);
  // the strip under the editor says the same, for a phone whose card is out of view
  $("error-strip").querySelector(".es-title").textContent = `${title}${where ? `: [${where}]` : ""}`;
  $("error-strip").querySelector(".es-msg").textContent = plainText(e.headline);
  $("error-strip").hidden = false;
  logs.add("Runtime", `${warning ? "warning" : syntax ? "syntax error" : "error"}${where ? ` [${where}]` : ""}: ${e.reason}${r.name ? ` (thread :${r.name})` : ""}`);
  errorLine = line && (buffer == null || buffer === editor.active) ? line : null;
  if (!warning) for (const d of cardDecks()) d.error(r, explain);
  $("err-jump").hidden = !errorLine;
  if (errorLine) editor.markError(errorLine, text != null ? e.from : undefined, text != null ? e.to : undefined);
  if (warning) return;   // the runtime's own log line says it (… - ignored)
  breakLog();
  const errLine = `=> Error${where ? ` [${where}]` : ""}: ${plainText(e.headline)}`;
  append(logBox, { make: () => {
    const row = el("div", "log-info");
    row.appendChild(el("span", "", errLine));
    return row;
  } });
}
// the fix as one button named for what it does ("Use `4`"), the line as it would read in its tooltip; offered only
// while the line still reads as it ran (an edit since leaves it to the words)
function paintFix() {
  const e = shownError, f = e?.fix;
  const now = f && e.buffer === editor.active ? editor.lineText(f.line) : null;
  const ok = f && now != null && now === e.code?.split("\n")[f.line - 1];
  const stripFix = $("error-strip").querySelector(".es-fix");
  $("err-fix").hidden = stripFix.hidden = !ok;
  if (!ok) return;
  codeSpans($("err-fix"), f.label);
  codeSpans(stripFix, f.label);
  $("err-fix").title = tr("Line %1 will read:\n%2%3%4", f.line, now.slice(0, f.from), f.insert, now.slice(f.to));
}
function clearError() {
  $("error-pane").hidden = true;
  $("error-strip").hidden = true;
  shownError = null;
  editor.clearError();
}
const jumpToError = () => { if (!errorLine) return; editor.markError(errorLine, shownError?.from, shownError?.to); editor.goTo(errorLine, shownError?.from ?? 0); };
$("error-strip").querySelector(".es-go").addEventListener("click", jumpToError);
$("error-strip").querySelector(".es-fix").addEventListener("click", () => $("err-fix").click());
$("err-jump").addEventListener("click", jumpToError);
$("err-close").addEventListener("click", clearError);
$("error-pane").addEventListener("keydown", (ev) => { if (ev.key === "Escape") { ev.stopPropagation(); clearError(); editor.focus(); } });
$("err-fix").addEventListener("click", () => {
  const f = shownError?.fix;
  if (!f || shownError.buffer !== editor.active || editor.lineText(f.line) !== shownError.code?.split("\n")[f.line - 1]) return paintFix();
  editor.applyFix(f);
  clearError();
  toast(tr("Fixed line %1", f.line));
});
$("err-more").addEventListener("click", () => {
  const d = $("err-details");
  d.hidden = !d.hidden;
  $("err-more").textContent = d.hidden ? tr("Details") : tr("Hide details");
});
$("err-copy").addEventListener("click", () => {
  const e = shownError;
  if (!e) return;
  const lineText = e.code != null && e.line ? e.code.split("\n")[e.line - 1] : null;
  const report = [`${e.title}${e.where ? ` [${e.where}]` : ""}`, plainText(e.headline), e.hint && plainText(e.hint), lineText != null && `line ${e.line}: ${lineText}`, e.reason, e.thread && `thread: :${e.thread}`].filter(Boolean).join("\n");
  navigator.clipboard?.writeText(report).then(() => { $("err-copy").textContent = tr("Copied ✓"); status(tr("Copied the error to the clipboard")); setTimeout(() => { $("err-copy").textContent = tr("Copy"); }, 1500); }, () => {});
});

let lastJobs = "";
let soundAt = -Infinity;   // the last sound sent (onRecord): a run's first note sounds before the status says it has a job
let liveJobs = 0;   // for the leave prompt: a reload mid-performance asks first (Safari keeps Cmd+R for itself: a page cannot take it)
function showJobs(s) {
  liveJobs = s.jobs.length;
  // sounding: a thread of any run still going, or a group still live — which counts a card's one-shot while its note
  // rings out and a reverb's tail, where no thread is left (the runtime's word, in the status)
  const sounding = liveJobs > 0 || s.groups.length > 0 || performance.now() - soundAt < 1000;
  document.body.classList.toggle("sounding", sounding);   // the bar's quiet stop shows, its rings on the mix
  const rings = sounding && !loadingStop?.showing;          // once the load's comet is off it (the first sound: onRecord)
  if (rings !== stopRings.live) stopRings.set(rings);
  let pruned = false;
  for (const [node, sc] of loopScopes) if (!s.jobs.includes(sc.job)) { loopScopes.delete(node); pruned = true; }
  if (scopesWaiting.length) {
    const { due, waiting } = scopesDue(scopesWaiting, s.jobs);
    scopesWaiting = waiting;
    for (const sc of due) { loopScopes.set(sc.node, { name: sc.name, slot: sc.slot, job: sc.job }); pruned = true; }   // its buffer is its run's (paintLoopScopes: jobBuffer)
  }
  if (pruned) paintLoopScopes();
  // a buffer's run this page did not start (a plugin's page, opened on an instance already playing): its buffer's,
  // by its group, so its lines flash and its errors show as those of a run started here do
  let found = false;
  for (const [job, buffer] of bufferRuns(s.runGroups)) if (!jobBuffer.has(job)) { jobBuffer.set(job, buffer); found = true; }
  if (found) paintLoopScopes();
  paintWaits(s.threads || []);
  docs?.jobs(s.jobs);
  cardsLive = runLabels.size ? keptCards(runLabels, cardRuns(s)) : [];
  for (const d of cardDecks()) d.runs(s.runs);   // a card's runs gone quiet: the runtime says; and a card whose run it names, taken back
  insight.status(s);
  const key = JSON.stringify([s.jobs, s.named]);
  if (key === lastJobs) return;
  lastJobs = key;
  if (!s.jobs.length) clearLooks();   // every run over: no list is being read
  // the runs going, as their ids ([1, 3]); the live loops they have going, on hover
  const loops = s.named.map(loopName).filter((n) => n != null).map((n) => `:${n}`);
  const el = $("status-jobs");
  el.textContent = s.jobs.length ? `[${s.jobs.join(", ")}]` : "";
  el.title = s.jobs.length ? [tr("Runs going: %1", s.jobs.join(", ")), loops.length ? tr("live loops: %1", loops.join(" ")) : null].filter(Boolean).join(" · ") : "";
}

// ── Flight recorder: the data behind a crackle, a pop or a jitter ─────────

const flight = createFlightRecorder({
  session: () => session,
  programs: () => [...programs.values()],
  versions: () => ({ language: SONIC_PI, build: BUILD_NAME, target: TARGET_VERSION, runtime: versions.runtime, supersonic: SUPERSONIC_VERSION }),
  // what happened to the audio (audio-trail.js); what a run is still waiting to load, and the Host log's last lines (the
  // loads asked and answered): a Run that made no sound on a phone (2026-09-28) was one held by its gate
  save: (name, blob) => saveNamed(name, blob),
  extra: () => ({ audioTrail: audioTrail.lines, pendingLoads: session?.bridge?.pending?.() ?? null, hostLog: logs.recent("Host", 80), ...(beforeRestart ? { beforeRestart } : {}) }),
});
// off unless Preferences says otherwise: while it records, the page samples its clocks ten times a second
if (store.get("sp-flight", false)) flight.start();
// a mark or a report asked for with the recorder off: said so, and where it is turned on
const flightOff = () => { if (flight.recording) return false; toast(tr("the flight recorder is off: turn it on in Preferences")); return true; };
// the status bar stays quiet about it: the report keeps the counts, and Preferences (Flight recorder) and the web's
// own keys, FlightMark and FlightSave (at the end), mark a moment and save a report

// ── Live records: flashes, the threads view, MIDI out ────────────────────

// The process table, read out of the runtime's memory each frame; each
// thread's id and name come from the records, once per thread.
function readProcesses() {
  if (!session) return null;
  const table = session.processTable();
  const width = PROCESS_FIELDS.length;
  const rows = [];
  for (let i = 0; i + width <= table.length; i += width) {
    const row = {};
    for (let f = 0; f < width; f++) row[PROCESS_FIELDS[f]] = table[i + f];
    if (row.kind === 9) {          // a group: one of the page's own, named for what it holds
      row.id = ""; row.name = "";
      row.label = row.group === BUFFERS_GROUP ? tr("buffers") : row.group === CARDS_GROUP ? tr("cards") : row.group >= BUFFER_GROUP ? tr("buffer %1", row.group - BUFFER_GROUP) : tr("group %1", row.group);
    } else if (row.kind >= 6) {           // an fx or a sound, named by the record that started its synth
      const n = session.nodeName(row.node);
      row.id = "";
      row.name = n?.synth ?? "";
      row.sample = n?.buf ?? "";
    } else {
      const t = session.threadName(row.uid);
      row.id = t?.id ?? "";
      row.name = t?.name ?? "";
    }
    rows.push(row);
  }
  return rows;
}

// the flight recorder's marks (glitches, late bundles, stalls) are the host's news
flight.on((e) => { if (e.type === "mark") logs.add("Host", `${e.mark.kind}: ${e.mark.detail}`); });

const insight = createInsight(shadowPane($("insight-pane")), {   // in its shadow root (shadow.js)
  labels: !(showcase && window.matchMedia("(max-width: 760px)").matches),   // a showcase on a phone: no room for the tree's labels, which ran into each other
  processes: readProcesses,
  synthDefaults: (synth) => synthOpts.get(synth.replace(/^sonic-pi-/, "")) ?? null,
  now: () => session?.clockNow() ?? null,
  jump: (line, job) => {
    const buffer = jobBuffer.get(job);
    if (buffer != null && buffer !== editor.active) editor.switchBuffer(buffer);
    editor.goToLine(line);
  },
});

// every deck of cards (ui/deck.js) the session tells of jobs, errors and sounds: the panes' and the site's
const cardDecks = () => [docs, quickstart, infoApi].filter(Boolean);

function onRecord(r, at, stale = false) {
  if (r.kind === "synth") {
    heard?.begin(performance.now() + Math.max(0, (r.time - session.clockNow()) * 1000));   // the piece's first sound
    navScope.wake?.();   // the bar's scope, resting in silence, draws the sound
    scope.wake();   // the main scope (scope.js start)
    levelsMeter.wake?.();   // and the strip's Levels meter
    soundAt = performance.now();
    if (!document.body.classList.contains("sounding")) refreshJobs();   // the first sound lights the stop now, not at the next status
    loadingStop?.sounding();   // and its comet gives way to its rings
  }
  flight.record(r);
  insight.record(r);
  if (stale) return;   // the past, after the page was held: kept above, painted nowhere (sonic_pi.js deliver)
  if (r.kind === "warning") return showError(r, { warning: true });   // an unknown opt's heads-up: the code plays on
  if (r.kind === "studio" && r.op === "link_bpm") setLinkBpm(r.value, true);      // a program's set_link_bpm!
  if (r.kind === "studio" && r.op === "volume") setVolume(r.value * 100, true);   // a program's set_volume!: 0 to 1
  if (r.kind === "studio" && r.op === "drive") setDrive(r.value * 100, true);     // a program's set_drive!: its gain
  if (r.kind === "load_example") return loadExample(r.name);
  if (r.kind === "cue") addCue(r.address, r.val, r.t);   // every cue as the runtime sends it (gui-stream.js): a live loop's each time round, cue's, set's
  if (isLoopScope(r)) {
    // the fx record can land before run() has said which buffer the job is: the run starting says
    loopScopes.set(r.node, { name: loopName(r.name), slot: r.args.scope_num, job: r.job, buffer: jobBuffer.get(r.job) ?? startingBuffer });
    paintLoopScopes();
  }
  if (r.kind === "fx_free" && loopScopes.delete(r.node)) paintLoopScopes();
  followLoop(r);
  if (!r.line || r.job == null) return;
  const deck = cardDecks().find((d) => d.owns(r.job) || d.starting);   // a run's first sound is recorded before play returns its job: the flash, due sched-ahead later, finds it known
  if (!isLoopScope(r)) alive.note(r);   // a sound's or an fx's node, for its line's flash (alive-lines.js), the editor's or a card's; not a loop's own scope, made on its header: the loop is held by its thread
  if (r.kind === "flash") return flashLine(r, deck);
  if (r.kind === "look") return lookAt(r, deck);
  if (deck) deck.record(r);   // a card's run: its strip draws the sound
}

// The lines a flash record lights as its sound plays (scheduler.rb record_flash), as native's code flash: in the editor, or
// on the card whose run it is, at the moment it sounds, not when it was scheduled.
// Every flash waits on this one queue, which keeps a single timer pending however many flashes are due (due-queue.js).
// The lines a thread lit at one virtual time (a loop's header and its end, and the sounds it made then) are one
// moment, on one timer: they light together, in one call, and fade as one. Each line with what lit it, for its shape's
// colour: a line lit by more than one thing at once (a block's header with a sound on it) takes the sound's, then
// MIDI's or OSC's, then the block's.
const flashes = createDueQueue();
// The lines kept lit between their flashes: a sound's while it lasts, a with_fx's and a live loop's while they are
// going (alive-lines.js). Looked at again on each frame while any is held, from the process table as it stands; the
// editor is told all of the active buffer's each time, and changes only what has changed (editor.js setHeld).
const alive = createAlive({ fields: PROCESS_FIELDS });
let aliveFrame = 0;
function paintHeld() {
  aliveFrame = 0;
  const on = session && flashPrefs.code && !motionPrefs.reduce && flashPrefs.style === "clockwork";   // the Standard style's flash fades out, as native's: nothing rests lit
  if (!on) alive.clear();
  const held = on ? alive.frame(session.processTable(), session.clockNow(), (uid) => session.threadName(uid)?.id ?? "") : [];
  held.sort((a, b) => (FLASH_FIRST[b.by] ?? 0) - (FLASH_FIRST[a.by] ?? 0));   // setHeld keeps each line's first entry: a line held by a sound and a loop gets the sound's colour, as in flashLine
  const mine = [], decks = cardDecks(), cards = [];   // the editor's, and the cards' (a card's run is no buffer's)
  for (const h of held) {
    if (decks.some((d) => d.owns(h.job))) cards.push(h);
    else if ((jobBuffer.get(h.job) ?? startingBuffer) === editor.active) mine.push({ ran: jobRan.get(h.job) ?? startingRan, line: h.line, by: h.by });
  }
  editor.setHeld(mine);
  for (const d of decks) d.setHeld(cards);   // each keeps its playing card's own
  if (alive.size) aliveFrame = requestAnimationFrame(paintHeld);
}
const flashMoments = new Map();   // "job thread virtual time" -> the flash records for that time ({ line, lines, by }), while they wait
const FLASH_FIRST = { sound: 3, control: 3, midi: 2, osc: 2, block: 1, fx: 1, thread: 1 };
function flashLine(r, deck) {
  if (motionPrefs.reduce) return;
  if (!flashPrefs.code) return;
  const buffer = deck ? null : jobBuffer.get(r.job) ?? startingBuffer;
  if (!deck && (buffer == null || buffer !== editor.active)) return;
  const key = `${r.job} ${r.thread} ${r.t}`, waiting = flashMoments.get(key), lit = { line: r.line, lines: r.lines, by: r.by };
  if (waiting) { waiting.push(lit); return; }
  const moment = [lit], ran = deck ? null : jobRan.get(r.job) ?? startingRan;
  flashMoments.set(key, moment);
  if (flashMoments.size > 4096) flashMoments.delete(flashMoments.keys().next().value);   // as many as the queue keeps
  flashes.after(Math.max(0, (r.time - session.clockNow()) * 1000), () => {
    flashMoments.delete(key);
    // each line once, with the highest FLASH_FIRST of the records that light it
    const lines = new Map();
    for (const f of moment) for (const n of f.lines) if ((FLASH_FIRST[f.by] ?? 0) > (FLASH_FIRST[lines.get(n)] ?? -1)) lines.set(n, f.by);
    // each line in one record's statement with the line before it, as the parser has them (scheduler.rb
    // statement_lines): one shape, however those lines sounded before (flash-fade.js hit)
    const joined = new Set();
    for (const f of moment) { const own = new Set(f.lines); for (const n of own) if (own.has(n - 1)) joined.add(n); }
    if (deck) {
      alive.begin(r.job, r.thread, r.t, moment, session.clockNow());
      if (aliveFrame) cancelAnimationFrame(aliveFrame);
      paintHeld();   // held before they flash, as the editor's are
      deck.flashLines(r.job, lines, joined);
    } else if (editor.active === buffer) {
      alive.begin(r.job, r.thread, r.t, moment, session.clockNow());
      if (aliveFrame) cancelAnimationFrame(aliveFrame);
      paintHeld();   // held before they flash, so each fades to its rest and not out
      editor.flashLines(lines, ran, joined);
    }
  });
}

// An element a written list gave (scheduler.rb record_look), lit where the list is written as its thread reaches
// that moment: in the editor, or on the card whose run it is. A preference (Flash list elements), which needs the
// code flash; off with Reduce animations.
let looksStopped = 0;   // the Stops so far: a look waiting from before one lights nothing
function lookAt(r, deck) {
  if (motionPrefs.reduce || !flashPrefs.code || !flashPrefs.look) return;
  const buffer = deck ? null : jobBuffer.get(r.job) ?? startingBuffer;
  if (!deck && (buffer == null || buffer !== editor.active)) return;
  const ran = deck ? null : jobRan.get(r.job) ?? startingRan, stopped = looksStopped;
  const ahead = jobPrefix.get(r.job) ?? startingPrefix;   // the run's prefix, which the runtime counts on line 1
  flashes.after(Math.max(0, (r.time - session.clockNow()) * 1000), () => {
    if (deck) deck.look(r.job, r);
    else if (stopped === looksStopped && editor.active === buffer) editor.lookAt(lookWithout(r, ahead), ran);
  });
}
function clearLooks() { looksStopped++; editor.clearLooks(); }

async function loadExample(name) {
  await needReference();   // the examples are the reference's (above)
  for (const g of examples.groups) {
    const e = g.examples.find((x) => x.key === name);
    if (e) {
      editor.setCode(`# ${e.title}\n${e.code}`);
      toast(tr("loaded example :%1", name));
      return;
    }
  }
  showError({ class: "IOError", message: tr("Error - no example found with name: :%1", name) });
}

// MIDI out: a record's message as MIDI bytes, to the ports it names, at its time.
// What a program's midi_* verb is called on the engine's side. Ours name a couple of things differently
// (aftertouch is MIDI's poly pressure), and a channel of -1 — every channel — is 0 there.
const MIDI_OUT = {
  "/note_on": "note_on", "/note_off": "note_off", "/control_change": "control_change",
  "/aftertouch": "poly_pressure", "/program_change": "program_change",
  "/channel_pressure": "channel_pressure", "/pitch_bend": "pitch_bend",
  "/clock": "clock", "/start": "start", "/stop": "stop", "/continue": "continue", "/raw": "raw",
};

/**
 * A program's MIDI, out through the engine: "/clockwork/midi/out/<kind> <port> <channel> <values…>" in a
 * bundle for the moment it should sound. The engine forwards it to the host front, which puts it on the port
 * with that time — and the browser schedules the send itself, which is tighter than racing to deliver it.
 *
 * A beat of clock is 24 ticks across the beat; the engine's own clock/beat needs an audio thread to spread it
 * from, which the worklet has not got, so they are sent here as 24 bundles at their times.
 */
let midiAsked = false;   // a program's MIDI has asked for MIDI to be turned on
function midiSend(r) {
  if (inPlugin) return;   // the plugin sends a program's MIDI to its host itself (app/plugin/core/instance.cpp midiSend)
  // MIDI not on: a program that sends some turns it on, asked for once (the notes come many a second, and a browser
  // with no Web MIDI, or a person who said no, is not asked again for each). A page may say its cards' MIDI goes
  // nowhere (data-no-midi on a section, the plugin page's): they show an idea, and their notes are seen on the card
  if (!midi) { if (!midiAsked && !(infoOpen() && infoCard.querySelector("[data-no-midi]"))) { midiAsked = true; enableMidi(); } return; }
  if (!engineRef || !session) return;
  const verb = MIDI_OUT[r.path];
  const [port, ...rest] = r.args;
  const at = r.time;
  const at_ = (time, kind, args) => { try { engineRef.sendOSC(sp.oscSchedule(time, `/clockwork/midi/out/${kind}`, [String(port), ...args])); } catch { /* the engine is being rebuilt */ } };
  const send = (time, args) => at_(time, verb, args);
  if (r.path === "/clock_beat") {
    const beat = rest[0] / 24;
    for (let i = 0; i < 24; i++) at_(at + beat * i, "clock", []);
    return;
  }
  if (!verb) return;
  if (verb === "raw") return send(at, rest.map((v) => v | 0));
  if (["clock", "start", "stop", "continue"].includes(verb)) return send(at, []);
  const channel = rest[0] === -1 ? 0 : rest[0];          // -1 here, 0 there: every channel
  send(at, [channel, ...rest.slice(1)]);
}

// ── Drawer: docs, quickstart and threads ──────────────────────────────────

let docs = null, quickstart = null;
// as native's: "Copied to clipboard", "Inserted … at the cursor" (a screen reader hears the action was done)
const clipboard = async (text) => { try { await navigator.clipboard.writeText(text); status(tr("Copied to clipboard")); } catch { toast(tr("copy failed"), true); } };
// A plugin's decks label their runs, and its instance says the labels of the runs still going to the page its next
// window makes (session's owner, below), whose decks take those cards back as playing (ui/deck.js). The web's label
// nothing: a page made again there has a runtime made again, and no runs.
const runLabels = new Map();   // job → { where, key, slot }: the runs from before this page, as its instance said them
let cardsLive = [];            // the cards those labels name whose runs are live, by the last status (showJobs)
const cardsKept = inPlugin ? () => cardsLive : null;
const paneHooks = {
  kept: cardsKept,
  run: (code) => play(code),
  stop: (job) => session?.stopJob(job),   // the docs pane's sample buttons: one job
  stopRun: (job, fade) => session?.stopRun(job, fade),
  insert: (code) => { editor.insertAtCursor(code); status(tr("Inserted under the cursor's line")); },
  dragInsert: (button, what) => dragInsert(button, what, () => editor.view),   // an Insert pressed and moved: its code to where it is let go
  copy: clipboard,
  playSample: hooks.playSample,
  play: (code, opts) => play(code, opts),
  scope: () => (scope.engine ? scope : null),
  scopeFrame,
  now: () => session?.clockNow() ?? null,
  synthDefaults: (synth) => synthOpts.get(synth.replace(/^sonic-pi-/, "")) ?? null,
  // a synth's definition, which the engine fetches the first time it plays: loaded yet, and load it (the engine
  // started for it, if it has not been)
  loopScopes: loopScopesNow,   // a card's loop scopes (ui/card.js): the preferences' Show and Scroll
  flashFade: () => (motionPrefs.reduce ? 0 : flashPrefs.fade),   // a card's line flash: as the editor's (ui/card.js flash)
  lookTrail: () => flashPrefs.lookTrail, lookInvert: () => flashPrefs.lookInvert,   // and its lists' lights (ui/card.js look)
  flashStyle: () => flashPrefs.style, flashRings: () => flashPrefs.rings,
  runFlash: cardRunFlash, autoIndent: () => editorPrefs.autoIndent,   // a card's Play: Run's flash, as the editor's (ui/card.js kick)
  // An instrument opened out in the help pane (docs.js makeRoom) is `by` pixels taller than the pane, or shorter:
  // the divider goes up by that, as far as the code's least room lets it (style.css #main), so its keys are in
  // view, and comes back down by it when the instrument needs less, never below where it was. Put back as it was
  // (null) when the instrument is; not kept, so a reload has the size the divider was last dragged to.
  room: (by) => {
    const now = $("drawer").getBoundingClientRect().height;
    if (by !== null) { roomWas ??= now; if (Math.abs(by) < 2) return; }
    const to = by === null ? 0 : Math.ceil(now + by);
    if (by !== null && to > roomWas) return mainGrid.style.setProperty("--drawer-size", `${to}px`);
    if (by === null) roomWas = null;
    if (sizes.drawerShare) showDrawerShare(); else mainGrid.style.removeProperty("--drawer-size");
  },
  synthReady: (key) => !!session?.bridge?.synthDefReady(`sonic-pi-${key}`),
  loadSynth: async (key) => (await ensureSession()).bridge?.synthDef(`sonic-pi-${key}`),
  // fetch and parse a synth page's synthdef for the envelope drawing (ui/envelope.js): the file the engine loads, or
  // for a user's synth the URL it was loaded from. The browser has it cached once the engine has fetched it.
  synthdef: async (page) => {
    const r = await fetch(page.url ?? await synthdefUrl(`sonic-pi-${page.key}`));
    if (!r.ok) throw new Error(`${r.status}`);
    return parseSynthdef(new Uint8Array(await r.arrayBuffer()));
  },
  bpm: () => linkState.bpm,   // the session's tempo, which a card's run uses
};

const DRAWER_TITLES = { docs: tr("Help - Documentation"), quickstart: tr("Help - Quickstart cards"), logs: tr("Logs"), insight: tr("Threads"), debug: tr("Debug - SuperSonic"), output: tr("Scope, log and cues") };
const phoneMedia = window.matchMedia("(max-width: 760px)");
// On a phone the scope, log and cues are a pane of the drawer's ("output"), so the rail stays with them:
// the sidebar moves into the drawer's panes for it, and back to its place for anything else.
const sidebarHome = document.createComment("sidebar");
$("sidebar").before(sidebarHome);
function placeSidebar(which) {
  const bar = $("sidebar"), inDrawer = bar.parentElement === $("drawer-panes");
  if (which === "output" && !inDrawer) $("drawer-panes").appendChild(bar);
  else if (which !== "output" && inDrawer) sidebarHome.after(bar);
  else return;
  window.dispatchEvent(new Event("resize"));   // the scope's canvas takes its new size
}
// ── The bottom panel, as one state ────────────────────────────────────────
// What it shows is one value: nothing, a pane of the rail's (the cards, the docs, the threads, the system log, and
// on a phone the scope, log and cues), or the preferences. Everything shown follows from it — which icon is lit,
// which way the chevron points, whether the code has the screen — so there is no state where a lit icon stands over
// a panel that is not there, or a panel holds something invisible.
//
//   a rail icon      → that pane, or nothing when it was already showing
//   the help button  → nothing while a pane shows, else the pane last shown
//   the π button     → the preferences, or nothing when they already show
//   the rail chevron → nothing
//   the divider's    → nothing while something shows, else what was shown last (it brings the panel back)
//   Escape           → nothing, while the preferences show
//   a phone's width  → the scope, log and cues are the sidebar's on a wide screen: that pane closes
const PANES = ["quickstart", "docs", "output", "insight", "debug", "logs"];
const isPane = (p) => PANES.includes(p);
// What was kept may name a pane this page no longer has ("site", the Info card's, once one of the rail's): the help
// button then opened nothing, and the rail with Docs on it never showed. Only a pane of today's is taken.
const keptPane = (key) => { const kept = store.get(key, "quickstart"); return isPane(kept) || (key === "sp-panel-last" && kept === "prefs") ? kept : "quickstart"; };
let lastPanel = keptPane("sp-panel-last");        // what the divider's chevron brings back
let lastPane = keptPane("sp-last-pane");          // what the help button opens

function setPanel(next) {
  if (next === "output" && !phoneMedia.matches) next = "";   // a wide screen has the sidebar in view already
  if (next === "docs" && !docs) docs = null;
  const now = panelNow(), slide = panelSlide(now, next);
  if (next) { lastPanel = next; store.set("sp-panel-last", next); }
  if (isPane(next)) { lastPane = next; store.set("sp-last-pane", next); }
  if (helpHint && isPane(next)) { store.set("sp-help-seen", true); helpHint.done(); }   // help found: the note that pointed at it goes, for good
  placeSidebar(next);
  // a panel asked for is a panel to read: the code keyboard makes way for it (a tap on the code brings it back)
  if (next && document.body.classList.contains("kbd-open")) codeKeyboard.close();
  document.body.dataset.drawer = isPane(next) ? next : "";
  document.body.classList.toggle("prefs-open", next === "prefs");
  document.body.classList.toggle("panel-open", !!next);
  if (next !== "prefs") store.set("sp-drawer", isPane(next) ? next : "");   // the preferences pass; the pane behind them is what a reload comes back to
  // the icons: one lit, and only while what it opens is on show
  $("btn-help").classList.toggle("on", isPane(next));
  $("btn-prefs").classList.toggle("on", next === "prefs");
  for (const b of $("drawer-rail").querySelectorAll("[data-drawer]")) b.classList.toggle("on", b.dataset.drawer === next);
  $("drawer-title").textContent = DRAWER_TITLES[next] ?? "";
  paintGripTitles();
  if (now !== next || !next) setPanelFull(comesBackFull(next));   // each at the size it was left
  if (now !== next) status(!next ? tr("Hiding the panel...") : DRAWER_TITLES[next] ? tr("Showing %1...", DRAWER_TITLES[next]) : tr("Showing the panel..."));
  if (next === "prefs") buildPrefs();
  if (next === "docs") withDocs();
  if (next === "quickstart") needReference().then(() => { quickstart ??= createQuickstart($("quickstart-pane"), quickstartData, paneHooks); requestAnimationFrame(() => quickstart.render()); });
  // the Logs pane draws only while it shows (createLogs, above); the frame may come after it was closed again
  if (next === "logs") requestAnimationFrame(() => { if (panelNow() === "logs") logs.shown(); });
  else if (now === "logs") logs.hidden();
  showDebug(next === "debug");
  slide?.();
}
// A help pane comes up from the foot of the window and goes back down there (a wide screen; under Reduce animations it
// is there or gone at once). Only the grid's rows move, as when the divider is dragged: the panel is held at its full
// height and uncovered, so what is in it is laid out once and not at every frame. What is open is what was asked for
// from the start; a pane on its way out only stays drawn until it is down (body[data-leaving], style.css). Called
// before the change, it answers with what to do after it, or null. Asked again on the way, it turns round from there.
const PANEL_SLIDE_MS = 220;
let sliding = null, panelsReady = false;   // not as the page opens: a panel that was left open is there already
function panelSlide(now, next) {
  if (isPane(now) === isPane(next)) return null;
  const main = $("main"), drawer = $("drawer");
  const showing = () => Math.max(0, main.getBoundingClientRect().bottom - drawer.getBoundingClientRect().top);
  const from = sliding || isPane(now) ? showing() : 0, tall = drawer.offsetHeight;
  sliding?.();
  if (!panelsReady || phoneMedia.matches || motionPrefs.reduce || document.body.classList.contains("resizing")) return null;
  if (!isPane(next)) document.body.dataset.leaving = now;
  return () => {
    const opens = isPane(next), to = opens ? drawer.offsetHeight : 0;
    drawer.style.height = `${opens ? to : tall}px`;
    document.body.classList.add("panel-sliding");
    const rows = (h) => `minmax(0, 1fr) 6px ${h}px`;
    const move = main.animate({ gridTemplateRows: [rows(from), rows(to)] }, { duration: PANEL_SLIDE_MS, easing: "cubic-bezier(0.2, 0, 0, 1)" });
    const done = () => {
      if (sliding !== done) return;
      sliding = null;
      move.cancel();
      drawer.style.height = "";
      delete document.body.dataset.leaving;
      document.body.classList.remove("panel-sliding");   // last: the editor's foot is placed again as it goes (fit, below)
    };
    sliding = done;
    move.finished.then(done, () => {});
  };
}
// Debug, as native's: the engine's live metrics, SuperSonic's own <clockwork-metrics> reading its shared memory, a
// few times a second and only while the pane shows. The element comes with the engine (engine/), and wants the
// engine to read: until it runs, the element shows its panels with a dash for each value. Under them native's two OSC logs: what was sent in,
// every sender's (SuperSonic's out:osc, from its watcher on the ingress ring: the runtime's worker's sends too),
// written out here with the page's own decoder, since out:text leaves bundles out and everything the runtime sends
// is one; and what came back to this page (in, written out the same way). Both listen from the engine's boot
// (listenEngine), so what happened before the pane was opened is there to read when it is: a refusal from scsynth
// (/fail "/s_new", "out of real time memory") is heard as a sound missing, and the pane is opened after. Hidden, the
// logs keep the last 5000 entries a side and draw nothing (logs.js). The node tree native has there is the Threads
// pane's.
const oscLogs = createLogs(shadowPane($("debug-pane").querySelector(".debug-logs")), ["To SuperSonic", "From SuperSonic"], { shown: false });
let oscLogged = null;   // the engine the logs listen to
async function logOsc(engine) {
  if (!engine || oscLogged === engine) return;
  oscLogged = engine;
  const { decode } = await import(new URL("osc.js", location.href).href);
  engine.on?.("out:osc", (d) => {
    if (oscLogged !== engine) return;
    // how far ahead it is measured on the engine's clock, the one its time stamp is on, as it arrives here: Clockwork's
    // d.timestamp is the wall clock, which drifts from the audio clock (by the length of a stall, until Clockwork's
    // offset is back on the wall), and read against it a bundle in good time showed as late ("+-0.010s"). In the
    // plugin the page has no engine.clock (Clockwork's copies mode), and d.timestamp there is the time of the
    // engine's block that took the message.
    try { oscLogs.add("To SuperSonic", oscText(decode(d.oscData), engine.clock?.now?.() ?? d.timestamp ?? 0)); }
    catch (e) { oscLogs.add("To SuperSonic", `<${d.oscData?.length ?? "?"} bytes: ${describe(e)}>`); }
  });
  engine.on?.("in", (m) => { if (oscLogged === engine) oscLogs.add("From SuperSonic", Array.isArray(m) ? oscText(m) : String(m)); });
}
// the metrics' counts of trouble marked while they are 0, so the CSS lights only the ones that are not (the element
// writes its numbers in place, a few times a second)
let zerosMarked = false;
function markZeros(el) {
  if (zerosMarked) return;
  zerosMarked = true;
  const paint = () => { for (const v of el.querySelectorAll('.ssm-value[data-kind="error"]')) v.toggleAttribute("data-zero", /^[\s0.–-]*$/.test(v.textContent)); };
  new MutationObserver(paint).observe(el, { subtree: true, childList: true, characterData: true });
  paint();
}
// The metrics' panels laid out in columns (metrics-layout.js), the last of each made taller so they all end on one
// line. A row of the grid is 2px, and a panel spans its height, measured, plus the 6px between one panel and the one
// under it. A panel's height is its rows', which never wrap, so this runs as the panels are made (the element makes
// them again when it connects to an engine in another process), when the pane's width changes and when a font arrives,
// not as the numbers change. It is done in the next frame, not in the observer's callback: there, the list's new
// height can show or hide its scrollbar and resize the panels again in the same pass, which WebKit reports as an error
// ("ResizeObserver loop"). A phone keeps the grid's own two columns (style.css), the panels only spanned.
const PANEL_GAP = 6;
function packMetrics(el) {
  const rows = (h) => Math.ceil((h + PANEL_GAP) / 2);
  let due = false;
  const pack = () => {
    due = false;
    if (!el.clientWidth) return;   // the pane is shut
    const panels = [...el.children];
    for (const p of panels) { p.style.gridArea = ""; p.style.height = ""; }   // measured as they are by themselves
    el.style.gridTemplateColumns = "";   // the style sheet's: as many as there is room for
    const cards = panels.map((p) => ({ p, title: p.querySelector(".ssm-title")?.textContent, height: p.offsetHeight }));
    if (phoneMedia.matches) { for (const c of cards) c.p.style.gridRowEnd = `span ${rows(c.height)}`; return; }
    const cols = layoutOf(cards, getComputedStyle(el).gridTemplateColumns.split(" ").length, PANEL_GAP);
    el.style.gridTemplateColumns = `repeat(${cols.length}, minmax(0, 1fr))`;
    const end = Math.max(...cols.map((col) => col.reduce((sum, c) => sum + rows(c.height), 0)));
    cols.forEach((col, x) => {
      let y = 0;
      col.forEach((c, i) => {
        const last = i === col.length - 1, span = last ? end - y : rows(c.height);
        c.p.style.gridArea = `${y + 1} / ${x + 1} / span ${span} / auto`;
        if (last) c.p.style.height = `${span * 2 - PANEL_GAP}px`;
        y += span;
      });
    });
  };
  const fit = new ResizeObserver(() => { if (!due) { due = true; requestAnimationFrame(pack); } });
  const watch = () => { fit.disconnect(); fit.observe(el); for (const p of el.children) fit.observe(p); };
  new MutationObserver(watch).observe(el, { childList: true });
  watch();
}
let debugOn = false, debugLoaded = null;
function showDebug(on) {
  debugOn = on;
  const el = $("debug-pane").querySelector("clockwork-metrics");
  if (!on) { oscLogs.hidden(); return el.disconnect?.(); }
  requestAnimationFrame(() => { if (debugOn) oscLogs.shown(); });   // what waited while the pane was hidden, and the tails that follow the end go there
  // The element builds its panels from SuperSonic.getMetricsSchema(), a static, so they are drawn before any engine
  // runs: supersonic.js is the address sonic_pi.js imports it from, fetched once for both.
  debugLoaded ??= Promise.all([import(`${SUPERSONIC_BASE}supersonic.js`), import(`${SUPERSONIC_BASE}metrics_component.js`)])
    .then(([m]) => m.SuperSonic, (e) => { logs.add("Host", `the metrics did not load: ${describe(e)}`); return null; });
  debugLoaded.then((SuperSonic) => {
    if (!debugOn || !SuperSonic) return;
    if (el.hidden) { el.buildFromSchema(SuperSonic); el.hidden = false; markZeros(el); packMetrics(el); }
    if (engineRef) el.connect(engineRef, { refreshRate: 10 });
  });
}
/** What the panel shows now: "" (nothing), a pane's name, or "prefs". */
function panelNow() { return document.body.classList.contains("prefs-open") ? "prefs" : document.body.dataset.drawer || ""; }
/** What shows below the divider, and what its chevron brings back there: on a wide screen only ever a pane (the
    preferences open in the side column), on a phone the preferences too. */
function paneBelow() { const now = panelNow(); return phoneMedia.matches || isPane(now) ? now : ""; }
function lastBelow() { return (phoneMedia.matches && lastPanel) || lastPane; }
/** The panel shows this pane (or nothing, for ""); the help pane's own API. */
const openDrawer = (which) => setPanel(which);
/** The docs pane at a section (synths, fx, …) and a page of it. */
function showDocs(section, key = null) { openDrawer("docs"); withDocs((d) => d.show(section, key)); }
/** A pane's own button: it opens its pane, or puts it away when that is what shows. */
const toggleDrawer = (which) => setPanel(panelNow() === which ? "" : which);
/** The preferences, as a panel like the panes. */
function showPrefs(on) { if (on !== (panelNow() === "prefs")) setPanel(on ? "prefs" : ""); }
// Help, as native's: the help pane open or closed, on the pane it last showed; its rail picks the pane. From full size
// it steps back beside the code first, as the divider's chevron does, whose tooltip gives Help's shortcut; on a phone,
// where that would be a second tap to get back to the code, it goes straight away
$("btn-help").addEventListener("click", () => (panelFull && isPane(panelNow()) && !phoneMedia.matches ? choosePanelFull(false) : setPanel(isPane(panelNow()) ? "" : lastPane)));
// A first visit's help pane starts closed (the editor has the room), so its button says where help is: the Δ itself
// swelling out from it, again and again, and a note pointing at it, while the editor shows, until the pane has been
// opened once or the note put away, and never again after. The echo is the button's own (style.css, its --echo the
// Δ's own mask), growing out of the Δ's ink, not round its box. The note is a tooltip, as the button's own is drawn and
// placed (tooltip.js placeTip), that stays until it is put away.
// Before it, while the code is the starter, the note at Run that says how to start and stop (welcome.js): the one at
// Help comes when that has gone, unless Help has been found by then.
let helpHint = null;
function showHints() {
  if (store.get("sp-help-seen", false)) return;
  if (store.get("sp-welcome-seen", false) || editor.getCode() !== STARTER) { showHelpHint(); return; }
  helpHint = showWelcome({ editor, runButton: $("btn-run"), stopButton: $("btn-stop"), theme, hiddenBy: infoOpen,
    done(closed) { helpHint = null; store.set("sp-welcome-seen", true); if (!closed) showHints(); } });   // closed by hand, the one at Help is the next visit's
}
function showHelpHint() {
  const btn = $("btn-help"), glyph = btn.querySelector(".tb-glyph");
  const el = document.createElement("div");
  el.id = "help-hint";
  el.className = "sp-tip in interactive";
  el.setAttribute("role", "region");   // a part of the page by name, so a screen reader going from part to part comes to it
  el.setAttribute("aria-labelledby", "help-hint-title");
  el.innerHTML = `<div class="sp-tip-title"></div><button type="button" class="sp-mini-btn primary"></button>`;
  el.children[0].id = "help-hint-title";
  el.children[0].textContent = tr("Stuck? Press Δ for help.");
  el.children[1].textContent = tr("Got it");
  btn.style.setProperty("--echo", glyph.style.getPropertyValue("--icon"));
  btn.classList.add("hinting");
  el.hidden = true;   // until it is in its place
  document.body.appendChild(el);
  // followed each frame, not placed once: the toolbar's other parts change width (the engine's state, the time), so
  // the button moves along it with nothing resized to say so. Only while it can be seen (ui/shown.js), and resting
  // while the site's pages cover the editor: closing them wakes it (closeInfo)
  let at = "";
  const place = () => {
    if (infoOpen()) { el.hidden = true; at = ""; loop.rest(); return; }   // the editor's, not the site's pages'
    const r = btn.getBoundingClientRect(), contrast = theme.settings().scheme === "high_contrast";
    const now = `${r.left} ${r.top} ${r.width} ${r.height} ${contrast}`;
    if (now !== at) {
      at = now;
      el.hidden = false;
      el.classList.toggle("high-contrast", contrast);   // as the page's tooltips are (tooltip.js)
      placeTip(el, r);
    }
  };
  const loop = animateWhileShown(btn, place, { onStop: () => { el.hidden = true; at = ""; } });
  el.querySelector("button").addEventListener("click", () => helpHint.done());
  helpHint = { wake: () => loop.wake(), done() { loop.stop(); el.remove(); btn.classList.remove("hinting"); helpHint = null; store.set("sp-help-seen", true); } };
}

$("btn-prefs").addEventListener("click", () => setPanel(panelNow() === "prefs" ? "" : "prefs"));
for (const b of $("drawer-rail").querySelectorAll("[data-drawer]")) b.addEventListener("click", () => toggleDrawer(b.dataset.drawer));
// the hide grip says what it does from the panel's state, with the Help key after it, as native's does (updateHelpGripLabels)
// and so does the status line's chevron, which is there whether the panel is open or not
$("status-help").addEventListener("click", () => (paneBelow() ? setPanel("") : $("btn-help").click()));   // on a phone the preferences are below the code too
function paintGripTitles() {
  const prefs = paneBelow() === "prefs";
  const full = prefs ? tr("Make the preferences full size") : tr("Make the help panel full size");
  $("divider-full").title = full;
  $("divider-full").setAttribute("aria-label", full);
  const say = panelFull ? (prefs ? tr("Back to the code, with the preferences beside it") : tr("Back to the code, with the help panel beside it")) : paneBelow() ? tr("Hide the documentation and information panel") : tr("Show the documentation and information panel");
  const grip = $("divider-grip");
  grip.title = keys.title(say, "Help");
  grip.setAttribute("aria-label", say);
  $("status-help").setAttribute("aria-pressed", String(!!paneBelow()));
}
// The panel full size: the help pane over the whole of the code's room (the editor and the scope, log and cues
// beside it), for reading the docs or the cards at length. Up makes it so; down steps back, to beside the code, and
// from there (as before) away. On a phone what is opened again is the size it was left: the help panes until a reload,
// which comes back to the code, and the preferences for good, full size until made smaller. On a wide screen it opens beside the code
let panelFull = false;
const leftFull = { pane: false, prefs: store.get("sp-prefs-full", true) };
const comesBackFull = (what) => (what === "prefs" ? leftFull.prefs : isPane(what) && (phoneMedia.matches ? leftFull.pane : panelFull));
/** The player's own choice of size (the divider's chevrons, a drag), which is kept; setPanelFull alone is not. */
function choosePanelFull(on) {
  setPanelFull(on);
  if (panelNow() !== "prefs") { leftFull.pane = panelFull; return; }
  leftFull.prefs = panelFull;
  store.set("sp-prefs-full", panelFull);
}
function setPanelFull(on) {
  on = on && !!paneBelow();
  if (on === panelFull) return;
  panelFull = on;
  document.body.classList.toggle("panel-full", on);
  paintGripTitles();
  if (isPane(panelNow())) status(on ? tr("Help panel full size...") : tr("Help panel beside the code..."));
  requestAnimationFrame(() => { quickstart?.render(); window.dispatchEvent(new Event("resize")); });   // the cards and the threads' canvases size themselves to the room
}
// the divider's chevrons: down puts the panel away (from full size, back beside the code first) and brings it back;
// up makes it full size
const toggleBottom = () => (panelFull ? choosePanelFull(false) : setPanel(paneBelow() ? "" : lastBelow()));
const growBottom = () => choosePanelFull(true);
for (const [id, act] of [["divider-grip", toggleBottom], ["divider-full", growBottom]]) $(id).addEventListener("keydown", (e) => { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); act(); } });
setPanel(store.get("sp-drawer", ""));   // a pane, not the preferences (those are for the session they are opened in); a first visit none, the editor the room
panelsReady = true;

// ── Dividers: drag to resize ──────────────────────────────────────────────

// twice(act): an onTap's answer to the second of two quick taps on the bar itself. Counted here, as Safari on a touch
// screen sends no dblclick where a drag has taken the touch
function twice(act) {
  let last = -Infinity;
  return () => { const now = performance.now(), second = now - last < 400; last = second ? -Infinity : now; if (second) act(); };
}
// onTap(target): the pointer went down and up without moving (a finger wobbles a few px)
function dragDivider(handle, onMove, onDone, onTap) {
  handle.addEventListener("pointerdown", (e) => {
    if (e.button > 0) return;
    sliding?.();   // a panel on its way is there
    e.preventDefault();   // a resize, never the page's own drag: no text selected, no link or card picked up
    handle.setPointerCapture(e.pointerId);
    handle.classList.add("dragging");
    document.body.classList.add("resizing");
    const x0 = e.clientX, y0 = e.clientY, target = e.target;
    let moved = false;
    const move = (m) => {
      if (!moved && Math.hypot(m.clientX - x0, m.clientY - y0) < 4) return;
      moved = true;
      onMove(m);
    };
    const up = () => {
      handle.classList.remove("dragging");
      document.body.classList.remove("resizing");
      handle.removeEventListener("pointermove", move);
      handle.removeEventListener("pointerup", up);
      handle.removeEventListener("pointercancel", up);
      if (moved) onDone(); else onTap?.(target);
    };
    handle.addEventListener("pointermove", move);
    handle.addEventListener("pointerup", up);
    handle.addEventListener("pointercancel", up);
  });
}

const mainGrid = $("main");
// The splits are shares of the room, not pixels: the browser's zoom and the window change the room, and pixels saved
// in a bigger one would push the code under its least and the panes past the window's foot. Each is drawn within
// what leaves the others theirs (style.css #main, scopeMax), so no size a split was given can hide a control.
const sizes = store.get("sp-sizes", {});
delete sizes.editor; delete sizes.drawer; delete sizes.scope;   // what were pixels: gone at the next save
const share = (f) => Math.round(Math.max(0, Math.min(1, f)) * 1000) / 1000;
const showEditorShare = () => { if (sizes.editorShare) mainGrid.style.setProperty("--editor-size", `min(max(200px, ${sizes.editorShare * 100}%), calc(100% - 266px))`); };
let roomWas = null;   // the help pane's height before an opened-out instrument raised it (docsHooks.room)
const showDrawerShare = () => { if (sizes.drawerShare) mainGrid.style.setProperty("--drawer-size", `${sizes.drawerShare * 100}%`); };   // on the grid, which alone reads it (style.css @property --drawer-size)
showEditorShare();
showDrawerShare();
dragDivider($("panel-divider"), (m) => {
  const box = mainGrid.getBoundingClientRect();
  sizes.editorShare = share((m.clientX - box.left) / Math.max(1, box.width));
  showEditorShare();
}, () => store.set("sp-sizes", sizes), (target) => { if ($("side-grip").contains(target)) toggleSide(); else sideTwice(); });
const sideTwice = twice(() => toggleSide());   // two taps on the bar do as its grip does
// The side column (the scope, the log, the cues and the metronome) hides and comes back from the grip on its divider,
// as the bottom panel does from its own, and stays as it was left. The preferences open in the column's place
// whether it is hidden or not (style.css body.side-shut).
const showSide = (on) => {
  document.body.classList.toggle("side-shut", !on);
  const grip = $("side-grip"), words = on ? tr("Hide the scope, log and cues") : tr("Show the scope, log and cues");
  grip.setAttribute("aria-expanded", String(on));
  grip.title = words;
  grip.setAttribute("aria-label", words);
};
const toggleSide = () => { const on = document.body.classList.contains("side-shut"); showSide(on); store.set("sp-side-shown", on); };
showSide(store.get("sp-side-shown", true));
$("side-grip").addEventListener("keydown", (e) => { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); toggleSide(); } });
// dragged down to within 70px of the bottom, the panel hides; dragged back up, it shows. The divider keeps its place
// under the pointer from where it was taken hold of
let belowDivider = Infinity, heldAt = 0;
const bottomDrag = {
  start: (e) => { belowDivider = Infinity; heldAt = $("drawer-divider").getBoundingClientRect().bottom - e.clientY; },
  move: (m) => {
    const box = mainGrid.getBoundingClientRect();
    belowDivider = box.bottom - (m.clientY + heldAt);
    if (panelFull) choosePanelFull(false);   // dragged from full size, it goes with the finger
    if (belowDivider > 70 && !paneBelow()) setPanel(lastBelow());   // dragged back up: what it had returns
    sizes.drawerShare = share(Math.max(120, Math.min(box.height - 90, belowDivider)) / Math.max(1, box.height));
    showDrawerShare();
  },
  done: () => {
    // dragged to the top of a phone, where there is no room for both: full size, as the up chevron makes it
    if (phoneMedia.matches && belowDivider < Infinity && belowDivider > mainGrid.getBoundingClientRect().height - 130) choosePanelFull(true);
    if (belowDivider <= 70 && paneBelow()) setPanel("");   // dragged to the foot: away, as the chevron puts it
    store.set("sp-sizes", sizes);
    quickstart?.render();
  },
};
const bottomTwice = twice(() => setPanel(paneBelow() ? "" : lastBelow()));   // two taps on the bar put the panel away, or bring it back
$("drawer-divider").addEventListener("pointerdown", bottomDrag.start);
dragDivider($("drawer-divider"), bottomDrag.move, bottomDrag.done, (target) => { if ($("divider-grip").contains(target)) toggleBottom(); else if ($("divider-full").contains(target)) growBottom(); else bottomTwice(); });
// On a wide screen the bar along the foot of the code is the divider too: the buffers' (a press on a buffer chooses it,
// a drag from one moves the bar) and the metronome's, but not its controls, which have drags of their own. It is a drag
// once the pointer has moved, and until then the press is whatever is under it's
// The status line, at every width, draws the panel up from the foot of the window while it is shut. Two taps on it put
// the panel away as well as bring it back: it stays where it is, so the pointer need not move between them
for (const bar of [$("editor-foot"), document.querySelector("#link-section > .link-bar"), $("statusbar")]) {
  const control = (target) => target.closest("button, input, [role=slider], .lk-level-col");
  bar.addEventListener("mousedown", (e) => { if (!phoneMedia.matches && !control(e.target)) e.preventDefault(); });   // the code keeps the focus
  bar.addEventListener("pointerdown", (e) => {
    const divider = $("drawer-divider"), onControl = control(e.target);
    if (e.button > 0 || !e.isPrimary || (bar !== $("statusbar") && phoneMedia.matches) || (onControl && bar !== $("editor-foot")) || getComputedStyle(divider).display === "none") return;
    const tapsOnly = bar === $("statusbar") && !!paneBelow();   // the open panel is sized from its own divider
    let moved = false;
    const move = (m) => {
      if (!moved) {
        if (Math.abs(m.clientY - e.clientY) < (e.pointerType === "touch" ? 10 : 4)) return;   // a finger's tap wobbles
        moved = true;
        if (tapsOnly) return;
        sliding?.();
        bottomDrag.start(e);
        bar.setPointerCapture(e.pointerId);
        divider.classList.add("dragging");
        document.body.classList.add("resizing");
      }
      if (!tapsOnly) bottomDrag.move(m);
    };
    const up = (u) => {
      for (const [type, act] of [["pointermove", move], ["pointerup", up], ["pointercancel", up]]) window.removeEventListener(type, act);
      if (!moved) { if (!onControl && u.type === "pointerup") bottomTwice(); return; }
      if (tapsOnly) return;
      divider.classList.remove("dragging");
      document.body.classList.remove("resizing");
      const swallow = (c) => { c.stopPropagation(); c.preventDefault(); };   // the click a drag from a buffer ends in: not a choice of it
      window.addEventListener("click", swallow, { capture: true, once: true });
      setTimeout(() => window.removeEventListener("click", swallow, { capture: true }));
      bottomDrag.done();
    };
    for (const [type, act] of [["pointermove", move], ["pointerup", up], ["pointercancel", up]]) window.addEventListener(type, act);
  });
}
// The sidebar's splitters, as native's: the scope's height, and the log's share of the room the log and the cues have,
// remembered. Dragged, or from the keyboard, its arrows a step at a time (each a separator a screen reader can move).
const sidebar = $("sidebar"), scopeDivider = $("scope-divider"), logDivider = $("log-divider");
const laidOut = (id) => $(id).offsetHeight > 0;
// The scope gives up its height before the log and the cues give up theirs, as native keeps its log readable beside a
// scope that has a least: the panes under it keep a head and five lines each (PANE_HEAD, their body's padding, five of
// its lines) where the room allows; where it does not, the scope is at its least and they share the rest; and where
// even their heads would not fit beside that, the scope gives up the rest of its height before anything is cut off.
const SCOPE_LEAST = 40, PANE_HEAD = 30;
const paneFloor = () => PANE_HEAD + 14 + 5 * (parseFloat(getComputedStyle($("log")).lineHeight) || 18);
function scopeMax() {
  const panes = ["log-section", "cue-section"].filter(laidOut).length;
  // what the column holds besides the scope and the two panes: the scope's head, the dividers, the metronome
  // (not the preferences while they cover the column: they take no room in it then)
  const fixed = [...sidebar.children].reduce((sum, el) => sum + (/^(scope|log|cue)-section$/.test(el.id) || getComputedStyle(el).position === "absolute" ? 0 : el.offsetHeight), 0);
  const room = sidebar.clientHeight - fixed - $("scope-section").querySelector(".pane-head").offsetHeight;
  const roomy = room - panes * paneFloor();
  return Math.max(0, roomy >= SCOPE_LEAST ? roomy : Math.min(SCOPE_LEAST, room - panes * PANE_HEAD));
}
// the scope drawn at a height, no taller than scopeMax allows; the height it was drawn at
function showScopeHeight(px) {
  const max = scopeMax(), least = Math.min(SCOPE_LEAST, max), h = Math.round(Math.min(max, Math.max(SCOPE_LEAST, px)));
  sidebar.style.setProperty("--scope-height", `${h}px`);
  scopeDivider.setAttribute("aria-valuemin", String(Math.round(least)));
  scopeDivider.setAttribute("aria-valuemax", String(Math.round(max)));
  scopeDivider.setAttribute("aria-valuenow", String(h));
  scopeDivider.setAttribute("aria-valuetext", tr("Scope %1 pixels high", h));
  return h;
}
// the scope given a height: kept as its share of the side column's
function setScopeHeight(px) {
  scopeBox.classList.remove("half");   // a height of its own, not the tap's half (the tap halves it again)
  scopeBox.setAttribute("aria-pressed", "false");
  sizes.scopeShare = share(showScopeHeight(px) / Math.max(1, sidebar.clientHeight));
}
function setLogShare(f) {
  sizes.logShare = Math.round(Math.max(0.05, Math.min(0.95, f)) * 100) / 100;
  sidebar.style.setProperty("--log-share", String(sizes.logShare));
  sidebar.style.setProperty("--cue-share", String(1 - sizes.logShare));
  sayLogShare(sizes.logShare);
}
// where the divider is, for a screen reader
function sayLogShare(f) {
  logDivider.setAttribute("aria-valuemin", "0");
  logDivider.setAttribute("aria-valuemax", "100");
  logDivider.setAttribute("aria-valuenow", String(Math.round(f * 100)));
  logDivider.setAttribute("aria-valuetext", tr("Log %1%, cues %2%", Math.round(f * 100), Math.round((1 - f) * 100)));
}
// The height the scope would have: the tap's half, its share of the side column once dragged, else a fifth of the
// window's or so (60 to 230px, as style.css draws it before this has run)
const scopeWanted = () => scopeBox.classList.contains("half") ? 110
  : sizes.scopeShare ? sizes.scopeShare * sidebar.clientHeight : Math.min(230, Math.max(60, 0.22 * innerHeight));
// the side column laid out again: on load, whenever its height changes (a zoom, the window, a panel opening below it),
// and when what is in it changes (the log or the cues shown or hidden, the scope's half)
function layOutSide() { if (sidebar.clientHeight > 0) showScopeHeight(scopeWanted()); }
const sideSizes = new ResizeObserver(layOutSide);
sideSizes.observe(sidebar);
sideSizes.observe($("prefs-pane"));   // open, it takes some of the column's room
if (sizes.logShare) setLogShare(sizes.logShare); else sayLogShare(1.6 / 2.6);   // never moved: as style.css has them (--log-share, --cue-share)
const logShareAt = (y) => { const a = $("log-section").getBoundingClientRect(), b = $("cue-section").getBoundingClientRect(); return (y - a.top) / Math.max(1, b.bottom - a.top); };
dragDivider(scopeDivider, (m) => setScopeHeight(m.clientY - scopeBox.getBoundingClientRect().top), () => store.set("sp-sizes", sizes));
dragDivider(logDivider, (m) => setLogShare(logShareAt(m.clientY)), () => store.set("sp-sizes", sizes));
for (const [divider, nudge] of [
  [scopeDivider, (d) => setScopeHeight(scopeBox.offsetHeight + d * 10)],
  [logDivider, (d) => setLogShare(logShareAt($("log-divider").getBoundingClientRect().top) + d * 0.05)],
]) {
  divider.addEventListener("keydown", (e) => {
    const d = { ArrowUp: -1, ArrowDown: 1 }[e.key];
    if (!d) return;
    e.preventDefault();
    nudge(d);
    store.set("sp-sizes", sizes);
  });
}
// ── Scope ─────────────────────────────────────────────────────────────────

// each view: its id, its name, native's glyph for it, and what it shows (native's descriptions where it has one)
const SCOPE_MODES = [["bars", tr("Bars"), "scope-levels", tr("A level meter per channel, then each channel's peaks as bars")], ["wave", tr("Wave"), "scope-mono", tr("The left and right channels combined into one wave")],
  ["stereo", tr("Stereo"), "scope-stereo", tr("Two independent scopes for the left and right channels")], ["lissajous", tr("Lissajous"), "scope-lissajous", tr("Illustrates the phase relationship between the left and right channels")],
  ["line", trc("scope view", "Line"), "scope-line", tr("Everything playing as one thin line across the top bar, the log taking the scope's room")]];   // the bar's scope (navScope below): a kind as the others are, off when the scopes are
// the Link metronome and time warp strip, shown unless turned off, and the caret's line and position, hidden until asked for (preferences)
document.body.classList.toggle("no-metro", !store.get("sp-metro-shown", true));
document.body.classList.toggle("no-caret-pos", !store.get("sp-caret-pos-shown", false));
// the blocks' guides, in the editor and a card's (style.css .sp-block-guide), shown unless turned off
document.body.classList.toggle("no-guides", !store.get("sp-block-guides", true));
// the caret's line's outline (style.css .sp-caret-lead), in the accent unless asked for in grey
document.body.classList.toggle("grey-line", !store.get("sp-line-outline-accent", true));
const paintScopeShown = () => $("btn-scope").classList.toggle("on", !document.body.classList.contains("no-scope"));
document.body.classList.toggle("no-scope", !store.get("sp-scope-shown", true));
paintScopeShown();
$("btn-scope").addEventListener("click", () => {
  document.body.classList.toggle("no-scope");
  store.set("sp-scope-shown", !document.body.classList.contains("no-scope"));
  paintScopeShown();
  status(document.body.classList.contains("no-scope") ? tr("Hiding audio oscilloscopes...") : tr("Showing audio oscilloscopes..."));
});
const saveScope = () => store.set("sp-scope", { mode: scope.mode, lineWidth: scope.lineWidth, glow: scope.glow, trail: scope.trail });
const paintScopeMode = () => {
  $("btn-scope-mode").textContent = SCOPE_MODES.find(([m]) => m === scope.mode)?.[1] ?? tr("Bars");
  document.body.classList.toggle("scope-line", scope.mode === "line");   // the pane down to its head, the bar's line up (style.css)
};
$("btn-scope-mode").addEventListener("click", () => {
  const i = SCOPE_MODES.findIndex(([m]) => m === scope.mode);
  scope.mode = SCOPE_MODES[(i + 1) % SCOPE_MODES.length][0];
  paintScopeMode();
  saveScope();
  buildPrefs();
});
paintScopeMode();
// the scope's size, a tap or Enter or Space: full, or half height
const toggleScopeSize = () => { scopeBox.setAttribute("aria-pressed", String(scopeBox.classList.toggle("half"))); layOutSide(); };
scopeBox.addEventListener("click", toggleScopeSize);
scopeBox.addEventListener("keydown", (e) => { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); toggleScopeSize(); } });
theme.onChange(() => { if (!scope.running) scope.drawSilent(); });

// ── The Link strip: the tempo, tap tempo and the global time warp ─────────
// As native's SonicPiMetro, without the network: joining Ableton Link is
// native-only, but Link's timeline is the runtime's and SuperSonic's clock's,
// so setting the tempo, tapping it and warping time all work. Before the
// engine boots the values wait here, and the session takes them when it is made.
// The tempo the page starts at: a DAW's usual, so a program plays here at the pace it would in the plugin beside a
// host left as it came. The runtime's own start is 60 (adapter.rb boot_native), so a new session is told.
const START_BPM = 120;
const linkState = { bpm: START_BPM, warp: 0 };
const bpmField = $("lk-bpm"), warpField = $("lk-warp"), warpSlider = $("lk-warp-slider");
// A narrow page has no side column for the metronome, drive and volume to stand in. There they are a strip under the
// code, shown and hidden by a toggle in the buffers' row (buffer-tabs.js's place for it; style.css), named for the
// strip, its face the strip's Level meter in small (levels.js, drawn with it below): it said the tempo once, and read
// as the tempo's alone, and the icons tried read as cheesy (Sam, 13 Dec 2026). A wide page has the strip in view in
// the side column, and no toggle in the row.
const metroToggle = Object.assign(document.createElement("button"), { type: "button", className: "metro-toggle" });
const metroMeter = Object.assign(document.createElement("canvas"), { className: "metro-meter" });
metroMeter.setAttribute("aria-hidden", "true");
metroToggle.append(metroMeter);
metroToggle.setAttribute("aria-controls", "link-section");
metroToggle.setAttribute("aria-pressed", "false");
// its colour, for its meter: read again only as it changes (a press, its hover come or gone, the theme), not each frame
let metroInk = "";
const reinkMetro = () => { metroInk = ""; paintLevels(); };
metroToggle.addEventListener("click", () => { metroToggle.setAttribute("aria-pressed", String(document.body.classList.toggle("metro-open"))); reinkMetro(); });
metroToggle.addEventListener("transitionend", reinkMetro);
document.querySelector("#buffer-tabs .metro-slot").append(metroToggle);
let tempoIsHosts = false;   // a plugin whose host leads the tempo (hostLeadsTempo)
// named as the toolbar's toggles are (index.html #btn-scope): the strip's heading its name, "Show" it in its tip's
// heading, and what it shows and hides its tip. Again when the plugin names the strip for its host's tempo
const nameMetroToggle = () => {
  const strip = $("link-section"), name = strip.querySelector(".pane-head span").textContent;
  metroToggle.setAttribute("aria-label", name);
  metroToggle.dataset.tipTitle = tempoIsHosts ? tr("Show Tempo, Drive & Volume") : tr("Show Metronome, Drive & Volume");
  metroToggle.title = tempoIsHosts ? tr("Toggle visibility of the host's tempo, drive, volume and global time warp") : tr("Toggle visibility of metronome, drive, volume and global time warp");
};
nameMetroToggle();
const placeMetro = () => {
  const strip = $("link-section"), home = phoneMedia.matches ? $("editor-column") : sidebar;
  if (strip.parentElement === home) return;
  if (home === sidebar) sidebar.insertBefore(strip, $("prefs-pane")); else home.append(strip);
};
phoneMedia.addEventListener("change", placeMetro);
placeMetro();
// The time warp and Drive, set and then left, are in a row over the tempo's, brought and put away by the chevron at the
// bar's right end and left as it was. A phone's meter button shows both rows at once, and has no chevron.
const warpMore = $("lk-more");
function showWarpRow(on, chosen = false) {
  document.body.classList.toggle("warp-shut", !on);
  warpMore.setAttribute("aria-expanded", String(on));
  if (chosen) store.set("sp-warp-row", on);
}
showWarpRow(store.get("sp-warp-row", false));
warpMore.title = `${$("lk-warp").dataset.tipTitle} · ${$("lk-drive").dataset.tipTitle}`;   // what the row holds, in their own names
warpMore.setAttribute("aria-label", warpMore.title);
warpMore.addEventListener("click", () => showWarpRow(document.body.classList.contains("warp-shut"), true));
const cue = (field) => { field.classList.add("lk-cue"); setTimeout(() => field.classList.remove("lk-cue"), 250); };
// a field shows its value unless something typed there is not yet set: a tap,
// the wheel or a program changes it while it only has the focus
const paint = (field, text) => {
  if (field.dataset.edited) return;
  field.value = text;
  if (document.activeElement === field) field.select();
};
const paintBpm = () => paint(bpmField, `${+linkState.bpm.toFixed(2)} bpm`);
const paintWarp = () => {
  paint(warpField, `${linkState.warp > 0 ? "+" : ""}${linkState.warp} ms`);
  warpSlider.value = String(linkState.warp);
};
// In a plugin whose host has said its tempo, the tempo is the host's: said on every block, so one set here would last
// until the next. The strip shows it and offers no way to set it: no Tap, and a field that is read, not written. A
// host with no transport says none, and the strip stays Sonic Pi's own. The time warp is the plugin's either way.
function hostLeadsTempo() {
  if (tempoIsHosts) return;
  tempoIsHosts = true;
  document.body.classList.add("host-tempo");
  $("lk-tap").hidden = true;
  bpmField.readOnly = true;
  bpmField.tabIndex = -1;
  bpmField.setAttribute("aria-label", tr("The host's tempo"));
  bpmField.title = tr("Sonic Pi automatically syncs to your DAW's tempo. Use your DAW's controls to change the tempo.");
  delete bpmField.dataset.tipTitle;
  const head = document.querySelector("#link-section .pane-head span");
  if (head) head.textContent = tr("Tempo, drive & volume");
  $("link-section").setAttribute("aria-label", tr("The host's tempo, drive, volume and global time warp"));
  nameMetroToggle();
}
// fromProgram: the tempo a program set (set_link_bpm!), which the runtime already has
function setLinkBpm(bpm, fromProgram = false) {
  if (!Number.isFinite(bpm)) return paintBpm();
  const next = Math.min(999, Math.max(20, bpm));                     // native's BPMScrubWidget range
  if (next === linkState.bpm) return paintBpm();
  linkState.bpm = next;
  paintBpm();
  cue(bpmField);
  if (fromProgram) session?.followLinkBpm(next); else session?.setLinkBpm(next);
}
// The Global Time Warp's range is the slider's (index.html, lk-warp-slider): the field and a warp the plugin kept are
// held to it, as the runtime holds every warp to it (Scheduler::TIME_WARP_MIN/MAX).
const warpInRange = (ms) => Math.round(Math.min(Number(warpSlider.max), Math.max(Number(warpSlider.min), ms)));
function setTimeWarp(ms) {
  if (!Number.isFinite(ms)) return paintWarp();
  linkState.warp = warpInRange(ms);
  paintWarp();
  session?.setTimeWarp(linkState.warp);
}

// A field that scrubs as native's do: drag up or down a step every 2px, the
// wheel and the arrow keys a step, Return sets what was typed, Escape puts it
// back, a double-click resets it. A tap or click without a drag edits the text.
// A read-only field (the plugin's tempo, when its host says it: hostLeadsTempo) is shown, not set: it takes the pointer
// for its tip, and a press, a drag, a scroll or a double click on it does nothing, a press not even put a caret in it.
function scrubField(field, { get, set, reset, parse, repaint }) {
  field.addEventListener("pointerdown", (e) => {
    if (field.readOnly) { e.preventDefault(); return; }
    if (document.activeElement === field) return;
    const y0 = e.clientY, v0 = get();
    let dragged = false;
    const move = (m) => {
      if (!dragged && Math.abs(m.clientY - y0) < 3) return;
      if (!dragged) { dragged = true; field.setPointerCapture(e.pointerId); }
      set(v0 + Math.trunc((y0 - m.clientY) / 2));
    };
    const up = () => {
      field.removeEventListener("pointermove", move);
      field.removeEventListener("pointerup", up);
      field.removeEventListener("pointercancel", up);
    };
    field.addEventListener("pointermove", move);
    field.addEventListener("pointerup", up);
    field.addEventListener("pointercancel", up);
    e.preventDefault();                               // no focus yet: a drag is not an edit
    field.addEventListener("pointerup", () => { if (!dragged) { field.focus(); field.select(); } }, { once: true });
  });
  field.addEventListener("wheel", (e) => { if (field.readOnly) return; e.preventDefault(); set(get() + (e.deltaY < 0 ? 1 : -1)); }, { passive: false });
  field.addEventListener("keydown", (e) => {
    if (e.key === "ArrowUp" || e.key === "ArrowDown") { e.preventDefault(); set(get() + (e.key === "ArrowUp" ? 1 : -1)); }
    else if (e.key === "Enter") { e.preventDefault(); set(parse(field.value)); field.blur(); }
    else if (e.key === "Escape") { delete field.dataset.edited; repaint(); field.blur(); }
  });
  field.addEventListener("input", () => { field.dataset.edited = "1"; });
  field.addEventListener("blur", () => { delete field.dataset.edited; repaint(); });
  field.addEventListener("change", () => set(parse(field.value)));
  field.addEventListener("dblclick", (e) => { e.preventDefault(); if (!field.readOnly) set(reset); field.blur(); });
}
const number = (text) => parseFloat(String(text).replace(/[^0-9.+-]/g, ""));
scrubField(bpmField, { get: () => Math.round(linkState.bpm), set: (v) => { if (tempoIsHosts) paintBpm(); else setLinkBpm(v); }, reset: START_BPM, parse: number, repaint: paintBpm });
scrubField(warpField, { get: () => linkState.warp, set: (v) => setTimeWarp(v), reset: 0, parse: number, repaint: paintWarp });
warpSlider.addEventListener("input", () => setTimeWarp(Number(warpSlider.value)));

// Drive and Volume, as native's Output (Settings), either side of the main limiter, in the order the sound passes them:
// Drive, the block with its number, the gain into it, 25% to 400%, 100% leaving the mix untouched; Volume, the bar on
// the Level meter, the level after it, 0 to 100%. As native's, every step reaches the runtime's mixer at once
// (session.setVolume and setDrive, as native's /mixer-output-volume and /mixer-drive reach its server); a program's
// set_volume! and set_drive! move them as they sound (onRecord), and are not sent back; and they are kept for the next
// visit (native's prefs output-volume and drive-pct, 100 and 192 until set: native's Drive starts at 192%).
const VOLUME = { least: 0, most: 100, rest: 100, key: "sp-output-volume" };
const DRIVE = { least: 25, most: 400, rest: 192, key: "sp-drive-pct" };
const keptPct = (range) => { const v = Number(store.get(range.key, range.rest)); return Number.isFinite(v) ? Math.round(Math.min(range.most, Math.max(range.least, v))) : range.rest; };
const driveBlock = $("lk-drive"), driveText = driveBlock.querySelector(".lk-dial-text"), volumeSlider = $("lk-volume");
let volume = keptPct(VOLUME), drive = keptPct(DRIVE);
// Volume's fader is on the meter, on the meter's scale (levels.js faderAt): the slider's value is its place along its
// travel, in thousandths. A drag leaves the slider where the hand has it (fromSlider); the meter draws the fader.
function paintVolume(fromSlider = false) {
  if (!fromSlider) volumeSlider.value = String(Math.round(faderAt(volume / 100) * 1000));
  requestAnimationFrame(() => paintLevels());
  volumeSlider.setAttribute("aria-valuetext", `${volume}%`);
}
function paintDrive() {
  // how far up its five slants are filled (style.css .lk-dial): by ratio, so 100% (the mix untouched) is half way, 25% none and 400% all
  const up = (Math.log(drive / DRIVE.least) / Math.log(DRIVE.most / DRIVE.least)) * 5, full = Math.min(4, Math.floor(up));
  for (const [name, value] of [["--full", full], ["--part", full < 4 ? up - full : 0], ["--hot", Math.max(0, up - 4)]]) driveBlock.style.setProperty(name, value.toFixed(3));
  driveText.textContent = String(drive);   // the number alone, as native's dial
  driveBlock.setAttribute("aria-valuenow", String(drive));
  driveBlock.setAttribute("aria-valuetext", `${drive}%`);
}
// fromProgram: what a program set (set_volume!, set_drive!), which the runtime already has
function setVolume(pct, fromProgram = false, fromSlider = false) {
  const next = Math.round(Math.min(VOLUME.most, Math.max(VOLUME.least, pct)));
  if (!Number.isFinite(next) || next === volume) return paintVolume(fromSlider);
  volume = next;
  paintVolume(fromSlider);
  store.set(VOLUME.key, volume);
  if (!fromProgram) session?.setVolume(volume / 100);
}
function setDrive(pct, fromProgram = false) {
  const next = Math.round(Math.min(DRIVE.most, Math.max(DRIVE.least, pct)));
  if (!Number.isFinite(next) || next === drive) return paintDrive();
  drive = next;
  paintDrive();
  store.set(DRIVE.key, drive);
  if (!fromProgram) session?.setDrive(drive / 100);
}
volumeSlider.addEventListener("input", () => setVolume(gainAt(Number(volumeSlider.value) / 1000) * 100, false, true));
// Drive's slants: dragged up (or to the right) it rises, down (or left) it falls, from where it was: its whole range
// in 160px, by ratio as it is drawn, so it fills evenly under the hand; Shift a tenth of that. The wheel and the arrow keys step it; a double-click types one.
const DRIVE_PER_PX = Math.log(DRIVE.most / DRIVE.least) / 160;
let turning = null;
driveBlock.addEventListener("pointerdown", (e) => {
  if (e.target.closest(".lk-dial-edit")) return;
  e.preventDefault();
  driveBlock.classList.add("lk-by-pointer");
  driveBlock.focus();
  driveBlock.setPointerCapture(e.pointerId);
  turning = { x: e.clientX, y: e.clientY, carried: drive };
});
driveBlock.addEventListener("pointermove", (e) => {
  if (!turning) return;
  const moved = (e.clientX - turning.x) - (e.clientY - turning.y);
  turning.x = e.clientX; turning.y = e.clientY;
  turning.carried = Math.min(DRIVE.most, Math.max(DRIVE.least, turning.carried * Math.exp(moved * DRIVE_PER_PX * (e.shiftKey ? 0.1 : 1))));
  setDrive(turning.carried);
});
const letGo = () => { turning = null; };
driveBlock.addEventListener("blur", () => driveBlock.classList.remove("lk-by-pointer"));
driveBlock.addEventListener("keydown", () => driveBlock.classList.remove("lk-by-pointer"));
driveBlock.addEventListener("pointerup", letGo);
driveBlock.addEventListener("pointercancel", letGo);
driveBlock.addEventListener("wheel", (e) => { e.preventDefault(); setDrive(drive + (e.deltaY < 0 ? 1 : -1) * (e.shiftKey ? 1 : 5)); }, { passive: false });
driveBlock.addEventListener("keydown", (e) => {
  const step = { ArrowUp: 1, ArrowRight: 1, ArrowDown: -1, ArrowLeft: -1, PageUp: 10, PageDown: -10 }[e.key];
  if (step) { e.preventDefault(); setDrive(drive + step); }
  else if (e.key === "Home" || e.key === "End") { e.preventDefault(); setDrive(e.key === "Home" ? DRIVE.least : DRIVE.most); }
});
driveBlock.addEventListener("dblclick", () => {
  if (driveBlock.querySelector(".lk-dial-edit")) return;
  const edit = Object.assign(document.createElement("input"), { className: "lk-dial-edit", value: String(drive), inputMode: "numeric" });
  edit.setAttribute("aria-label", tr("Drive in percent"));
  const done = (keep) => { if (keep) setDrive(Number(edit.value.replace(/[^0-9.]/g, "")) || drive); edit.remove(); driveBlock.classList.remove("lk-typing"); driveBlock.focus(); };
  edit.addEventListener("keydown", (k) => { k.stopPropagation(); if (k.key === "Enter") done(true); else if (k.key === "Escape") done(false); });
  edit.addEventListener("blur", () => { if (edit.isConnected) done(false); });
  driveBlock.classList.add("lk-typing");
  driveBlock.append(edit);
  edit.focus();
  edit.select();
});
paintVolume();
paintDrive();
// The Level meter above Drive (levels.js): the output's peak and, past its 0 dB line, how hard the main limiter is
// cutting, read from what the mixer copies of its limiter's input. A window is new sound only when its write position
// has moved (the engine writes its output's window on every block, silence too). Drawn while it shows, resting once
// it has been out for half a second, as the bar's scope does; a sound wakes it (onRecord). The narrow page's toggle for
// the strip has it in small (metroMeter), drawn by the same steps while either shows.
const levelsMeter = { canvas: $("lk-levels"), st: newLevels(), engine: null, at: { out: null, pre: null }, last: 0, quiet: 0 };
const freshPeaks = (win, key) => {
  if (!win || win.writePosition === levelsMeter.at[key]) return null;
  levelsMeter.at[key] = win.writePosition;
  return windowPeaks(win);
};
function attachLevels(engine) {
  const first = !levelsMeter.engine;
  levelsMeter.engine = engine;
  if (!first) return;   // the loop reads levelsMeter.engine as it stands: one loop, whatever engine
  const step = (t) => {
    if (t === levelsMeter.last) return;   // both shown: one step a frame
    const e = levelsMeter.engine, ms = levelsMeter.last ? t - levelsMeter.last : 0;
    levelsMeter.last = t;
    const out = freshPeaks(e.getDeviceScope(0, 1024), "out"), pre = freshPeaks(e.getTap?.(PRE_LIMITER_TAP, 1024), "pre");
    const lit = stepLevels(levelsMeter.st, out, pre, ms, toDb(volume / 100));   // Volume, after the limiter, lowers the ceiling the output is held at
    paintLevels();
    levelsMeter.quiet = lit ? 0 : levelsMeter.quiet + 1;
    if (levelsMeter.quiet > 30) { loops.forEach((l) => l.rest()); levelsMeter.last = 0; }
  };
  const loops = [levelsMeter.canvas, metroMeter].map((c) => animateWhileShown(c, step));
  levelsMeter.wake = () => { levelsMeter.quiet = 0; loops.forEach((l) => l.wake()); };
}
// the meter is Volume's whole box, so it is drawn from the start, unlit, before there is an engine to read: once the
// page is laid out, and again when its colours or its width change. The toggle's is in the toggle's own colour, its
// unlit cells less faint (they are its face in silence), and in that colour lit too while the toggle is filled.
const paintLevels = () => {
  const fader = Number(volumeSlider.value) / 1000, level = theme.css("Scope_2"), hot = theme.css("HighlightedBackground");
  drawLevels(levelsMeter.canvas, levelsMeter.st, { level, hot, off: theme.css("WindowForeground"), fader: theme.css("WindowForeground") }, fader);
  if (!metroMeter.clientWidth) return;
  const own = (metroInk ||= getComputedStyle(metroToggle).color), filled = metroToggle.getAttribute("aria-pressed") === "true";
  drawLevels(metroMeter, levelsMeter.st, filled ? { level: own, hot: own, off: own } : { level, hot, off: own }, fader, { cellW: 2, cellGap: 1, offAlpha: 0.4, faderBar: false });
};
requestAnimationFrame(paintLevels);
theme.onChange(reinkMetro);
const levelsResized = new ResizeObserver(paintLevels);
levelsResized.observe(levelsMeter.canvas);
levelsResized.observe(metroMeter);

// Tap tempo, as native's SonicPiMetro::tapTempo: once three taps are evenly
// spaced (within 30 ms, then 50 ms) the tempo is their average; a tap out of
// step starts again. On the press, not the release, so the timing is the tap's.
let taps = 0, firstTap = 0, lastTap = 0;
function tapTempo() {
  if (tempoIsHosts) return;
  const now = performance.now();
  const tap = $("lk-tap");
  tap.classList.add("lk-flash");
  setTimeout(() => tap.classList.remove("lk-flash"), 120);
  taps++;
  if (taps === 1) firstTap = now;
  else {
    const since = now - lastTap, avg = (now - firstTap) / (taps - 1);
    if ((taps < 3 && (since > avg + 30 || since < avg - 30)) || since > avg + 50 || since < avg - 50) {
      taps = 1;
      firstTap = now;
    } else if (taps > 2) {
      const bpm = Math.round(60 / (avg / 1000));
      if (bpm !== linkState.bpm) { setLinkBpm(bpm); toast(tr("tap tempo: %1 bpm", bpm)); }
    }
  }
  lastTap = now;
}
$("lk-tap").addEventListener("pointerdown", (e) => { e.preventDefault(); tapTempo(); });
$("lk-tap").addEventListener("keydown", (e) => { if (e.key === " " || e.key === "Enter") { e.preventDefault(); tapTempo(); } });
// native's TapTempo shortcut (Shift+Return in every keymap) taps wherever the focus is: the keys, at the end

// ── Full screen ───────────────────────────────────────────────────────────
// The Fullscreen API where a page has one. An iPad's Safari does not take a
// page full screen, but an app added to the Home Screen opens full screen, so
// there the button says how; installed, or on an iPhone, the button goes.
const isIPad = /iPad/.test(navigator.userAgent) || (navigator.platform === "MacIntel" && navigator.maxTouchPoints > 1);
const isIPhone = /iPhone/.test(navigator.userAgent);
const standalone = navigator.standalone === true || window.matchMedia("(display-mode: standalone)").matches;
document.body.classList.toggle("standalone", standalone);
if (standalone || isIPhone) $("btn-zen").hidden = true;
// In a plugin the page is in its host's window, and a browser's full screen leaves that window floating over it:
// a plugin that can takes the page full screen itself (app/plugin/core/mac.mm, win.cpp) and says when it has
// (fullScreenChanged). One that cannot is left with its web view's own.
const pluginOwnsFullScreen = inPlugin && window.__sonicPiPlugin?.ownFullScreen === true;
let pluginFullScreen = false;
const fullscreenElement = () => (pluginOwnsFullScreen ? (pluginFullScreen ? document.documentElement : null) : document.fullscreenElement || document.webkitFullscreenElement);
$("btn-zen").addEventListener("click", () => {
  if (pluginOwnsFullScreen) { window.__sonicPiPlugin.post({ t: "fullScreen", on: !pluginFullScreen }); return; }
  if (isIPad && !standalone) { editor.aside(); showDialog("install-overlay", true); return; }
  if (fullscreenElement()) (document.exitFullscreen || document.webkitExitFullscreen).call(document);
  else {
    const root = document.documentElement;
    Promise.resolve((root.requestFullscreen || root.webkitRequestFullscreen)?.call(root)).catch((e) => console.warn("fullscreen:", e));
  }
});
let quietFullScreenChange = false;   // focus mode says its own piece (native's quietFullScreenChange)
const paintFullscreen = () => {
  const on = !!fullscreenElement();
  $("btn-zen").classList.toggle("on", on);
  if (!quietFullScreenChange) status(on ? tr("Full screen mode on.") : tr("Full screen mode off."));
};
if (pluginOwnsFullScreen) window.__sonicPiPlugin.fullScreenChanged = (on) => { pluginFullScreen = !!on; paintFullscreen(); };
document.addEventListener("fullscreenchange", paintFullscreen);
document.addEventListener("webkitfullscreenchange", paintFullscreen);
$("install-close").addEventListener("click", () => showDialog("install-overlay", false));


// Load, as native's, and its Load Set too: a buffer's code into a free buffer, a set (.sonicpi) as a set of its own
// on top (arrive, below). Nothing that is there is written over.
// The file is picked in the browser's Open dialog, or in the plugin's (file-dialogs.js).
$("btn-load").addEventListener("click", filePicker($("load-file"), async (file) => {
  const base = file.name.replace(/\.(rb|txt|sonicpi)$/i, "");
  let text;
  try { text = await file.text(); } catch (e) {
    toast(tr("%1 could not be read: %2", file.name, e?.message ?? e), true, 8000);
    logs.add("Host", `${file.name} could not be read: ${describe(e)}`);
    return;
  }
  arrive(text, base, file.name, base);
}, (why) => {
  toast(tr("the file could not be read: %1", why), true, 8000);
  logs.add("Host", `a file picked to load could not be read: ${why}`);
}));
// A file dropped beside the code isn't opened by the browser in the app's place: the code takes files dropped on it
// (editor.js), as native's editor does, and the rest of the page none
for (const type of ["dragover", "drop"]) {
  addEventListener(type, (e) => {
    if (!e.dataTransfer?.types?.includes("Files") || e.composedPath().some((n) => n.isContentEditable)) return;
    e.preventDefault();
    e.dataTransfer.dropEffect = "none";
  });
}
$("install-overlay").addEventListener("click", (e) => { if (e.target === $("install-overlay")) showDialog("install-overlay", false); });

// ── The on-screen keyboard ────────────────────────────────────────────────
// The code keyboard (keyboard.js): on a touch screen, in place of the
// system keyboard below, unless the player prefers the system one. With a panel open on a narrow page it takes the
// panel's room, and ⌄ gives it back; a panel's Insert dragged into the code is how to put code somewhere else
const codeKeyboard = createCodeKeyboard({ editor, dock: $("input-dock"), mount: $("editor-mount"), store });

// On an iPad or a phone the system's keyboard covers the page without
// resizing it. The app takes the height that shows (visible.js), and while
// that keyboard is up for the editor the panel below it hides, so the code
// being typed is what shows. For a card's code in the panel it is the other
// way about: the buffer gives way, the panel has the room, and the card is
// scrolled into it (editing-card).
// It holds while the keyboard is up: a tap to place the caret can move focus
// for a moment (to the card, a button of it), and the panel must not go then.
// Another editor's focus ends it, and so does the keyboard going away.
let editedCard = null;   // the panel's card whose code has focus
const setEditedCard = (card) => { editedCard = card; document.body.classList.toggle("editing-card", !!card); };
document.addEventListener("focusin", (e) => {
  const el = e.composedPath()[0];
  if (!(el instanceof Element) || !el.closest(".cm-editor")) return;
  setEditedCard(el.closest("#drawer .qs-card"));
});
const keyboardUp = () => document.body.classList.contains("keyboard-open") || document.body.classList.contains("kbd-open");
new MutationObserver(() => { if (editedCard && !keyboardUp() && !editedCard.contains(document.activeElement)) setEditedCard(null); })
  .observe(document.body, { attributes: true, attributeFilter: ["class"] });
const showEditedCard = () => requestAnimationFrame(() => editedCard?.scrollIntoView({ block: "nearest" }));
const vv = window.visualViewport;
if (vv) {
  const fitKeyboard = () => {
    if (pinched()) return;   // the page keeps the size it has, and stays where it is moved to
    const inCard = !!editedCard && !codeKeyboard.virtual;   // a caret tap's moment away from the card's code is still typing
    const { height, keyboard } = visiblePage(inCard || undefined);
    document.body.style.setProperty("--app-height", `${Math.round(height)}px`);   // on the body, which alone reads it (style.css @property --app-height)
    document.body.classList.toggle("keyboard-open", keyboard && (inCard || !!deepActive()?.closest?.(".cm-editor")));
    if (vv.offsetTop > 0 || window.scrollY) window.scrollTo(0, 0);   // scrollY: left by a pinch, now undone
    if (keyboard && editedCard) showEditedCard();
  };
  vv.addEventListener("resize", fitKeyboard);
  vv.addEventListener("scroll", fitKeyboard);
  document.addEventListener("focusin", fitKeyboard);
  document.addEventListener("focusout", () => setTimeout(fitKeyboard, 60));
  fitKeyboard();
}

// ── Share: the buffer in the link (share.js) ──────────────────────────────

let toastTimer = null;
// said as it is shown (politely; assertive for a failure), or, with null, only shown: something else has said it
function toast(text, assertive = false, ms = 2000) {
  if (assertive !== null) status(text, assertive);
  ms = Math.max(ms, 1200 + String(text).length * 55);   // time to read it: about 18 characters a second
  // in the status bar, as native's, for two seconds or its reading time; when it is too long for the bar, on a phone, whose line is too short for one, and where there is none (focus mode), it floats
  const line = $("status-engine"), inLine = $("statusbar").offsetParent !== null && !phoneMedia.matches;
  if (inLine) line.textContent = text;
  if (inLine && line.scrollWidth > line.clientWidth) paintEngine();   // longer than its room beside a plugin's sync lights: it floats
  else if (inLine) {
    $("status-engine").classList.remove("err");
    clearTimeout(messageTimer);
    messageTimer = setTimeout(() => { messageTimer = null; paintEngine(); }, ms);
    return;
  }
  const t = $("toast");
  t.textContent = text;
  t.style.setProperty("--toast-top", `${Math.round($("toolbar").getBoundingClientRect().bottom) + 8}px`);
  t.hidden = false;
  clearTimeout(toastTimer);
  toastTimer = setTimeout(() => (t.hidden = true), ms);
}

// ── Code arriving (workspace.js) ────────────────────────────────────────
// From a link, a file or a card, it never goes over code that is there: a buffer's code takes a free buffer (or a set
// of its own when every buffer has code), a set goes on top as a set of its own. Where it went is shown, not said: the
// buffer or set opens under the caret (a toast saying so hid the code it opened, on a phone especially). A set is told
// as native tells it (set-bundle.js isSet): by its header, or, from a file, by the file's name (`from`).
function arrive(text, name, from, bufferName = "") {
  if (isSet(text, from)) {
    const r = workspace.openSet(text, { fallbackName: name || tr("Shared Set") });
    if (!r.ok) { toast(tr("%1 could not be opened: %2", from, r.error), true, 8000); logs.add("Host", `${from} could not be opened: ${r.error}`); return false; }
    return true;
  }
  workspace.openProgram(text, { name: name || tr("Shared Code"), bufferName });
  return true;
}

// Share or save (share-menu.js): the buffer showing or the whole set, as a link, a QR code or a file
// A link on the web is this page's own address, and in a plugin, sonic-pi.net's, as native's are
// (app/gui/widgets/sharepanel.h LinkBase): a plugin's page is at sonic-pi://app/, which only the plugin can open.
const linkTo = (code) => new URL(`${infoApi?.code.file ?? "code.html"}#code=${code}`, inPlugin ? "https://sonic-pi.net/" : location.href).href;
const shareMenu = createShareMenu({
  button: $("btn-share"), menu: $("link-menu"), clipboard, ready: loadShareCodec, save: (name, blob) => saveNamed(name, blob),
  scopes: {
    buffer: {
      icon: "file-code", fileKind: ".txt",
      kind: tr("This buffer"), get title() { return `buffer ${workspace.active}`; },
      get summary() { const n = editor.getCode().replace(/\n$/, "").split("\n").length; return trn("%1 line", "%1 lines", n); },   // its name is in the panel
      link: () => { const code = encodeCode(editor.getCode()); history.replaceState(null, "", `${infoApi?.code.file ?? "code.html"}#code=${code}`); return linkTo(code); },
      qrLink: () => linkTo(encodeDigits(editor.getCode())),
      about: tr("Save the current buffer as a single plain text file."),
      save: () => saveBuffer({ quiet: true }),
      // its name: the file's, saved as it is typed
      fields: {
        get name() { return workspace.bufferName(workspace.active); }, nameMax: NAME_MAX,
        set: (name) => workspace.setBufferName(workspace.active, name),
      },
    },
    set: {
      icon: "stack-2", fileKind: ".sonicpi",
      kind: tr("Whole set"), get title() { return tr("the set \"%1\"", workspace.set().name); },
      get summary() { return trn("%1 buffer", "%1 buffers", workspace.size); },
      link: () => linkTo(encodeCode(workspace.fileText())),
      qrLink: () => linkTo(encodeDigits(workspace.fileText())),
      about: tr("Save all buffers together as one set with an optional name and description."),
      save: () => saveSet({ quiet: true }),
      // its name and description, given here where it is shared, saved as they are typed (its link, file and QR code say them)
      fields: {
        get name() { return workspace.set().name; }, get description() { return workspace.set().description; },
        nameMax: NAME_MAX, descriptionMax: DESCRIPTION_MAX,
        set: (name, description) => workspace.editSet(workspace.set().id, { name, description }),
      },
    },
  },
});
// another buffer or set shown closes it, as native's: what it shows, and what its name names, is the one it opened on
workspace.subscribe((e) => { if (e.kind === "buffer" || e.kind === "set") shareMenu.close(); });

// the sets' chip, in the tabs' slot, and the list it opens (sets-view.js)
const setsView = createSetsView({ slot: tabs.slot, menu: $("sets-menu"), workspace, toast, transport: inPlugin ? hostRuns : null });

// ── Info: sonic-pi.net as the app's λ card (info.js) ─────────────────────
// Every page of the site is this document with its page in the card
// (scripts/build-site.mjs): index.html is Home, learn.html Learn and so on,
// so a visitor lands on sonic-pi.net with the editor a click away and the
// engine shared. λ opens the card from anywhere, × or the Code tab closes it onto
// the editor, a card's Open closes it with the card's code (its run carrying
// on, now the buffer's). A section is the page's #anchor; code.html is the
// editor and code.html#code=… the editor with that code. Closing puts code.html
// in the history, so Back is the card again. Another page of the site is another document.
// The website's bar (#site-nav) keeps the site's nav across the top of the
// app — a way back to the web parts until you are happy in the app and close
// it, when it folds to a slim strip with its wordmark at the top left and its
// fold turned down at the right. The fold brings the bar back over the editor;
// the wordmark, or λ, the bar and the pages. The pages fill the window under it.
const infoCard = $("info-card"), siteNav = $("site-nav"), brand = siteNav.querySelector(".sn-brand"), navFold = siteNav.querySelector(".sn-close");
// The bar's words, between its icons (the mark at its start, the tablet and the palette at its end): spread evenly
// across the room between them, but no further apart than SPREAD_MAX; past that the words keep that spacing and sit
// centred between the icons, the rest of the room either side. Where the row takes only its words' room (the editor's,
// its scope after them) there is nothing to share, and the stylesheet's own gap spaces them.
const SPREAD_MAX = 48;
{
  const row = siteNav.querySelector(".ic-tabs");
  const phoneWidth = matchMedia("(max-width: 760px)");
  phoneWidth.addEventListener("change", () => spread());
  const spread = () => {
    const words = [...row.querySelectorAll(".ic-tab:not(.ic-tab-home, .ic-tab-code)")];   // not Code, which comes and goes (fitCode)
    for (const w of words) w.style.marginLeft = w.style.marginRight = "";
    row.classList.remove("spread");
    if (!words.length || !phoneWidth.matches || getComputedStyle(row).flexGrow === "0" || !row.clientWidth) return;   // a wide screen: the words after the wordmark, left-aligned
    row.classList.add("spread");   // its own gap off: the margins below are the spacing
    const used = [...row.children].reduce((n, c) => n + c.getBoundingClientRect().width, 0);
    const free = Math.max(0, row.clientWidth - used);
    const slots = words.length + 1;   // before the first word, between each two, after the last
    // the room past the row before the tablet (its own margin) counts on the right, so the two ends look alike
    const past = parseFloat(getComputedStyle(siteNav.querySelector(".sn-code") ?? row).marginLeft) || 0;
    const gap = Math.min((free + past) / slots, SPREAD_MAX), left = (free + past - gap * (words.length - 1)) / 2;
    words.forEach((w, i) => { w.style.marginLeft = `${i === 0 ? left : gap}px`; });
    words.at(-1).style.marginRight = `${Math.max(0, left - past)}px`;
  };
  // Code as a word, a wide screen's: shown while the row has room for it, and put away when it has not (the bar's code
  // icon is the way in either way). Measured with it in, so a window grown wide enough has it back. The bar is watched
  // as well as the row: where the row takes only its words' room (the editor's, its scope after them), a wider
  // window leaves the row as it was.
  const fitCode = () => {
    const code = row.querySelector(".ic-tab-code");
    if (!code) return;
    code.classList.remove("cramped");
    if (!phoneWidth.matches && row.scrollWidth > row.clientWidth + 1) code.classList.add("cramped");
  };
  // A phone's bar, at the largest size its width holds (style.css [data-tight]): full size, then smaller, closer together,
  // without the mark (Home), and the words at their least. Found by trying each in turn, from full size every time, so
  // a phone turned on its side has its full size back
  const TIGHT = ["small", "closer", "no-home", "least"];
  const fitBar = () => {
    delete siteNav.dataset.tight;
    if (!phoneWidth.matches || siteNav.classList.contains("folded")) return;
    // too wide: past the bar's end, or into the room at it, which is as the room at its start
    const over = () => siteNav.scrollWidth > siteNav.clientWidth || siteNav.querySelector(".sn-theme").getBoundingClientRect().right > siteNav.getBoundingClientRect().right - parseFloat(getComputedStyle(siteNav).paddingRight) + 0.5;
    for (let n = 1; n <= TIGHT.length && over(); n++) siteNav.dataset.tight = TIGHT.slice(0, n).join(" ");
  };
  if (row) {
    const fitAll = () => { fitBar(); fitCode(); spread(); };
    const fit = new ResizeObserver(() => requestAnimationFrame(fitAll));
    fit.observe(row);
    fit.observe(siteNav);
    for (const el of siteNav.querySelectorAll(".ic-tab, .sn-code, .sn-close")) fit.observe(el);   // a phone's row is no box of its own (display: contents): its words are watched, and the fold that takes the code icon's place
    document.fonts?.ready.then(fitAll);
  }
}
let info = null, infoApi = null;   // the promise of the page made live, and what it resolved to
function showSiteNav(on) {
  siteNav.classList.toggle("folded", !on);
  navFold.setAttribute("aria-expanded", String(on));
  navFold.title = on ? tr("Hide the sonic-pi.net bar") : tr("Show the sonic-pi.net bar");
  navFold.setAttribute("aria-label", navFold.title);
  if (on) ensureInfo();
  store.set("sp-site-nav", on ? null : "closed");
  if (infoOpen()) placeInfo();
}
navFold.addEventListener("click", () => {
  if (siteNav.classList.contains("folded")) return showSiteNav(true);
  showSiteNav(false); closeInfo();
});
brand.addEventListener("click", (e) => { showSiteNav(true); if (infoApi?.page === "about") { e.preventDefault(); pickTab("about"); } });   // Home: this page's top, or the page itself
// A phone's page bar (ui/pagebar.js), under the tabs: where you are in the page showing — its group and section —
// ‹ › to the section either side, a tap in the middle for the page's whole list, and the line through the page.
// The page says what is lit and whether its list is open (info.js tellFold); the examples have their own (ui/flip.js).
const siteStrip = $("site-strip");
// the page's own bar when its build wrote one (scripts/build-site.mjs), there from the first paint, taken over
const stripBar = createPageBar({ adopt: siteStrip.querySelector(".pb"), onPrev: () => infoApi?.stepContents(-1), onNext: () => infoApi?.stepContents(1), onJump: () => infoApi?.jumpContents(), onGroup: (i) => infoApi?.contentsGroup(i) });
stripBar.el.classList.add("pb-eased");
if (!stripBar.el.parentNode) siteStrip.append(stripBar.el);
function paintContentsChip(fold) {
  // the scrollbar goes while the list is open: its width is kept, so the page does not move under the list. Measured
  // rather than reserved with scrollbar-gutter, which Safari ignores for a scrollbar with a style of its own
  if (fold?.open && !document.body.classList.contains("contents-open")) { const page = $("info-body"); page.style.setProperty("--bar-room", `${page.offsetWidth - page.clientWidth}px`); }
  document.body.classList.toggle("contents-open", !!fold?.open);   // the page holds still and a tap on it only closes the list (below)
  siteStrip.classList.toggle("on", !!fold && !fold.bare);   // bare: the page names where it is itself (a phone's examples, the flip's bar)
  if ((fold?.listTop ?? null) !== listFrom) { listFrom = fold?.listTop ?? null; if (infoOpen()) placeInfo(); }
  if (!fold) return;
  document.documentElement.style.setProperty("--strip-left", `${fold.sideRight ?? 0}px`);   // 0 with the list folded: it is not beside the page
  stripBar.groups(fold.groups ?? [], (k) => infoApi?.contentsItem(k));
  stripBar.set({ eyebrow: fold.group ?? "", main: fold.label, prev: fold.at > 0, next: fold.at < (fold.count ?? 1) - 1, prevTitle: fold.prevTitle, nextTitle: fold.nextTitle, said: fold.label, open: fold.open });
  stripBar.fill(fold.at ?? 0);
}
// The list open: a tap on the page beneath closes it and goes no further — nothing under the finger is pressed
let swallowClickUntil = 0;   // the click that ends the tap which closed the list: swallowed too
for (const type of ["pointerdown", "click"]) infoCard.addEventListener(type, (e) => {
  if (type === "click" && performance.now() < swallowClickUntil) { swallowClickUntil = 0; e.preventDefault(); e.stopPropagation(); return; }
  if (!document.body.classList.contains("contents-open")) return;
  if (e.composedPath().some((n) => n.classList?.contains("ic-side"))) return;   // a tap in the list is the list's
  e.preventDefault(); e.stopPropagation();
  if (type === "pointerdown") { swallowClickUntil = performance.now() + 800; infoApi?.toggleContents(); }
}, true);
// A tab, or the page holding an id: the card at that page, there, the address its own
function pickTab(tab, id = null) { showInfo(tab, id); }
function ensureInfo() {
  return info ??= Promise.resolve().then(() => createInfo(infoCard, {
    tabs: siteNav.querySelector(".ic-tabs"),
    pick: pickTab,
    log: (text) => logs.add("Host", text),   // a page's first visit, timed (info.js)
    play: (code, opts) => play(code, opts),
    stopRun: (job, fade) => session?.stopRun(job, fade),
    cue: (address, args) => session?.cue(address, args),   // a page's own keyboard, heard by the program as MIDI in is (site.js mountMidiKeys)
    kept: cardsKept,
    waiting: (job) => !!readProcesses()?.some((r) => r.job === job && r.state === 2),   // a thread of this run waits on a sync: a cue sent now is heard
    scopeFrame,
    loopScopes: loopScopesNow,   // the site's cards' loop scopes, as the preferences say
    flashFade: () => (motionPrefs.reduce ? 0 : flashPrefs.fade),   // and their line flashes, as the editor's
    lookTrail: () => flashPrefs.lookTrail, lookInvert: () => flashPrefs.lookInvert,   // and their lists' lights
    flashStyle: () => flashPrefs.style, flashRings: () => flashPrefs.rings,
    runFlash: cardRunFlash, autoIndent: () => editorPrefs.autoIndent,   // and Play's flash, as Run's
    now: () => session?.clockNow() ?? null,
    synthDefaults: (synth) => synthOpts.get(synth.replace(/^sonic-pi-/, "")) ?? null,
    open: openFromInfo,
    docs: (section, key) => { if (section === "examples") return showInfo(section); if (section === "tutorial") return showTutorial(key); closeInfo(); showDocs(section, key); },   // the examples and the tutorial are pages of the site
    leave: () => { warmEngine(); closeInfo(); },   // Launch Sonic Pi: into the editor with the engine starting, in the tap
    // a live synth on a page (the home page's): the docs pane's instrument, its Play a card of a deck of its own, its
    // QWERTY keys the instrument's while focus is in it
    instrument: (host, key, scroller) => {
      // the deck at once (the page keeps it); the instrument once the synth's page has arrived (the editor's data)
      const deck = createDeck({ play: (code, opts) => play(code, opts), stopRun: (job, fade) => session?.stopRun(job, fade), scopeFrame }, scroller);
      // the synth's page of the reference: the page's own copy (scripts/build-site.mjs synth-page), else the reference's
      const own = host.querySelector("script.synth-page");
      const page = own ? Promise.resolve(JSON.parse(own.textContent)) : needReference().then(() => synths.pages.find((x) => x.key === key));
      page.then((p) => {
        if (!p) return;
        if (!synthOpts.has(p.key)) synthOpts.set(p.key, Object.fromEntries((p.opts || []).map((o) => [o.name, o.default])));
        const inst = createInstrument(p, false, paneHooks, deck, { fit: true, place: "home", heading: Number(host.closest("article")?.querySelector(".sec-title")?.tagName.slice(1) || 1) + 1, open: host.closest("[data-stay]") ? null : openFromInfo, insert: false, through: host.dataset.through });   // a level under its section's title (an h3 under Synths as Code's h2)
        host.replaceChildren(inst.face);
        host.classList.add("live");
        host.addEventListener("keydown", inst.keyHandler);
      });
      return deck;
    },
    onTheme: (fn) => theme.onChange(fn),
    contents: paintContentsChip,   // a phone: the page's contents fold from the bar's chip
    // the section being read, as the address's anchor: a link copied from the bar is a link to it
    shown: (tab, id) => {
      if (!infoOpen()) return;
      const want = (infoApi?.fileOf(tab) ?? "") + (id ? `#${id}` : "");
      const u = new URL(want, location.href);
      if (u.pathname !== location.pathname || u.hash !== location.hash) history.replaceState(null, "", want);
    },
  })).then((api) => {
    infoApi = api;
    if (!infoOpen()) api.blur();
    else {   // once the page has loaded, while it is idle: the other tabs ready for a first tap
      const soon = () => (window.requestIdleCallback ?? ((f) => setTimeout(f, 200)))(() => api.prefetch(), { timeout: 1000 });
      if (document.readyState === "complete") soon(); else addEventListener("load", soon, { once: true });
    }
    return api;
  }).catch((e) => { logs.add("Host", `the site did not load: ${describe(e)}`); return null; });
}
const infoOpen = () => !infoCard.hidden;
// the card sits under the website's bar (or the top of the window), the whole app under it — toolbar, icons and all — blurred behind
// under the bar; the contents strip (a phone's) floats over the page's top as frosted glass, so the page starts under
// it, padded by its height, and the list it opens drops from its foot (style.css, site.css: --strip-h, --list-top)
const placeInfo = () => {
  if (pinched()) return;   // the bar is then measured from what shows, not from the page: the card would follow it up, away from under the fingers
  const navBottom = Math.round(siteNav.getBoundingClientRect().bottom);
  const stripH = siteStrip && getComputedStyle(siteStrip).display !== "none" ? siteStrip.getBoundingClientRect().height : 0;   // exact: the CSS's own reckoning before this (style.css) is not rounded either
  infoCard.style.setProperty("--ic-top", `${navBottom}px`);
  const root = document.documentElement.style;
  root.setProperty("--nav-bottom", `${navBottom}px`);
  root.setProperty("--strip-h", `${stripH}px`);
  root.setProperty("--list-top", `${listFrom ?? navBottom + stripH}px`);
  if (stripH !== lastStripH) { lastStripH = stripH; requestAnimationFrame(() => $("info-body").dispatchEvent(new Event("scroll"))); }   // the page's place in its contents, looked at again from under the strip
};
let lastStripH = 0;
let listFrom = null;   // where the page's own bar ends, when it has one in place of the strip (the examples' cards): its list drops from there
window.addEventListener("resize", () => { if (infoOpen()) placeInfo(); });
{ const ro = new ResizeObserver(() => { if (infoOpen()) placeInfo(); }); ro.observe(siteNav); ro.observe($("site-strip")); }   // the bar grows a row on a phone once its tabs are in
// The editor's foot floats over the code (style.css #editor-foot): the code is padded by the foot's
// height, as it stands (focus mode's none), so its last line can always scroll clear of the buffers.
// With no error under the code, the code and the foot go on down behind what is under them (style.css --under-h): the
// status line, or the divider over an open pane; and on a narrow page the metronome's strip before either.
{
  const foot = $("editor-foot"), column = $("editor-column"), line = $("statusbar"), pads = foot.querySelector(".buffer-tabs-list");
  const fit = () => {
    const floats = getComputedStyle(foot).position === "absolute";
    const pane = !!paneBelow(), next = pane ? $("drawer-divider") : line, metro = $("link-section");
    const sheet = floats && !document.body.dataset.leaving && $("error-pane").hidden && !(pane && document.body.classList.contains("panel-full"));
    const under = sheet ? next.getBoundingClientRect().height - (pane ? 2 : 0) + (column.contains(metro) ? metro.offsetHeight : 0) : 0;   // less the 2px the foot stands past the code's end, which would be over the pane
    document.body.classList.toggle("under-status", under > 0 && !pane);
    document.body.classList.toggle("under-divider", under > 0 && pane);
    $("main").style.setProperty("--under-h", `${under}px`);
    column.style.setProperty("--editor-foot-h", `${floats ? foot.offsetHeight : 0}px`);
    // a plugin's sync lights are over the status line: where they begin and end along it, which its words keep clear of
    if (inPlugin) {
      const lights = pads.getBoundingClientRect(), at = line.getBoundingClientRect();
      line.style.setProperty("--lights-from", lights.width ? `${Math.round(lights.left - at.left)}px` : "100%");   // none with jam on
      line.style.setProperty("--lights-to", lights.width ? `${Math.round(lights.right - at.left)}px` : "100%");
    }
  };
  const sizes = new ResizeObserver(fit);
  sizes.observe(foot);
  sizes.observe(line);
  sizes.observe($("link-section"));
  sizes.observe(pads);
  new MutationObserver(fit).observe($("error-pane"), { attributes: true, attributeFilter: ["hidden"] });
  new MutationObserver(fit).observe(document.body, { attributes: true, attributeFilter: ["class", "data-drawer", "data-leaving"] });   // focus mode and the keyboard hide it
  phoneMedia.addEventListener("change", fit);
  fit();
}
// A narrow page's scope is a strip under the toolbar while the top bar is unfolded (style.css .sn-scope): it is placed
// from the bar's foot by the toolbar's height, said here as that height changes.
{
  // The site's bar's height too, which the code runs up under with the toolbar's (style.css --editor-top-h).
  new ResizeObserver(() => document.documentElement.style.setProperty("--site-nav-h", `${siteNav.offsetHeight}px`)).observe(siteNav);
  const toolbar = $("toolbar");
  let said = -1;
  new ResizeObserver(() => { const h = toolbar.offsetHeight; if (h !== said) { said = h; document.documentElement.style.setProperty("--toolbar-h", `${h}px`); } }).observe(toolbar);
}
/** The card at a page (the one on show, if none) or at the page holding an id; history: how the address follows
 *  ("push" a step Back undoes, "replace" in place of an old link, "none" when the address is where Back went). */
// The tutorial, a page a chapter on the site (scripts/build-site.mjs): a part of it by its key (02.1-Your-First-Beeps,
// the form old links use), on its chapter's page, or its first page
const tutorialId = (key) => `tut-${key.toLowerCase().replace(/[^a-z0-9]+/g, "-")}`;   // build-site.mjs tutId
function showTutorial(key = null, opts = {}) { return showInfo("tutorial", key ? tutorialId(key) : null, opts); }
async function showInfo(tab = null, id = null, { history: how = "push" } = {}) {
  await ensureInfo();
  const at = (id && infoApi?.pageOf(id)) ?? tab ?? infoApi?.page;
  if (siteNav.classList.contains("folded")) showSiteNav(true);
  placeInfo();
  infoCard.hidden = false;
  document.body.classList.add("info-open");
  editorReachable(false);
  editor.aside();   // its completion would float over the page
  let shown;
  try { shown = await infoApi?.go(at, id, { history: how }); }
  catch (e) { logs.add("Host", `the page did not load: ${describe(e)}`); const file = infoApi?.fileOf(at); if (file) location.assign(file + (id ? `#${id}` : "")); return; }   // the page itself, as a link would
  // go() returns false if another page or the editor was chosen before it finished: then this page's tab mustn't be lit
  if (shown) infoApi.focus();
}
function closeInfo({ push = true } = {}) {
  if (!infoOpen()) return;
  infoCard.hidden = true;
  document.body.classList.remove("info-open");
  editorReachable(true);
  helpHint?.wake?.();   // the first visit's pointer at Help, resting while the pages covered it
  wakeEditor();
  paintContentsChip(null);   // the page's fold chip goes with the page
  infoApi?.blur();
  editor.focus();
  // the editor's own address, code.html: a step Back is the page again
  const code = infoApi?.code;
  if (code) { document.title = code.title; if (push && !onCode()) history.pushState(null, "", code.file); }
}
// from a card: its code (its run carrying on, now the buffer's), and nothing beside the editor
function openFromInfo(code, job) {
  closeInfo();
  arrive(code, tr("Examples"), tr("the card"));
  openDrawer("");
  if (job != null) { jobBuffer.set(job, editor.active); for (const d of cardDecks()) d.release(job); paintLoopScopes(); }
  else editorFillsPhone();
}
// On a phone, code arriving with nothing running would sit over an empty strip of log and cues:
// the editor takes the screen instead, and the divider's chevron brings the strip back.
// The Debug pane on a narrow page: its metrics or its messages, one at a time behind a switch (style.css), as the log
// and the cues are
for (const b of $("debug-pane").querySelectorAll("[data-debug]")) b.addEventListener("click", () => {
  $("debug-pane").dataset.shows = b.dataset.debug;
  for (const o of $("debug-pane").querySelectorAll("[data-debug]")) { o.classList.toggle("active", o === b); o.setAttribute("aria-selected", String(o === b)); }
  if (debugOn && b.dataset.debug === "messages") requestAnimationFrame(() => oscLogs.shown());   // what arrived while they were out of sight
});
function editorFillsPhone() { if (phoneMedia.matches) setPanel(""); }
// The strip on a phone: the log or the cues, one at a time behind the chips; clear clears the one showing
for (const b of $("strip-head").querySelectorAll("[data-strip]")) b.addEventListener("click", () => {
  document.body.classList.toggle("strip-cues", b.dataset.strip === "cues");
  for (const o of $("strip-head").querySelectorAll("[data-strip]")) { o.classList.toggle("active", o === b); o.setAttribute("aria-selected", String(o === b)); }
});
$("strip-clear").addEventListener("click", () => $(document.body.classList.contains("strip-cues") ? "cue-clear" : "log-clear").click());
// The bar's scope: everything playing, as one of the editor's live loop scopes (loopscope.js), across
// the room the wordmark leaves. What the engine sent to the audio output feeds it (its device scope); it draws only
// while it shows.
const NAV_FRAMES = 4096;
const navScope = { canvas: siteNav.querySelector(".sn-scope"), state: new LoopScopeState(), engine: null };
sayHeard(navScope.canvas);   // silent until it hears the engine (loopscope.js)
// The same line in the scope's own pane while the preferences are open (style.css), so choosing Line there
// shows it where the other kinds show
navScope.beside = Object.assign(document.createElement("canvas"), { id: "scope-line-canvas" });
navScope.beside.setAttribute("aria-hidden", "true");
$("scope-container").append(navScope.beside);
sayHeard(navScope.beside);
// The bar's stop wears the card's rings (ui/card.js cardRings), the mix's left channel outside and right inside,
// read off the engine's device scope while anything sounds.
const stopRings = (() => {
  const box = document.querySelector("#site-nav .sn-stop"), canvas = box.querySelector(".sn-stop-rings");
  const rings = cardRings([{ box, canvas, channels: [0, 1] }], { gain: 3, swing: 0.1 });   // small, so it bends further: alive at a glance
  // `other`: sound on the page that is not this engine's (a showcase played out loud, site.js): its scope, read the
  // same way, moves the rings while this engine is quiet
  let engine = null, live = false, other = null, going = false;
  const read = () => (live ? engine?.getDeviceScope(0, 1024) : other?.()) ?? null;
  const apply = () => { const want = live || !!other; if (want && !going) rings.play(read); else if (!want && going) rings.stop(); going = want; };
  return {
    get live() { return live; },
    attach(e) { engine = e; },
    set(on) { live = on; apply(); },
    outside(fn) { other = fn; apply(); },
    repaint: () => rings.repaint(),
  };
})();
// A showcase out loud (site.js mountShowcase says so): the bar's stop shows and moves with it, and Stop stops it (stop).
// One about to go out loud stops what this page plays, or is loading to play.
document.addEventListener("sp-showcase-press", () => { if (document.body.classList.contains("sounding") || loadingStop?.showing) stop(); });
document.addEventListener("sp-showcase-sound", (e) => {
  document.body.classList.toggle("showcase-sounding", !!e.detail?.on);
  stopRings.outside(e.detail?.on ? e.detail.read : null);
});
loadingStop = createLoadingStop({
  box: document.querySelector("#site-nav .sn-stop"), canvas: document.querySelector("#site-nav .sn-stop-rings"),
  playing: () => stopRings.live,
  // the load over: the rings take the canvas if anything sounds, else the stop is drawn at rest again
  after: () => { const on = document.body.classList.contains("sounding"); if (on !== stopRings.live) stopRings.set(on); else if (!on) stopRings.repaint(); },
});
function attachNavScope(engine) {
  stopRings.attach(engine);
  const first = !navScope.engine;
  navScope.engine = engine;
  if (!first) return;   // the draw loop reads navScope.engine as it stands: one loop, whatever engine
  // drawn while the bar's scope is on screen (ui/shown.js), and resting once it has drawn half a second of silence: a
  // sound starting wakes it (onRecord)
  let quiet = 0;
  navScope.loop = animateWhileShown(navScope.canvas, () => {
    const c = navScope.canvas;
    if (motionPrefs.reduce) return navScope.loop.rest();   // not shown (style.css)
    const frame = navScope.engine.getDeviceScope(0, NAV_FRAMES);   // the state mixes its channels, and holds still while it does not move
    const buf = frame?.interleaved ?? [];
    if (navScope.state.feed(frame, false) || !c.dataset.painted) {
      drawLoopScope(c, navScope.state); c.dataset.painted ||= "1";
      if (document.body.classList.contains("prefs-open")) drawLoopScope(navScope.beside, navScope.state);   // draws nothing while it has no size
    }   // said once: a write is a change to the page, even of the same value
    let loud = false;
    for (let i = 0; i < buf.length; i += 7) if (Math.abs(buf[i]) > 1e-4) { loud = true; break; }   // odd: both channels
    quiet = loud ? 0 : quiet + 1;
    if (quiet > 30 && navScope.state.settled) navScope.loop.rest();   // silent: sayHeard's timer sets data-sound to "off" (loopscope.js) and it fades out
  });
  navScope.wake = () => { quiet = 0; navScope.loop.wake(); };   // a sound: half a second more before it rests again
}
phoneMedia.addEventListener("change", () => { if (!phoneMedia.matches && document.body.dataset.drawer === "output") openDrawer(""); if (!paneBelow()) setPanelFull(false); });
// Info, as native's λ: a dialog about this Sonic Pi. The site is the bar's (sonic-pi.net, or the dialog's link).
let aboutFrom = null;   // what had focus when the dialog opened: it gets it back on closing
// A dialog up or down (about, install): <body> says whether one is (dialog-open), and so the editor's popups, in its
// shadow root, stay under it (style.css)
function showDialog(id, on) {
  $(id).hidden = !on;
  document.body.classList.toggle("dialog-open", !$("about-overlay").hidden || !$("install-overlay").hidden);
}
let aboutMark = null;   // About's icon, in the theme's colours once it has been opened
function showAbout(on) {
  const was = !$("about-overlay").hidden;
  showDialog("about-overlay", on);
  $("btn-info").classList.toggle("on", on);
  if (!on) {
    if (was) editorReachable(true);
    // back where it was; Safari does not focus a clicked button, so a click leaves nothing but the page: the editor then
    if (was) { if (aboutFrom?.isConnected && aboutFrom !== document.body) aboutFrom.focus(); else editor.focus(); }
    aboutFrom = null;
    return;
  }
  if (!was) aboutFrom = deepActive();   // the editor's content, in its shadow root, not its mount
  editorReachable(false);   // a modal dialog: Tab and a screen reader's cursor stay in it (aria-modal, index.html)
  editor.aside();   // its completion would float over the dialog
  $("about-v-sound").textContent = `SuperSonic ${SUPERSONIC_VERSION}`;
  if (!aboutMark) { aboutMark = infoPages.about.querySelector(".info-mark"); themedIcon(aboutMark.getAttribute("src"), [[aboutMark, "--HighlightedBackground", "--accentContrastText"]], theme.onChange); }
  showInfoPage("about");
  $("about-close").focus();
}
// the dialog's pages: About is the page's own; the rest native's texts, fetched the first time they are asked for
const infoPages = { about: $("info-about") };
async function showInfoPage(key) {
  for (const b of $("about-overlay").querySelectorAll("[data-info]")) { const on = b.dataset.info === key; b.classList.toggle("active", on); b.setAttribute("aria-selected", String(on)); }
  const page = $("info-page");
  if (!infoPages[key]) {
    const box = el("section");
    try { box.innerHTML = await (await fetch(`info/${key}.html`)).text(); } catch (e) { box.textContent = tr("This page did not load: %1", describe(e)); }
    infoPages[key] = box;
  }
  page.replaceChildren(infoPages[key]);
  page.scrollTop = 0;
}
// In the plugin, About has a History tab with the plugin's changelog (info/history.html, build-info.mjs), as the
// desktop app's About has its History. The web app has no changelog, so it has no History tab.
if (inPlugin) {
  const history = el("button", "", tr("History"));
  history.type = "button";
  history.dataset.info = "history";
  history.setAttribute("role", "tab");
  history.setAttribute("aria-selected", "false");
  $("about-overlay").querySelector(".info-tabs").append(history);
}
for (const b of $("about-overlay").querySelectorAll("[data-info]")) b.addEventListener("click", () => showInfoPage(b.dataset.info));
// a link within the dialog: the site's pages by their hash (#windows the downloads, #support the ask), the history's own anchors in place
$("info-page").addEventListener("click", (e) => {
  const a = e.target.closest("a[href]"); if (!a) return;
  const href = a.getAttribute("href");
  if (!href.startsWith("#")) return;
  e.preventDefault();
  // an element with that id, or an <a name> as the changelog marks each version with
  const name = CSS.escape(href.slice(1));
  const here = $("info-page").querySelector(`[id="${name}"], a[name="${name}"]`);
  if (here) return here.scrollIntoView({ block: "start" });
  showAbout(false); showSiteNav(true);
  const to = href.slice(1);
  ensureInfo().then(() => (infoApi?.tabs.includes(to) ? showInfo(to) : showInfo(null, to)));   // a page by its name, or the page holding an anchor
});
$("btn-info").addEventListener("click", () => showAbout($("about-overlay").hidden));
$("about-close").addEventListener("click", () => showAbout(false));
$("about-overlay").addEventListener("click", (e) => { if (e.target === $("about-overlay")) showAbout(false); });
document.addEventListener("keydown", (e) => { if (e.key === "Escape" && !$("about-overlay").hidden) { e.stopPropagation(); showAbout(false); } }, true);
// what the card covers, out of reach of a keyboard and a screen reader while it does: the pages or the editor,
// never both (the build starts a page with the editor inert)
const EDITOR_PARTS = ["toolbar", "main", "statusbar"].map((id) => $(id));
const editorReachable = (on) => { for (const e of EDITOR_PARTS) e.inert = !on; };
document.addEventListener("keydown", (e) => { if (e.key === "Escape" && infoOpen() && !infoApi?.playing) { e.stopPropagation(); closeInfo(); } }, true);
// the URL: the editor, the editor with code, or the card at this page or an anchor on it. An anchor another page
// holds, or a page's name, is that page: the links the site had when its pages were one (#learn, #mac, #schools)
const fileNow = () => location.pathname.split("/").pop() || "index.html";
const onCode = () => fileNow() === (infoApi?.code.file ?? "code.html");
async function route() {
  const h = location.hash;
  await ensureInfo();
  // the docs at a page (code.html#docs/tutorial/02-Synths: the site's links into the tutorial), and #tutorial, the old
  // one-page site's: the editor with them beside it
  // (and an opt on a synth's or an FX's page, #docs/synths/pluck/opt-release: the home page's live synth's knobs link
  // there, where the opt's detail is)
  const d = /^#docs\/(\w+)(?:\/([\w.-]+))?(?:\/(opt-\w+))?$/.exec(h) ?? (h === "#tutorial" ? [h, "tutorial", null] : null);
  if (d?.[1] === "tutorial") return showTutorial(d[2] ?? null, { history: "replace" });   // the tutorial is pages of the site: the part asked for, on its chapter's
  if (d) {
    history.replaceState(null, "", infoApi?.code.file ?? "code.html");
    closeInfo({ push: false });
    showDocs(d[1], d[2] ?? null);
    if (d[3]) requestAnimationFrame(() => {
      const opt = document.getElementById(d[3]);
      if (!opt) return;
      opt.scrollIntoView({ block: "start" });
      if (!opt.hasAttribute("tabindex")) opt.tabIndex = -1;
      opt.focus({ preventScroll: true });
      opt.classList.add("tip-landed", "open");   // where the link went, lit a moment (as the docs page's own tip links light it)
    });
    return;
  }
  // the editor: code.html, with a program (#code=…) or without; #app and a program on a page's address were its old links
  if (/^#code=/.test(h) || h === "#app") {
    if (!onCode()) history.replaceState(null, "", infoApi?.code.file ?? "code.html");   // the program itself is loadFromHash's to take out of the address
    closeInfo({ push: false });
    if (h !== "#app") openDrawer("");
    return;
  }
  const page = infoApi?.keyOf(fileNow()) ?? null;   // the page the address names
  const m = /^#([\w.-]+)$/.exec(h);
  // the editor's document stays the editor, unless the anchor is a page's or on one (a skip link's #main is its own)
  if (onCode() && !(m && (m[1] === "schools" || m[1] === "patreon" || infoApi?.tabs.includes(m[1]) || infoApi?.pageOf(m[1])))) return closeInfo({ push: false });
  if (!m) return showInfo(page, null, { history: "none" });
  const forward = { history: "replace" };   // an old link gives way to the page's own address: Back does not return to it
  if (m[1] === "schools") return showInfo("learn", "teachers", forward);   // Schools is a part of Learn now
  if (m[1] === "patreon") return showInfo("support", null, forward);    // and Patreon is Support
  if (infoApi?.tabs.includes(m[1])) return showInfo(m[1], null, forward);
  const holder = infoApi?.pageOf(m[1]);
  return showInfo(holder ?? page, holder ? m[1] : null, holder && holder !== page ? forward : { history: "none" });
}
window.addEventListener("popstate", route);
showSiteNav(store.get("sp-site-nav") !== "closed");
// A plugin's window always opens at the editor's address, a new page each time: it is put at the address the last one
// was left at (place.js), and routed from there as if it had been loaded there. The address is kept from then on.
async function returnToPlace() {
  await ensureInfo();
  const place = placeKept(window.__sonicPiPlugin?.place, (file) => file === (infoApi?.code.file ?? "code.html") || infoApi?.keyOf(file) != null);
  if (place && place !== placeOf(location)) history.replaceState(null, "", place);
  keepPlace({ history, location, keep: (place) => window.__sonicPiPlugin?.post({ t: "place", place }), listen: (type, fn) => window.addEventListener(type, fn) });
}
// Until it is there the page is not shown (index.html's head: html.returning), so the editor is not seen on the way.
if (inPlugin) returnToPlace().then(route, route).finally(() => document.documentElement.classList.remove("returning"));
else route();
showHints();   // once the page is laid out and knows whether it shows the editor

function loadFromHash() {
  const m = /^#code=([\w-]+)/.exec(location.hash);
  if (!m) return;
  // a link's code is the point: no pane beside it (the cards are for a fresh, empty opening)
  openDrawer("");
  editorFillsPhone();
  history.replaceState(null, "", location.pathname + location.search);
  openLink(m[1]);
}
// a link's code (or a whole link) opened as the link would open: what it carries arrives (a set as a set, a buffer's
// code in a free buffer); one that can't be read says so on the error card, as a program's error does, until it's
// put away: what happened to it and what to do (friendly.js explainLink), not a line gone before it could be read
function openLink(link) {
  loadShareCodec().then(() => arrive(decodeCode(link), "", tr("the link"))).catch((e) => {
    showError({ class: "LinkError", title: tr("Link Error"), message: e?.message ?? String(e) });
    logs.add("Host", `the link's code could not be read: ${describe(e)}`);
  });
}
loadFromHash();
window.addEventListener("hashchange", loadFromHash);

// ── MIDI (Web MIDI): devices listed, input shown as cues ──────────────────

// MIDI goes through the engine, both ways.
//
// Web MIDI belongs to SuperSonic's host front (clockwork/js/lib/midi_manager.js), which drives the same Rust
// core the native app does. A message a controller sends is parsed there, put on the engine's ingress as
// "/clockwork/midi/in/<kind> <port> <channel> <values…>", and comes back off the egress to whoever subscribed
// — this page. A message a program sends goes round the same way: "/clockwork/midi/out/<kind>" into the
// engine, forwarded back to the front, out of the port at the time the bundle asked for. One path, one shape,
// the same on web and native, and the tooling for it is clockwork's rather than ours.
//
// NOTHING HERE SETS A CALLBACK ON THE MANAGER. onMessage, onPorts and onTempo are how the front feeds the
// ingress (host_front.js init), so setting one takes it away: onMessage is preferred over the OSC path, which
// means setting it stops MIDI reaching the engine at all.
let midi = null;                       // the manager, for what only it can answer
let midiIns = [], midiOuts = [];       // the ports, as the engine last pushed them
const MIDI_IN = "/clockwork/midi/in/", MIDI_PORTS = "/clockwork/midi/ports";
const midiPorts = () => ({ ins: midiIns, outs: midiOuts });

// "<nIn> [name enabled]* <nOut> [name enabled]*", the native subsystem's own wire form
function readPorts(args) {
  let i = 0;
  const take = () => { const n = args[i++] ?? 0; const out = []; for (let k = 0; k < n; k++) { out.push([args[i], !!args[i + 1]]); i += 2; } return out; };
  const ins = take(), outs = take();
  return { ins, outs };
}

// An event off the egress: a controller's message, a tempo from its clock, or the ports changing.
function midiInbound(m) {
  const address = m[0];
  if (typeof address !== "string") return;
  if (address === MIDI_PORTS || address === `${MIDI_PORTS}.reply`) {
    ({ ins: midiIns, outs: midiOuts } = readPorts(m.slice(1)));
    api.updateMidiOuts(midiOuts.map(([name]) => name));
    // a port that has appeared is opened, so a controller plugged in mid-session is heard
    buildPrefs();
    return;
  }
  // A controller's message never reaches this thread: the runtime's worker drains the egress and turns it
  // into a cue where it can act on it (live-worker.js startEgress), and the Cues pane fills from the record
  // that comes back like any other. What arrives here is what the worker did not keep.
  if (!address.startsWith(MIDI_IN)) return;
  if (address.slice(MIDI_IN.length) === "clock_bpm") logs.add("Host", `midi clock ${m[1]}: ${Number(m[2]).toFixed(1)} bpm`);
}

// MIDI on (the switch, or the last session's choice): the manager the first time, which is where the browser asks
// for permission; after that, the ports opened again. Off closes every port, so nothing comes in or goes out.
const midiPorts_ = (on) => { engineRef?.send(`${MIDI_IN}enable`, "*", on ? 1 : 0); engineRef?.send("/clockwork/midi/out/enable", "*", on ? 1 : 0); };
function disableMidi() {
  store.set("sp-midi", false);
  if (midi) midiPorts_(false);
  buildPrefs();
}
async function enableMidi() {
  if (midi) { store.set("sp-midi", true); midiPorts_(true); buildPrefs(); return midi; }
  if (inPlugin) return null;   // none of this is a plugin's: its MIDI goes to and comes from its host, with no page in between
  if (!navigator.requestMIDIAccess) { toast(tr("this browser has no Web MIDI")); return null; }
  if (!engineRef) await ensureSession().catch(() => {});      // MIDI hangs off the engine's front
  if (!engineRef) { toast(tr("MIDI error - audio engine isn't available")); return null; }
  try {
    // sysex is not asked for: it is what raises the browser's permission prompt, and nothing here reads or sends it
    midi = await engineRef.enableMidi({ requestAccess: () => navigator.requestMIDIAccess() });
    if (!midi) throw engineRef.midiError ?? new Error("no MIDI on this host");
    engineRef.on("in", midiInbound);
    // Subscribed, or the front drops every event before the page sees it (host_front.js _takeEvent). The
    // subscribe answers with the ports as they stand, which is where midiIns and midiOuts come from.
    engineRef.send("/clockwork/midi/notify/subscribe");
    // Ports are closed until opened, as they are natively. Sonic Pi listens to every input, and sends to every
    // output because a program may name any of them (midi_note_on port: "*").
    midiPorts_(true);
    store.set("sp-midi", true);
    buildPrefs();
  } catch (e) {
    midi = null;
    store.set("sp-midi", false);
    toast(tr("MIDI: %1", e.message ?? e));
    buildPrefs();
  }
  return midi;
}

// ── Game controllers, as native's (gamepad_api.rb, and its Preferences: "Game Controllers") ───────────────
// The engine's front reads the Gamepad API (the engine is made with gamepad: true, sonic_pi.js); a pad's buttons
// and sticks become cues in the runtime's worker, which reads the engine's egress (live-worker.js padIn). This
// side keeps what native's preferences keep: incoming cues on or off, and the pads the player has muted, each
// asked of the engine (/clockwork/gamepad/enable) and asked again whenever a pad comes back, since the engine
// forgets a pad's setting when it leaves. Subscribing is what brings the pads' comings and goings here.
const gamepadPrefs = { cues: store.get("sp-gamepad-cues", true), off: new Set(store.get("sp-gamepads-off", [])) };
let gamepads = [];   // [name, enabled], as the engine last said
const PAD_DEVICES = "/clockwork/gamepad/devices";
function startGamepads() {
  if (!engineRef?.gamepad) return;   // no Gamepad API here, or its front did not come up (engineRef.gamepadError)
  engineRef.on("in", gamepadInbound);
  engineRef.send("/clockwork/gamepad/notify/subscribe");   // answered with the pads there now
  applyGamepads();
}
// every pad as the player wants it: all off with the cues, else each one but the muted
function applyGamepads() {
  if (!engineRef?.gamepad) return;
  engineRef.send("/clockwork/gamepad/enable", "*", gamepadPrefs.cues ? 1 : 0);
  if (gamepadPrefs.cues) for (const name of gamepadPrefs.off) engineRef.send("/clockwork/gamepad/enable", name, 0);
}
// "/clockwork/gamepad/devices[.reply] <n> [name enabled]*"
function gamepadInbound(m) {
  if (m?.[0] !== PAD_DEVICES && m?.[0] !== `${PAD_DEVICES}.reply`) return;
  const pairs = m.slice(2);
  gamepads = [];
  for (let i = 0; i + 1 < pairs.length; i += 2) gamepads.push([String(pairs[i]), !!pairs[i + 1]]);
  // a pad that is back comes back enabled: muted again, as the player left it (the engine rebroadcasts only on a change)
  for (const [name, on] of gamepads) if (on && (!gamepadPrefs.cues || gamepadPrefs.off.has(name))) engineRef.send("/clockwork/gamepad/enable", name, 0);
  buildPrefs();
}
function setGamepadCues(on) {
  gamepadPrefs.cues = on;
  store.set("sp-gamepad-cues", on);
  applyGamepads();
}
function setGamepadOn(name, on) {
  if (on) gamepadPrefs.off.delete(name); else gamepadPrefs.off.add(name);
  store.set("sp-gamepads-off", [...gamepadPrefs.off]);
  if (gamepadPrefs.cues) engineRef?.send("/clockwork/gamepad/enable", name, on ? 1 : 0);
}

// ── Recording, as native's: the button starts a recording of everything playing and, pressed again, stops it
// and saves the WAV. SuperSonic captures the mix out of its shared memory (startCapture, SAB mode), so the
// page needs the cross-origin isolation the server sends; without it the button says so. ─────────────────
// SuperSonic's capture is a ring a second long, read from the page: the recording drains it every quarter
// second into 16-bit chunks, so a take can run as long as memory allows (an hour is ~700 MB as floats, ~350 MB here)
let recording = null;   // { chunks: Int16Array[], frames, sampleRate, channels, tick }
// Record runs the code too when nothing is playing, so a take starts with the music; a performance under way is
// recorded as it is, its edits not yet run left alone (native's MainWindow::recordingStarted). A preference turns it off.
const recordPrefs = { runsCode: store.get("sp-record-runs-code", true) };
const recBtn = $("btn-record");
const REC_MAX_SECS = 60 * 60;
function recordingUnavailable() {
  if (inPlugin) return tr("Recording is not available in the plugin yet: record the track in the host");
  if (globalThis.crossOriginIsolated) return null;
  return tr("Recording needs the site's cross-origin isolation (the headers scripts/serve.mjs sends): not on this host");
}
async function toggleRecording() {
  if (recording) return stopRecording();
  if (recordingUnavailable()) return toast(tr("Recording error"));   // the reason is the button's tooltip
  const s = await ensureSession();
  if (!s || !engineRef) return;
  try { engineRef.startCapture(); } catch (e) { return toast(tr("Recording: %1", describe(e)), true); }   // assertive, as native's
  recording = { chunks: [], frames: 0, sampleRate: 0, channels: 2, tick: 0 };
  recBtn.classList.add("on");
  recBtn.dataset.tipTitle = tr("Stop Recording");
  recBtn.title = keys.title(tr("Stop recording and save the WAV"), "Record");
  toast(tr("Recording"));   // said once (toast speaks it)
  recording.tick = setInterval(() => { drainCapture(); if (recording && recording.frames / (recording.sampleRate || 48000) >= REC_MAX_SECS) { toast(tr("Recording stopped after an hour")); stopRecording(); } }, 250);
  // the capture is taking sound: the run's first note is in it. Logged in this step, the one that lights the button,
  // so a check that sees the button lit sees the line or knows it will not come (browser-check.mjs recordChecks)
  if (recordPrefs.runsCode && !liveJobs) {
    logs.add("GUI", "recording started with nothing playing: running the code");
    run();
  }
}
// the ring's contents since the last drain, as 16-bit PCM; the capture restarted at once so the next drain follows on
function drainCapture(final = false) {
  const cap = engineRef.stopCapture();
  if (!final) engineRef.startCapture();
  if (!cap || !cap.frames) return;
  const r = recording, ch = cap.right ? 2 : 1, n = cap.frames;
  const pcm = new Int16Array(n * ch);
  const q = (v) => { const c = Math.max(-1, Math.min(1, v)); return c < 0 ? c * 0x8000 : c * 0x7fff; };
  for (let i = 0, o = 0; i < n; i++) { pcm[o++] = q(cap.left[i]); if (ch === 2) pcm[o++] = q(cap.right[i]); }
  r.chunks.push(pcm); r.frames += n; r.sampleRate = cap.sampleRate; r.channels = ch;
}
async function stopRecording() {
  if (!recording) return;
  clearInterval(recording.tick);
  const r = recording;
  recording = null;
  recBtn.classList.remove("on");
  paintRecordTitle();
  try { recording = r; drainCapture(true); } catch (e) { toast(tr("Recording: %1", describe(e))); } finally { recording = null; }
  status(tr("Stop recording..."));
  if (!r.frames) return toast(tr("Nothing was recorded"));
  const blob = wavBlob(r);
  const stamp = new Date().toISOString().replace(/[:T]/g, "-").slice(0, 19);
  const name = `sonic-pi-${stamp}.wav`;
  const saved = await saveNamed(name, blob);
  if (!saved) return;
  toast(tr("Saved %1: %2 s", saved, (r.frames / r.sampleRate).toFixed(1)));
  logs.add("Host", `recording saved: ${saved}, ${r.frames} frames at ${r.sampleRate} Hz`);
}
// the chunks as one 16-bit PCM WAV, stereo as native records
function wavBlob({ chunks, frames, sampleRate, channels }) {
  const head = new DataView(new ArrayBuffer(44));
  const str = (o, t) => { for (let i = 0; i < t.length; i++) head.setUint8(o + i, t.charCodeAt(i)); };
  const bytes = frames * channels * 2;
  str(0, "RIFF"); head.setUint32(4, 36 + bytes, true); str(8, "WAVE");
  str(12, "fmt "); head.setUint32(16, 16, true); head.setUint16(20, 1, true); head.setUint16(22, channels, true);
  head.setUint32(24, sampleRate, true); head.setUint32(28, sampleRate * channels * 2, true); head.setUint16(32, channels * 2, true); head.setUint16(34, 16, true);
  str(36, "data"); head.setUint32(40, bytes, true);
  return new Blob([head, ...chunks], { type: "audio/wav" });   // little-endian Int16Arrays, as the platform lays them
}
recBtn.addEventListener("click", toggleRecording);
// native's Start Recording action: its name, and its shortcut table's words
function paintRecordTitle() { recBtn.dataset.tipTitle = tr("Start Recording"); recBtn.title = keys.title(tr("Start recording to a WAV audio file"), "Record"); }
if (recordingUnavailable()) { recBtn.disabled = true; recBtn.title = recordingUnavailable(); }

// ── Preferences ───────────────────────────────────────────────────────────


// a slider, its value as shown and, given `reset`, a Reset after it (native's SizeRow). row.setValue shows a value set
// elsewhere without choosing it again
function slider(label, { min, max, step = 1, value, format = (v) => v, onInput, tip = null, reset = null }) {
  // a label around the slider, but a div once it holds a button too: a label holds no control but its own
  const row = el(reset ? "div" : "label", "pref-row");
  if (tip) row.title = tip;   // what it does, on hover, as native's preferences say it
  const input = el("input");
  Object.assign(input, { type: "range", min, max, step, value });
  // named by its words alone (the label around it holds the value too), and its value as shown: "25%", "18px"
  input.setAttribute("aria-label", label);
  const out = el("span", "pref-val");
  const show = (v) => { out.textContent = format(v); input.setAttribute("aria-valuetext", String(format(v))); };
  show(value);
  input.addEventListener("input", () => { show(Number(input.value)); onInput(Number(input.value)); });
  row.append(el("span", "", label), input, out);
  row.setValue = (v) => { input.value = String(v); show(Number(input.value)); };
  if (reset) {
    const b = el("button", "round-btn square pref-reset");
    b.innerHTML = icon("reset");
    b.type = "button";
    b.setAttribute("aria-label", reset.label);
    if (reset.tip) b.title = reset.tip;
    b.addEventListener("click", reset.onReset);
    input.before(b);
  }
  return row;
}
// a switch: its track, its glyph if it has one (the theme menu's, icons.js pref-…, lit while on as native tints it), its words
function toggle(label, on, onChange, tip = null, glyph = null) {
  const b = el("button", `switch${on ? " on" : ""}`);
  b.type = "button";
  if (tip) b.title = tip;   // the catch a label cannot carry, where there is one
  b.setAttribute("role", "switch");
  b.setAttribute("aria-checked", String(!!on));
  b.append(el("span", "track", null));
  if (glyph) { const g = el("span", "pref-icon"); g.innerHTML = icon(glyph, ""); g.setAttribute("aria-hidden", "true"); b.append(g); }
  b.append(el("span", "", label));
  b.firstChild.setAttribute("aria-hidden", "true");
  b.addEventListener("click", () => { b.classList.toggle("on"); b.setAttribute("aria-checked", String(b.classList.contains("on"))); onChange(b.classList.contains("on")); });
  const row = el("div", "pref-row");
  row.appendChild(b);
  return row;
}
// options with a glyph are drawn as their glyphs, the chosen one's name beside its own (each button named for a
// screen reader all the same)
function segmented(options, current, onPick) {
  const seg = el("div", "seg");
  for (const [id, label, glyph, tip] of options) {
    const b = el("button", id === current ? "active" : "", glyph ? null : label);
    if (glyph) { seg.classList.add("seg-glyphs"); b.innerHTML = icon(glyph); b.append(el("span", "seg-label", label)); b.setAttribute("aria-label", label); }
    if (tip) { b.dataset.tipTitle = label; b.title = tip; }   // the option's name as the tip's heading, as native's radio buttons
    b.type = "button";
    b.setAttribute("aria-pressed", String(id === current));
    b.addEventListener("click", () => { [...seg.children].forEach((c) => { c.classList.toggle("active", c === b); c.setAttribute("aria-pressed", String(c === b)); }); onPick(id); });
    seg.appendChild(b);
  }
  return seg;
}

// A panel's head: its title, and a dialog's close, as About's: the X at the top right closes it, and the focus goes back
// to the button that opens it
function panelTop(title, close, opener) {
  const top = el("div", "panel-top"), shut = el("button", "round-btn square dialog-close");
  shut.type = "button"; shut.title = tr("Close (Esc)"); shut.setAttribute("aria-label", tr("Close"));
  shut.innerHTML = icon("x");
  shut.addEventListener("click", () => { close(); opener.focus(); });
  top.append(el("h2", "panel-title", title), shut);
  return top;
}

// The colour theme, the bar's own widget (its palette button, at the right of the site's bar): the schemes, each
// shown in its own colours, then the hue, its spread, monochrome and invert, as native's theme preferences have them
const themeButton = siteNav.querySelector(".sn-theme"), themeMenu = $("theme-menu");
function buildThemeMenu() {
  const st = theme.settings();
  themeMenu.textContent = "";
  themeMenu.append(panelTop(tr("Colour theme"), () => showThemeMenu(false), themeButton));
  const grid = el("div", "scheme-grid");
  for (const s of theme.schemes()) {
    const b = el("button", `scheme-btn${s.id === st.scheme ? " active" : ""}`);
    b.type = "button";
    b.dataset.scheme = s.id;
    b.setAttribute("aria-pressed", String(s.id === st.scheme));
    // native's ThemeCard: the scheme's background, the toolbar's λ Δ π above its name in its text colour — each glyph
    // in one of the scheme's main colours (its accent, its numbers, its keywords), all as the adjustments now make them
    const glyphs = el("span", "scheme-glyphs");
    glyphs.setAttribute("aria-hidden", "true");
    for (const g of ["info", "help", "prefs"]) { const i = el("i", "scheme-glyph"); i.style.setProperty("--icon", `url(data/toolbar/${g}.png)`); glyphs.appendChild(i); }
    b.append(glyphs, el("span", "scheme-name", s.name));
    paintSchemeCard(b);
    b.addEventListener("click", () => {
      theme.set({ scheme: s.id });
      for (const o of grid.children) { const on = o === b; o.classList.toggle("active", on); o.setAttribute("aria-pressed", String(on)); }
    });
    grid.appendChild(b);
  }
  themeMenu.appendChild(grid);
  themeMenu.appendChild(slider(tr("Rotate hue"), { min: 0, max: 359, value: st.hue, format: (v) => `${v}°`, tip: tr("Drag or scroll to rotate the hue of every colour."), onInput: (v) => theme.set({ hue: v }) }));
  themeMenu.appendChild(slider(tr("Spread hue"), { min: 0, max: 100, value: st.spread, format: (v) => `${v}%`, tip: tr("Drag or scroll to spread the colours apart."), onInput: (v) => theme.set({ spread: v }) }));
  const foot = el("div", "tm-foot"), switches = el("div", "tm-switches");
  switches.append(toggle(tr("Monochrome"), st.monochrome, (on) => theme.set({ monochrome: on }), tr("Show the whole interface in greyscale."), "pref-monochrome"),
    toggle(tr("Invert colours"), st.invert, (on) => theme.set({ invert: on }), tr("Invert every colour."), "pref-invert"));
  const reset = el("button", "sp-mini-btn tm-reset", tr("Reset theme"));
  reset.type = "button";
  reset.title = tr("Reset hue, spread, monochrome and invert.");
  reset.addEventListener("click", () => { theme.resetMods(); buildThemeMenu(); themeMenu.querySelector(".tm-reset")?.focus(); status(tr("Theme reset")); });
  foot.append(switches, reset);
  themeMenu.appendChild(foot);
}
const CARD_GLYPH_COLOURS = ["HighlightedBackground", "NumberForeground", "KeywordForeground"];
function paintSchemeCard(b) {
  const id = b.dataset.scheme, c = (k) => theme.preview(id, k);
  b.style.background = c("Background");
  b.style.color = c("Foreground");
  b.style.setProperty("--card-border", c("WindowBorder") ?? c("Foreground"));
  [...b.querySelectorAll(".scheme-glyph")].forEach((g, i) => { g.style.background = c(CARD_GLYPH_COLOURS[i]) ?? c("HighlightedBackground"); });
}
// the cards follow the adjustments as they are made (a hue dragged, monochrome on)
theme.onChange(() => { if (!themeMenu.hidden) for (const b of themeMenu.querySelectorAll(".scheme-btn")) paintSchemeCard(b); });
function showThemeMenu(on) {
  if (on === !themeMenu.hidden) return;
  if (on) {
    buildThemeMenu();
    const r = themeButton.getBoundingClientRect();
    themeMenu.style.setProperty("--picker-top", `${Math.round(r.bottom) + 6}px`);
    themeMenu.style.setProperty("--menu-right", `${Math.round(Math.max(12, window.innerWidth - r.right))}px`);
  }
  themeMenu.hidden = !on;
  themeButton.setAttribute("aria-expanded", String(on));
  themeButton.classList.toggle("on", on);
  if (on) (themeMenu.querySelector(".scheme-btn.active") ?? themeMenu.querySelector("button"))?.focus();
  else if (themeMenu.contains(document.activeElement)) themeButton.focus();
}
themeButton.addEventListener("click", () => showThemeMenu(themeMenu.hidden));
document.addEventListener("pointerdown", (e) => { if (!themeMenu.hidden && !themeMenu.contains(e.target) && !themeButton.contains(e.target)) showThemeMenu(false); }, true);
window.addEventListener("keydown", (e) => { if (e.key === "Escape" && !themeMenu.hidden) { e.stopPropagation(); e.preventDefault(); showThemeMenu(false); themeButton.focus(); } }, true);   // the keyboard's way out, before the page's own Escape (window's capture is first); back where it came in (Safari does not focus a clicked button)
window.addEventListener("resize", () => showThemeMenu(false));

// the Code size slider showing, kept to the code's size however it changes (its keys, Reset), as native's Preferences
let showCodeSize = () => {};
editor.onFontSize(() => showCodeSize());
// The MIDI preferences of a page that has ports of its own (the web; not a plugin, whose port is its host's).
// The switch for it, in the MIDI preferences of both the web and the plugin
function midiNotesOffSwitch() {
  return toggle(tr("Send All Notes Off on Stop"), midiNotesOffOnStop(), (on) => { store.set("sp-midi-notes-off-on-stop", on); if (inPlugin) sendStopKeys(); },
    tr("When enabled, Stop sends All Notes Off to every MIDI output, so no notes are left hanging."));
}

function midiPrefs(box) {
  const midiOn = !!store.get("sp-midi", false);
  const midiSwitch = toggle(tr("Enable MIDI"), midiOn && !!navigator.requestMIDIAccess, (on) => (on ? enableMidi() : disableMidi()),
    tr("Enable communication with connected MIDI devices. Incoming MIDI events (note on, cc, etc) are received as cues. Outgoing MIDI is via the midi functions (see the reference)"));
  // no Web MIDI: Safari on a Mac (another browser has it, or the app), or any browser on an iPhone or iPad (none has)
  const iosDevice = /iPhone|iPad|iPod/.test(navigator.userAgent) || (/Macintosh/.test(navigator.userAgent) && navigator.maxTouchPoints > 1);
  const noMidi = iosDevice ? tr("Apologies, MIDI is not supported in the browser on your device.")
    : tr("Apologies, MIDI isn't something that Apple's Safari supports. Either switch to a different browser or download the native app.");
  if (!navigator.requestMIDIAccess) {
    const b = midiSwitch.querySelector("button");
    b.disabled = true;
    b.title = noMidi;
  }
  box.appendChild(midiSwitch);
  if (navigator.requestMIDIAccess) box.appendChild(midiNotesOffSwitch());
  if (!navigator.requestMIDIAccess) box.appendChild(el("div", "device-list", noMidi));
  else if (midiOn && !midi) box.appendChild(el("div", "device-list", tr("Press Run to list the ports")));
  else if (midiOn) {
    const { ins, outs } = midiPorts();
    box.appendChild(el("div", "device-list", tr("In: %1", ins.length ? ins.map(([n]) => n).join(", ") : trc("no MIDI ports", "none"))));
    box.appendChild(el("div", "device-list", tr("Out: %1", outs.length ? outs.map(([n]) => n).join(", ") : trc("no MIDI ports", "none"))));
  }
}

// The preferences' tabs, by what the player wants to change: each its name and its glyph (icons.js); what each shows is buildPrefs'
const PREF_TABS = [["code", tr("Code"), "file-code"], ["run", tr("Run"), "player-play"], ["animate", tr("Animate"), "pref-flash-bright"], ["scope", tr("Scope"), "scope-levels"], ["log", tr("Log"), "pref-log"], ["controllers", tr("Controllers"), "pref-gamepad"], ["keys", tr("Keyboard"), "pref-keyboard"]];
let prefTab = store.get("sp-pref-tab", "code");
if (!PREF_TABS.some(([id]) => id === prefTab)) prefTab = "code";
function showPrefTab(id) {
  if (id === prefTab) return;
  prefTab = id; store.set("sp-pref-tab", id);
  buildPrefs();
  prefsScroll.scrollTop = 0;
}
// what a control in the preferences is, the same in a pane built again: its group, and what it is and is called
const prefName = (e) => [e.closest(".pref-group")?.getAttribute("aria-labelledby"), e.tagName, e.type, e.getAttribute("aria-label") ?? e.textContent.trim()].join("|");

// The language the app is in, as native's Preferences > Language: the person's own (the browser's or the system's) or
// one of those there are, each by its name in itself; i18n.js DEFAULT_LANGUAGE until one is chosen. A language partly translated says how much of it there is. A
// change is used the next time the app starts, as native's is (i18n.js)
let languageChosen = false;
function languagePrefs(box) {
  const row = el("label", "pref-row"), select = el("select", "sc-select"), label = tr("Language");
  row.title = tr("Change the language of the interface and tutorial.");
  select.setAttribute("aria-label", label);
  const options = [[SYSTEM, tr("System language")], ...languages().map(({ code, translated }) => [code, translated < 1 ? tr("%1 (%2% translated)", languageName(code), Math.round(translated * 100)) : languageName(code)])];
  for (const [v, text] of options) select.append(Object.assign(el("option", "", text), { value: v }));
  const kept = store.get(LANGUAGE_KEY, DEFAULT_LANGUAGE);
  select.value = options.some(([v]) => v === kept) ? kept : DEFAULT_LANGUAGE;
  select.addEventListener("change", () => { store.set(LANGUAGE_KEY, select.value); languageChosen = true; buildPrefs(); });
  row.append(el("span", "", label), select);
  box.appendChild(row);
  if (languageChosen) box.appendChild(el("div", "device-list", tr("The new language will be applied when you next start Sonic Pi.")));
}

// The foot of the preferences while there is more below: the settings fade out under a chevron, which scrolls on to them
// (style.css .pref-more). For the eye and the pointer alone: the keyboard and a screen reader reach every setting as it is
const showPrefsMore = () => $("prefs-pane").classList.toggle("more", prefsScroll.scrollHeight - prefsScroll.clientHeight - prefsScroll.scrollTop > 8);
// The settings alone scroll, and bounce at their ends on a phone: the title and the tabs over them stay where they are
const prefsScroll = el("div", "pref-scroll");
prefsScroll.addEventListener("scroll", showPrefsMore, { passive: true });
const prefsSized = new ResizeObserver(() => {
  $("prefs-pane").style.setProperty("--bar", `${prefsScroll.offsetWidth - prefsScroll.clientWidth}px`);   // what the scrollbar takes, which the title and the tabs leave too (.pref-head)
  showPrefsMore();
});
function prefsMore() {
  const more = el("div", "pref-more"), down = el("button");
  more.setAttribute("aria-hidden", "true");
  down.type = "button"; down.tabIndex = -1;
  down.innerHTML = icon("chevron-down");
  down.addEventListener("click", () => prefsScroll.scrollBy({ top: prefsScroll.clientHeight - more.offsetHeight, behavior: motionPrefs.reduce ? "auto" : "smooth" }));
  more.append(down);
  return more;
}

function buildPrefs() {
  const pane = $("prefs-pane");
  if (!document.body.classList.contains("prefs-open")) return;
  // Rebuilt whole (a tab chosen, a device plugged in, a keymap changed): the control that had focus is found again in
  // the new one by what it is and says, so a keyboard or screen reader user stays put, as native's preferences, which
  // change in place, keep them
  const had = pane.contains(document.activeElement) ? prefName(document.activeElement) : null;
  const scroll = prefsScroll.scrollTop;
  showCodeSize = () => {};

  const head = el("div", "pref-head"), tabs = el("div", "pref-tabs"), body = el("div", "pref-body");
  tabs.setAttribute("role", "tablist");
  tabs.setAttribute("aria-label", tr("Preferences"));
  for (const [id, name, glyph] of PREF_TABS) {
    const on = id === prefTab, b = el("button", on ? "active" : "");
    b.innerHTML = icon(glyph);
    b.append(el("span", "", name));
    b.type = "button"; b.id = `pref-tab-${id}`; b.dataset.pref = id; b.tabIndex = on ? 0 : -1;
    b.setAttribute("role", "tab");
    b.setAttribute("aria-selected", String(on));
    b.setAttribute("aria-controls", "pref-body");
    b.addEventListener("click", () => { showPrefTab(id); $(`pref-tab-${id}`).focus(); });
    tabs.append(b);
  }
  // a tablist's keys: the arrows, Home and End choose
  tabs.addEventListener("keydown", (e) => {
    const at = PREF_TABS.findIndex(([id]) => id === prefTab), n = PREF_TABS.length;
    const to = { ArrowRight: (at + 1) % n, ArrowLeft: (at + n - 1) % n, Home: 0, End: n - 1 }[e.key];
    if (to === undefined || e.metaKey || e.ctrlKey || e.altKey) return;
    e.preventDefault();
    showPrefTab(PREF_TABS[to][0]);
    $(`pref-tab-${PREF_TABS[to][0]}`).focus();
  });
  body.id = "pref-body";
  body.setAttribute("role", "tabpanel");
  body.setAttribute("aria-labelledby", `pref-tab-${prefTab}`);
  head.append(panelTop(tr("Preferences"), () => showPrefs(false), $("btn-prefs")), tabs);
  prefsScroll.replaceChildren(body, prefsMore());
  pane.replaceChildren(head, prefsScroll);
  prefsSized.disconnect(); prefsSized.observe(prefsScroll); prefsSized.observe(body);   // a group shown or hidden, the window resized

  // A group: its heading, and its settings in `box`. With no name it is the tab's own, under no heading. Given `on`, the heading is the group's own switch, and its
  // settings show only while it is on
  let box = body;
  const group = (name = null, on = null, onChange = null, tip = null) => {
    const section = el("section", "pref-group"), head = el("h3"), rows = el("div", "pref-rows");
    box = rows;
    section.setAttribute("role", "group");
    body.append(section);
    if (!name) { section.setAttribute("aria-labelledby", `pref-tab-${prefTab}`); section.append(rows); return; }
    head.id = `pref-${prefTab}-group-${body.children.length}`;   // its place, not its name: a name is in any language
    section.setAttribute("aria-labelledby", head.id);
    if (on === null) head.textContent = name;
    else {
      head.append(toggle(name, on, (v) => { rows.hidden = !v; onChange(v); }, tip).firstChild);
      rows.hidden = !on;
    }
    section.append(head, rows);
  };
  // The settings that belong to one switch, under it and showing only while it is on: gives the box for them
  const under = (row, into = box) => {
    const b = row.firstChild, rows = el("div", "pref-under");
    const show = () => { rows.hidden = b.getAttribute("aria-checked") !== "true"; };
    b.addEventListener("click", show);
    show();
    into.append(row, rows);
    return rows;
  };
  // a setting that is a choice of a few: its name, and the choices
  const choice = (name, tip, seg) => {
    const row = el("div", "pref-row");
    row.title = tip;
    seg.setAttribute("role", "group");
    seg.setAttribute("aria-label", name);
    row.append(el("span", "", name), seg);
    box.append(row);
  };

  const TABS = {
    code() {
      group();
      const codeSize = slider(tr("Code size"), { min: 8, max: 40, value: editor.fontSize(), format: (v) => `${v}px`, tip: sizeTitle(tr("The size of the code in every buffer."), "TextZoomOut", "TextZoomIn"), onInput: (v) => editor.setFontSize(v),
        reset: { label: tr("Reset code size"), tip: tr("Reset the code size."), onReset: () => editor.resetFontSize() } });
      showCodeSize = () => codeSize.setValue(editor.fontSize());
      box.append(codeSize);
      box.append(toggle(tr("Indent on run"), editorPrefs.autoIndent, (on) => { editorPrefs.autoIndent = on; store.set("sp-auto-indent-on-run", on); }, keys.title(tr("Align the code every time you run it. When off, use Align Code"), "Align")));

      group(tr("Display"));
      box.append(toggle(tr("Block guides"), !document.body.classList.contains("no-guides"), (on) => { document.body.classList.toggle("no-guides", !on); store.set("sp-block-guides", on); }, tr("When enabled, a faint line runs down the left of each do ... end block, where the block's own line is drawn as it plays.")));
      box.append(toggle(tr("Coloured current line"), !document.body.classList.contains("grey-line"), (on) => { document.body.classList.toggle("grey-line", !on); store.set("sp-line-outline-accent", on); }, tr("When enabled, the outline around the line with the cursor is drawn in the theme's accent colour. When disabled, it is drawn in grey.")));
      box.append(toggle(tr("Cursor position"), !document.body.classList.contains("no-caret-pos"), (on) => { document.body.classList.toggle("no-caret-pos", !on); store.set("sp-caret-pos-shown", on); }, tr("When enabled, Sonic Pi's editor will show a pane which will display context-specific information for the code such as the current line and position of the cursor.")));
      box.append(toggle(tr("Metronome controls"), !document.body.classList.contains("no-metro"), (on) => { document.body.classList.toggle("no-metro", !on); store.set("sp-metro-shown", on); }, tr("Toggle visibility of the metronome controls.")));

      group(tr("Language"));
      languagePrefs(box);
    },

    run() {
      group();
      box.append(toggle(tr("Run on next beat"), runOnBeat.on, (on) => { runOnBeat.on = on; store.set("sp-run-on-beat", on); saveArmedSoon(); }, tr("Run code quantised to the next beat.")));
      // a plugin records nothing (the host records the track)
      if (!inPlugin) box.append(toggle(tr("Run on record"), recordPrefs.runsCode, (on) => { recordPrefs.runsCode = on; store.set("sp-record-runs-code", on); },
        tr("When enabled, starting a recording while nothing is playing also runs the current buffer, so the recording begins with the music.")));
      box.append(toggle(tr("Speak run and stop"), a11yPrefs.speakTransport, (on) => { a11yPrefs.speakTransport = on; store.set("sp-speak-transport", on); setSpeakTransport(on); }, tr("When enabled, a screen reader says \"Run started\" and \"Stopped\".")));

      group(tr("Checks"));
      box.append(toggle(tr("Safe mode"), safeMode.on, (on) => { safeMode.on = on; store.set("sp-safe-mode", on); saveArmedSoon(); }, tr("Checks synth arguments before triggering. If disabled, certain synth opt values may create unexpectedly loud or uncomfortable sounds.")));
      box.append(toggle(tr("Warn about unknown opts"), unknownOpts.warn, (on) => { unknownOpts.warn = on; store.set("sp-warn-unknown-opts", on); saveArmedSoon(); },
        tr("When enabled, Sonic Pi warns you about opts a synth, FX or sample doesn't have (usually a typo).")));
      box.append(toggle(tr("External synths and FX"), externalSynths.on, (on) => { externalSynths.on = on; store.set("sp-external-synths", on); saveArmedSoon(); },
        tr("When enabled, Sonic Pi will allow synths and FX loaded via load_synthdefs to be triggered.\n\nWhen disabled, Sonic Pi will complain when you attempt to use a synth or FX which isn't recognised.")));

      group(tr("Audio"));
      box.append(toggle(tr("Low latency"), lowLatency.on, (on) => { lowLatency.on = on; store.set("sp-low-latency", on); },
        tr("Use the smallest audio buffer for the lowest latency. Turn this off if the sound crackles. Applies after a reload.")));
      const flightParts = under(toggle(tr("Flight recorder"), flight.recording, (on) => { store.set("sp-flight", on); if (on) flight.start(); else flight.stop(); buildPrefs(); },
        tr("When enabled, Sonic Pi records its timing ten times a second, for a flight report.")));
      const flightRow = el("div", "pref-row pref-buttons");
      const markBtn = el("button", "sp-mini-btn", tr("Mark this moment"));
      markBtn.title = keys.title(tr("Mark this moment in the flight recorder"), "FlightMark");
      markBtn.addEventListener("click", () => { if (flightOff()) return; flight.mark("heard", "the player heard something"); toast(tr("marked")); });
      const saveBtn = el("button", "sp-mini-btn", tr("Save report"));
      saveBtn.title = keys.title(tr("Save a flight report to share when something goes wrong"), "FlightSave");
      saveBtn.addEventListener("click", () => { if (!flightOff()) flight.save(); });
      markBtn.disabled = saveBtn.disabled = !flight.recording;
      flightRow.append(markBtn, saveBtn);
      flightParts.append(flightRow);
    },

    // the code's flashes: as it plays, and as it is run (Run, and a card's Play)
    animate() {
      group(tr("Clockwork Animation"), flashPrefs.code, (on) => { flashPrefs.code = on; store.set("sp-flash-code", on); }, tr("When enabled, the code that triggers a sound flashes."));
      // Cogs (the clockwork style in the code) or Flash (standard): how a line looks as it flashes (Run's flash has its own preferences, below)
      choice(tr("Style"), tr("How code looks as it flashes"), segmented([
        ["clockwork", tr("Cogs"), null, tr("A dashed border that ticks round each time the code triggers a sound, and stays lit while the sound or loop is going.")],
        ["standard", tr("Flash"), null, tr("A plain wash over the code that fades after each sound.")],
      ], flashPrefs.style, (s) => { flashPrefs.style = s; store.set("sp-flash-style", s); applyFlashStyle(); if (aliveFrame) cancelAnimationFrame(aliveFrame); paintHeld(); }));
      box.append(slider(tr("Brightness"), { min: 5, max: 100, value: flashPrefs.brightness, format: (v) => `${v}%`, tip: tr("Drag or scroll to change how bright the code flash is."), onInput: (v) => { flashPrefs.brightness = v; store.set("sp-flash-brightness", v); theme.setFlashBrightness(v); } }));
      box.append(slider(tr("Fade"), { min: FLASH_FADE.least, max: FLASH_FADE.most, step: FLASH_FADE.step, value: flashPrefs.fade, format: (v) => `${v} ms`, tip: tr("Drag or scroll to change how long the code flash takes to fade."), onInput: (v) => { flashPrefs.fade = v; store.set("sp-flash-fade", v); editor.setFlashFade(v); } }));
      box.append(toggle(tr("Glow"), flashPrefs.rings, (on) => { flashPrefs.rings = on; store.set("sp-flash-glow-code", on); editor.setFlashGlow(on); }, tr("When enabled, code glows softly as it flashes: a line that triggers a sound, and a live_loop or with_fx block.")));
      const looks = under(toggle(tr("List elements"), flashPrefs.look, (on) => { flashPrefs.look = on; store.set("sp-flash-look", on); if (!on) clearLooks(); }, tr("When enabled, the element a list gives is lit in the code.")), box);
      looks.append(toggle(tr("Invert"), flashPrefs.lookInvert, (on) => { flashPrefs.lookInvert = on; store.set("sp-flash-look-invert", on); $("editor-mount").classList.toggle("look-invert", on); }, tr("When enabled, the element a list gives is shown with its colours inverted, not with a box round it.")));
      looks.append(slider(tr("Trail"), { min: LOOK_TRAIL.least, max: LOOK_TRAIL.most, step: LOOK_TRAIL.step, value: flashPrefs.lookTrail, format: (v) => `${v} ms`, tip: tr("Drag or scroll to change how long a list element takes to fade after the list moves on."), onInput: (v) => { flashPrefs.lookTrail = v; store.set("sp-flash-look-trail", v); editor.setLookTrail(v); } }));

      // the border is the bright flash's, and the glow the border's
      group(tr("Run Animation"), flashPrefs.run, (on) => { flashPrefs.run = on; store.set("sp-flash-run", on); }, tr("When enabled, the code you run flashes."));
      const bright = under(toggle(tr("Bright"), flashPrefs.bright, (on) => { flashPrefs.bright = on; store.set("sp-flash-run-bright", on); editor.setRunFlash(flashPrefs); }, tr("When enabled, the code you run flashes brightly in the theme's accent colour: a big cue for an audience. When disabled, it flashes softly in the text's colour.")), box);
      const border = under(toggle(tr("Border"), flashPrefs.border, (on) => { flashPrefs.border = on; store.set("sp-flash-run-border", on); editor.setRunFlash(flashPrefs); }, tr("When enabled, a border flashes round the code you run.")), bright);
      border.append(toggle(tr("Glow"), flashPrefs.glow, (on) => { flashPrefs.glow = on; store.set("sp-flash-run-glow", on); editor.setRunFlash(flashPrefs); }, tr("When enabled, the border round the code you run glows.")));

      group(tr("Motion"));
      box.append(toggle(tr("Reduce animations"), motionPrefs.reduce, (on) => setReduceMotion(on, true), tr("When enabled, nothing in Sonic Pi's interface moves or flashes. It follows your system's reduce motion setting unless you change it here.")));
    },

    scope() {
      group(tr("Main scope"));
      choice(tr("View"), tr("Select scope type"), segmented(SCOPE_MODES, scope.mode, (m) => { const line = scope.mode === "line"; scope.mode = m; paintScopeMode(); saveScope(); if (line !== (m === "line")) buildPrefs(); }));
      if (scope.mode !== "line") {   // the bar's line has none of these
        box.append(slider(tr("Line width"), { min: 1, max: 6, step: 0.5, value: scope.lineWidth, tip: tr("Width of the scope's lines"), onInput: (v) => { scope.lineWidth = v; saveScope(); } }));
        box.append(slider(tr("Glow"), { min: 0, max: 24, value: scope.glow, tip: tr("How much the scope's lines glow"), onInput: (v) => { scope.glow = v; saveScope(); } }));
        box.append(slider(tr("Trail"), { min: 0, max: 95, value: Math.round(scope.trail * 100), format: (v) => `${v}%`, tip: tr("How long the scope's lines take to fade"), onInput: (v) => { scope.trail = v / 100; saveScope(); } }));
      }

      group(tr("Live loop scopes"), loopScopePrefs.show, (on) => { loopScopePrefs.show = on; store.set("sp-loop-scopes", on); paintLoopScopes(); }, tr("When enabled, each live loop shows a small scope next to its code."));
      box.append(toggle(tr("Scrolling"), loopScopePrefs.scroll, (on) => { loopScopePrefs.scroll = on; store.set("sp-loop-scope-scroll", on); }, tr("When enabled, live loop scopes scroll like a strip chart.")));
    },

    log() {
      group(tr("Log"));
      // right is bigger, its end the code's own size (native's Preferences > Logging)
      box.append(slider(tr("Text size"), { min: -LOG_SMALLER.max, max: 0, value: -editor.logSmaller(), format: (v) => (v ? tr("%1px smaller", -v) : tr("Same as the code")), tip: tr("How much smaller the log text is than the code."), onInput: (v) => editor.setLogSmaller(-v) }));
      box.append(toggle(tr("Print synths"), logPrefs.synths, (on) => { logPrefs.synths = on; store.set("sp-log-synths", on); saveArmedSoon(); }, tr("If disabled, activity such as synth and sample triggering will not be printed to the log by default.")));
      box.append(toggle(tr("Print cues"), logPrefs.cues, (on) => { logPrefs.cues = on; store.set("sp-log-cues", on); saveArmedSoon(); }, tr("If disabled, cues will still trigger. However, they will not be visible in the logs.")));
      box.append(toggle(tr("Clear on run"), logPrefs.clearOnRun, (on) => { logPrefs.clearOnRun = on; store.set("sp-clear-log-on-run", on); }, tr("If enabled, the log is cleared each time the run button is pressed.")));

      // the pane under the log, as native's "Show cue log" and its shortcut (ShowCueLog). A narrow page has the cues in a tab of their own
      if (!phoneMedia.matches) {
        group(tr("Cues"));
        box.append(toggle(tr("Cues pane"), shown.cues, (on) => toggleShown("cues", on), tr("Toggle visibility of cue log which displays internal cues & incoming OSC/MIDI messages.")));
      }
    },

    controllers() {
      // on or off (the first time on, the browser asks), then the ports it found
      group("MIDI");
      // A plugin's MIDI is its host's, always on and with nothing to choose: the one port is said, and that is all.
      if (inPlugin) {
        box.appendChild(el("div", "device-list", tr("MIDI in and out to the host DAW is enabled under the port name \"%1\"", HOST_MIDI_PORT)));
        box.appendChild(midiNotesOffSwitch());
      } else midiPrefs(box);


      // native's Game Controllers: incoming cues on or off, and each pad there now, on or off
      // the switch is there from the start (it is kept, and asked of the engine when it boots); the pads once it has
      // A plugin reads the controllers itself, always: its section says so and names them, with no switch (gamepad-prefs.js).
      group(tr("Game controllers"));
      const pads = gamepadSection({
        inPlugin, browserApi: !!navigator.getGamepads, cues: gamepadPrefs.cues, engine: !!engineRef, engineGamepad: !!engineRef?.gamepad,
        engineError: engineRef?.gamepadError ?? null, pads: inPlugin ? pluginPads : gamepads, describe,
      });
      if (pads.toggle) {
        const padSwitch = toggle(tr("Gamepad cues"), pads.toggle.on, (on) => { setGamepadCues(on); buildPrefs(); },
          tr("Automatically route incoming game controller events to cues."));
        if (pads.toggle.disabled) padSwitch.querySelector("button").disabled = true;
        box.appendChild(padSwitch);
      }
      for (const note of pads.notes) box.appendChild(el("div", "device-list", note));
      for (const [name] of pads.pads) {
        if (pads.padSwitches) box.appendChild(toggle(name, !gamepadPrefs.off.has(name), (on) => setGamepadOn(name, on), tr("Untick to ignore this device")));
        else box.appendChild(el("div", "device-list", name));
      }
    },

    keys() {
      group(tr("Shortcuts"));
      shortcutPrefs(box);

      group(tr("Touch"));
      box.append(toggle(tr("Virtual keyboard"), codeKeyboard.virtual, (on) => { codeKeyboard.setVirtual(on); buildPrefs(); }, tr("Use Sonic Pi's live coding keyboard in place of the system keyboard")));
      box.append(slider(tr("Keyboard delay"), { min: 0, max: 500, step: 50, value: codeKeyboard.delay, format: (v) => `${v} ms`, tip: tr("How long to hold a touch before the keyboard appears"), onInput: (v) => codeKeyboard.setDelay(v) }));
    },
  };
  TABS[prefTab]();

  prefsScroll.scrollTop = scroll;
  if (had) [...pane.querySelectorAll("button, input")].find((e) => prefName(e) === had)?.focus({ preventScroll: true });
}

// ── Keyboard shortcuts ────────────────────────────────────────────────────
// Native Sonic Pi's, in the keymap the player picked (shortcuts.js). A key
// press is looked up once, here, wherever the focus is, as native's QActions
// are the window's. The editing commands are the editor's and want it
// focused; a text field or a button keeps the keys it types or presses with;
// a key on two commands runs neither, as in Qt, and says so.

// native's commands the web build cannot do: their keys are left to the browser (there is nothing to do, and nothing
// worth a toast), and Preferences says why against each
const UNAVAILABLE = {
  Link: tr("Link is a native-app only feature"),
};

// the log, the cues and the toolbar's buttons, shown or hidden as native's View menu has them
const shown = { log: true, cues: true, buttons: true, ...store.get("sp-shown", {}) };
const paintShown = () => { for (const k of Object.keys(shown)) document.body.classList.toggle(`no-${k}`, !shown[k]); layOutSide(); };
const SHOWING = { log: tr("Showing log..."), cues: tr("Showing cue log..."), buttons: tr("Showing buttons...") };
const HIDING = { log: tr("Hiding log..."), cues: tr("Hiding cue log..."), buttons: tr("Hiding buttons...") };
const toggleShown = (k, on = !shown[k]) => {
  if (shown[k] !== on) status((on ? SHOWING : HIDING)[k]);
  shown[k] = on; store.set("sp-shown", shown); paintShown();
  buildPrefs();   // its switch there follows the shortcut
};
paintShown();

// a size's slider in the preferences, titled with both its keys, smaller and larger, as a menu item would show them
const sizeTitle = (text, smaller, larger) => { const a = keys.label(smaller), b = keys.label(larger); return a && b ? `${text} (${a} / ${b})` : text; };

const setPrefsOpen = (on) => { if (document.body.classList.contains("prefs-open") !== on) $("btn-prefs").click(); };

function focusPane(node) {
  if (!node || node.hidden || !node.offsetParent) return false;
  if (node === $("prefs-pane")) node = prefsScroll;   // what the arrow keys scroll
  if (!node.matches("input, button, select, textarea, [tabindex]")) node.tabIndex = -1;
  node.focus();
  return true;
}
// a help pane, and in it what native focuses (the docs' topics, a log's tail)
function focusDrawer(which, selector = null) {
  openDrawer(which);
  requestAnimationFrame(() => {
    const pane = $(`${which}-pane`);
    focusPane((selector && pane.querySelector(selector)) || pane);
  });
}
// native's F6 and Shift+F6: the editor, then each pane that shows, and round
function cycleFocus(step) {
  const drawer = document.body.dataset.drawer;
  const panes = [
    editor.view.contentDOM, $("error-pane"), $("log"), $("cues"), $("lk-bpm"),
    panelNow() === "prefs" ? $("prefs-pane") : null,
    drawer ? $(`${drawer}-pane`) : null,
  ].filter((n) => n && !n.hidden && n.offsetParent);
  const at = panes.findIndex((n) => n.contains(document.activeElement));
  const next = panes[at < 0 ? (step > 0 ? 0 : panes.length - 1) : (at + step + panes.length) % panes.length];
  if (next === editor.view.contentDOM) editor.focus();
  else focusPane(next);
}

// native's focus mode: the editor alone and full screen; again, and everything is back as it was
let beforeFocusMode = null;
function toggleFocusMode() {
  const canFullscreen = !(isIPad && !standalone);
  quietFullScreenChange = true;
  setTimeout(() => { quietFullScreenChange = false; }, 500);   // the browser's fullscreenchange comes later
  if (!beforeFocusMode) {
    beforeFocusMode = { drawer: document.body.dataset.drawer, prefs: document.body.classList.contains("prefs-open"), fullscreen: !!fullscreenElement() };
    openDrawer("");
    setPrefsOpen(false);
    document.body.classList.add("focus-mode");
    if (canFullscreen && !beforeFocusMode.fullscreen) $("btn-zen").click();
    editor.focus();
    status(tr("Focus mode on. Press %1 to exit.", keys.label("FocusMode") || "F10"));
  } else {
    status(tr("Focus mode off."));
    document.body.classList.remove("focus-mode");
    if (beforeFocusMode.drawer) openDrawer(beforeFocusMode.drawer);
    if (beforeFocusMode.prefs) setPrefsOpen(true);
    if (canFullscreen && !beforeFocusMode.fullscreen && fullscreenElement()) $("btn-zen").click();
    beforeFocusMode = null;
  }
}

// native's cycleThemes, in its order
const THEME_CYCLE = ["light", "dark", "mild_dark", "phosphor", "high_contrast", "signal"];
function cycleTheme() {
  const next = THEME_CYCLE[(THEME_CYCLE.indexOf(theme.settings().scheme) + 1) % THEME_CYCLE.length];
  theme.set({ scheme: next });
  toast(tr("theme: %1", theme.schemes().find((s) => s.id === next)?.name ?? next));
  buildPrefs();
}

// A file saved where the person picks (file-dialogs.js): the name it was saved as, or null when it wasn't. One that
// couldn't be saved is said in a toast and the Host log, with why.
async function saveNamed(name, blob, types = null) {
  try { return await saveFile(name, blob, types); } catch (e) {
    toast(tr("%1 could not be saved: %2", name, e?.message ?? e), true, 8000);
    logs.add("Host", `${name} could not be saved: ${describe(e)}`);
    return null;
  }
}

// native's Save As: the buffer to a file, where the person picks
async function saveBuffer({ quiet = false } = {}) {
  const name = `${fileName(workspace.bufferName(workspace.active))}.txt`;   // .txt, as native's Save As adds: opens on anything
  const saved = await saveNamed(name, new Blob([editor.getCode()], { type: "text/plain" }), [{ description: tr("Sonic Pi code"), accept: { "text/plain": [".txt", ".rb"] } }]);
  if (saved && !quiet) toast(tr("saved %1", saved));
  return saved;
}

// a name as a file's: what no system allows in one taken out
const fileName = (name) => name.replace(/[\/\\:*?"<>|\u0000-\u001f]+/g, "-").replace(/^[.\s]+|[.\s]+$/g, "") || "sonic-pi";
// native's Save Set As: the set showing as a .sonicpi file, which native Sonic Pi opens too
async function saveSet({ quiet = false } = {}) {
  const name = `${fileName(workspace.set().name)}.sonicpi`;
  const saved = await saveNamed(name, new Blob([workspace.fileText()], { type: "application/octet-stream" }), [{ description: tr("Sonic Pi set"), accept: { "application/octet-stream": [".sonicpi"] } }]);
  if (saved && !quiet) toast(tr("saved %1", saved));
  return saved;
}

// what each of native's commands does here; the editing ones (group Code) are editor.command's
const COMMANDS = {
  Run: () => run(),
  Stop: () => stop(),
  Save: () => saveBuffer(),
  Load: () => $("btn-load").click(),
  TextZoomIn: () => editor.setFontSize(editor.fontSize() + 1),
  TextZoomOut: () => editor.setFontSize(editor.fontSize() - 1),
  Scope: () => $("btn-scope").click(),
  CycleThemes: () => cycleTheme(),
  Info: () => $("btn-info").click(),
  Help: () => $("btn-help").click(),
  Prefs: () => $("btn-prefs").click(),
  Record: () => $("btn-record").click(),
  TabPrev: () => workspace.showBuffer((workspace.active + workspace.size - 1) % workspace.size),
  TabNext: () => workspace.showBuffer((workspace.active + 1) % workspace.size),
  ...Object.fromEntries(Array.from({ length: NUM_BUFFERS }, (_, i) => [`Tab${i}`, () => pickBuffer(i)])),   // the pads' own behaviour, jam and all
  TapTempo: () => tapTempo(),
  CycleFocusForward: () => cycleFocus(1),
  CycleFocusBack: () => cycleFocus(-1),
  FocusEditor: () => editor.focus(),
  FocusLogs: () => { toggleShown("log", true); focusPane($("log")); },
  FocusContext: () => focusPane($("caret-pos")),
  FocusCues: () => { toggleShown("cues", true); focusPane($("cues")); },
  FocusPrefs: () => { setPrefsOpen(true); focusPane($("prefs-pane")); },
  FocusHelpListing: () => focusDrawer("docs", ".docs-list"),
  FocusHelpDetails: () => focusDrawer("docs", ".docs-content"),
  FocusErrors: () => focusPane($("error-pane")) || toast(tr("no errors")),
  FocusHelpCards: () => focusDrawer("quickstart"),
  FocusHelpLogs: () => focusDrawer("logs", ".logs-body"),
  FocusHelpDebug: () => focusDrawer("debug"),   // native's Debug pane: the engine's metrics
  FocusBPMScrubber: () => focusPane($("lk-bpm")),
  FocusTimeWarpScrubber: () => { showWarpRow(true, true); focusPane($("lk-warp")); },
  ShowButtons: () => toggleShown("buttons"),
  ShowCueLog: () => toggleShown("cues"),
  ShowLog: () => toggleShown("log"),
  FullScreen: () => $("btn-zen").click(),
  FocusMode: () => toggleFocusMode(),
  ScopePaused: () => { scope.paused = !scope.paused; toast(scope.paused ? tr("scope paused") : tr("scope running")); },
  ContextualDocs: () => editor.command("ContextualDocs"),
  ReadCompletionDetails: () => editor.command("ReadCompletionDetails"),
  FlightMark: () => { if (flightOff()) return; flight.mark("heard", "the player heard something"); toast(tr("marked")); },
  FlightSave: () => { if (!flightOff()) flight.save(); },
};

// the platform's own clipboard, undo and select-all keys stay the browser's and the editor's, so a paste needs no permission
const PLATFORM_KEYS = { Copy: "Native+c", Cut: "Native+x", Paste: "Native+v", Undo: "Native+z", Redo: "Native+Shift+z", SelectAll: "Native+a" };
// held down, these repeat; a toggle does not
const REPEATS = new Set(["TextZoomIn", "TextZoomOut", "TabPrev", "TabNext", "CycleFocusForward", "CycleFocusBack"]);

const TEXT_INPUTS = /^(text|search|url|email|password|number|tel)$/;
function entryKind(t) {
  if (!t || t.closest(".cm-content")) return null;
  if (t.isContentEditable || t.tagName === "TEXTAREA") return "area";
  if (t.tagName === "INPUT" && TEXT_INPUTS.test(t.type)) return "field";
  if (t.tagName === "SELECT") return "select";
  if (t.tagName === "BUTTON" || t.tagName === "INPUT" || t.getAttribute("role") === "button") return "control";
  return null;
}
const MOVE_KEYS = new Set(["Backspace", "Delete", "ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "End", "PageUp", "PageDown", "Tab"]);
// what a focused text field, list or button does with a key itself, and a shortcut leaves to it, as a QLineEdit claims its keys
function takesKey(kind, chord, inSearch = false) {
  const c = parseChord(chord);
  const plain = !c.ctrl && !c.meta && !c.alt;
  if (kind === "control") return plain && !c.shift && (c.key === " " || c.key === "Enter" || MOVE_KEYS.has(c.key));
  // Shift+Enter is native's tap tempo everywhere but the find bar, where it is the previous match
  if (plain) return c.key.length === 1 || MOVE_KEYS.has(c.key) || (c.key === "Enter" && (kind !== "field" || !c.shift || inSearch));
  const mac = keys.platform === "mac";
  if ((mac ? c.meta && !c.ctrl : c.ctrl && !c.meta) && !c.alt && (/^[acvxzy]$/.test(c.key) || MOVE_KEYS.has(c.key))) return true;
  if (mac && c.ctrl && !c.meta && !c.alt && /^[abefnpdhktv]$/.test(c.key)) return true;     // a Mac's Cocoa keys, in every text field
  return c.alt && !c.ctrl && !c.meta && ["ArrowLeft", "ArrowRight", "Backspace", "Delete"].includes(c.key);
}

// A held main thread (a dialog up, a tab in the background) is logged with how long it was held and what the
// audio did after, so a stutter on return can be read in the Logs pane
{ let last = performance.now(); setInterval(() => { const now = performance.now(), gap = now - last; last = now; if (gap > 1000) { logs.add("Host", `main thread held for ${(gap / 1000).toFixed(1)} s; audio context ${engineRef?.audioContext?.state ?? "not booted"}, ${liveJobs} job(s) live`); } }, 250); }
// Leaving or reloading with sound playing, or a recording running, asks first. Chrome and Firefox let the page keep
// Cmd/Ctrl+R for Run (below); Safari reserves it for reload and lets no page stop it, so there this prompt is what stands
// between a reflex and a lost performance. Cmd+Return runs everywhere.
// A showcase never asks: it is a picture on another page, with nothing of a person's in it to lose.
window.addEventListener("beforeunload", (e) => { if (!showcase && (liveJobs || recording)) { e.preventDefault(); e.returnValue = ""; } });
// A phone or tablet's screen stays on while code runs or a recording is made: asleep, it hides the page, and the sound
// stops. Not in the plugin, whose sound isn't the page's.
if (!showcase && !inPlugin && window.matchMedia("(pointer: coarse)").matches) {
  const keepScreenOn = createScreenAwake({ refused: (e) => logs.add("Host", `the screen can't be kept on: ${describe(e)}`) });
  setInterval(() => keepScreenOn(liveJobs > 0 || !!recording), 500);
}
// Cmd/Ctrl+R is Run here, never the browser's reload, wherever the focus is and whatever is showing: an app that
// loses its buffers to a reflex is worse than one that asks for the menu to reload
document.addEventListener("keydown", (e) => { if ((e.metaKey || e.ctrlKey) && !e.shiftKey && !e.altKey && e.key.toLowerCase() === "r") e.preventDefault(); }, true);
document.addEventListener("keydown", (e) => {
  if (e.isComposing || e.keyCode === 229) return;
  if (e.defaultPrevented && !((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === "r")) return;
  const hit = keys.match(e);
  if (!hit) return;
  // the Info card is up (the site's pages): its cards have their own keys, but Stop stops everything wherever the focus
  // is, as it does here. A card played from its Run button kept playing: only its code took the key (Sam, 12 Dec)
  if (infoOpen() && !hit.ids.includes("Stop")) return;
  if (keys.hostKeeps(hit.chord)) return;   // a plugin's host keeps it (its Cmd-S saves the project)
  const began = origin(e);   // inside the editor's shadow root, not its mount (shadow.js)
  const target = began instanceof Element ? began : null;
  const kind = entryKind(target);
  const inSearch = !!target?.closest(".cm-search");
  if (kind && takesKey(kind, hit.chord, inSearch)) return;
  if (hit.ids.length > 1) {
    e.preventDefault();
    if (!e.repeat) toast(trn("%2 is already assigned to %1 command", "%2 is already assigned to %1 commands", hit.ids.length, keys.format(hit.chord)));
    return;
  }
  const [id] = hit.ids;
  const editing = DEF.get(id).group === "Code";
  if (editing && !target?.closest(".cm-content") && !(inSearch && id.startsWith("Find"))) return;
  if (PLATFORM_KEYS[id] && keys.resolve(PLATFORM_KEYS[id]) === hit.chord) return;
  if (UNAVAILABLE[id]) return;   // not the web's: the key stays the browser's
  e.preventDefault();
  e.stopPropagation();
  if (e.repeat && !editing && !REPEATS.has(id)) return;
  if (editing) editor.command(id, { inSearch });
  else COMMANDS[id]?.();
}, true);

const shortcutEditor = createShortcutEditor({ keys, unavailable: UNAVAILABLE, standalone, toast, save: (name, blob) => saveNamed(name, blob) });

// native's tooltips name each action's key, in the keymap in force
function paintKeyTitles() {
  for (const [id, text, command] of [
    ["btn-run", tr("Run the code in the current buffer"), "Run"], ["btn-stop", tr("Stop all running code"), "Stop"],
    ["btn-load", tr("Load code or a set from a file"), "Load"],
    ["btn-size-down", tr("Decrease Text Size"), "TextZoomOut"], ["btn-size-up", tr("Increase Text Size"), "TextZoomIn"],
    ["btn-scope", tr("Toggle visibility of audio oscilloscope"), "Scope"], ["btn-info", tr("Sonic Pi's version, the people behind it and its license"), "Info"],
    ["btn-help", tr("Toggle the visibility of the help pane"), "Help"], ["status-help", tr("Toggle the visibility of the help pane"), "Help"], ["btn-prefs", tr("Toggle the visibility of the preferences pane"), "Prefs"], ["btn-zen", tr("Toggle fullscreen mode"), "FullScreen"],
    ["lk-tap", tr("Click repeatedly to the beat to set the BPM manually. Accuracy increases with every additional click."), "TapTempo"],
  ]) $(id).title = keys.title(text, command);
  if (!recording && !recordingUnavailable()) paintRecordTitle();
  paintGripTitles();
  tabs.retitle();
  editor.titleKeys((text, command) => keys.title(text, command));
}
paintKeyTitles();
keys.onChange(() => { paintKeyTitles(); buildPrefs(); });

// Preferences, Shortcuts: the keymap, and the editor for the rest
function shortcutPrefs(pane) {
  const row = el("div", "pref-row");
  row.title = tr("Choose your shortcut mode");
  row.append(el("span", "", tr("Keymap")), segmented(MODES, keys.mode, (m) => keys.setMode(m)));
  pane.appendChild(row);
  const edit = el("button", "sp-mini-btn", tr("Edit shortcuts…"));
  edit.type = "button";
  edit.title = tr("Create your own custom shortcuts");
  edit.addEventListener("click", () => shortcutEditor.open());
  const row2 = el("div", "pref-row");
  row2.append(el("span", "", ""), edit);
  pane.appendChild(row2);
}

// Everything is up: the editor gets the keys, unless this is a showcase, which takes no keys: focus in a frame as it
// loads scrolls the page around the frame to it (iOS Safari), and takes the keys from that page. Showing, it is woken
// (its runtime and completion on their way); a page of the site wakes the runtime once a card is reached for, so a
// Play is not kept waiting on it
if (!showcase) editor.focus();
if (!infoOpen()) wakeEditor();
// In a plugin the engine is the plugin's, and may be playing already (what an editor closed earlier ran plays on): the
// session starts with the page, so its Stop reaches what plays, and the first Run waits for nothing
if (inPlugin) ensureSession().catch(() => {});
else for (const type of ["pointerover", "pointerdown", "focusin"]) infoCard.addEventListener(type, (e) => { if (e.target.closest?.(".qs-card, .home-synth")) startRuntime().catch(() => {}); }, { passive: true });
window.sonicPi = { editor, workspace, keyboard: codeKeyboard, api, theme, get session() { return session; }, get runtimeVersion() { return versions.runtime; }, docs: () => docs, quickstart: () => quickstart, scope, logs, oscLogs, processTree: () => insight.tree.snapshot(), pianoRoll: () => insight.roll.snapshot(), flight, keys, shortcuts: shortcutEditor, get engine() { return engineRef; },
  // whether a message is showing in the status bar in place of the engine's state (toast): it goes after a set time,
  // which changes the page, so a check that watches the page for changes waits for it to go first
  get statusMessageShowing() { return messageTimer != null; },
  // how many runs the runtime last said are live (showJobs): Record runs the code only when there are none, and a
  // check of that waits for a run to be live first
  get liveJobs() { return liveJobs; },
  // how many line flashes wait for their moment (flashLine): a stopped run's go on lighting lines until they have
  // all come, so a check of what a new run lights waits for none to be waiting first
  get flashesWaiting() { return flashes.size; },
  // a row in the cue pane, as a program's cue adds one: the browser checks fill the pane with it (logScrollChecks)
  addCue: (path, data) => addCue(path, data),
  // whether the log and the cues each follow their newest line (line-window.js): a pane the player scrolled back holds
  // where it was left, which a check reads here rather than waiting to see whether it moves. And how many lines each
  // remembers, of which WINDOW are in the page: a check of the older lines coming in waits for there to be some
  panes() {
    const of = (box) => { const p = panes.get(box); return { following: p?.following ?? null, rows: p?.rows.length ?? 0, window: WINDOW }; };
    return { log: of(logBox), cues: of(cueBox) };
  } };

// ── A showcase (showcase.js): the piece runs at once, and the page framing it says what the panel shows ──
if (showcase) {
  const show = (name) => { const [pane, view] = SHOWCASE_VIEWS[name] ?? SHOWCASE_VIEWS.processes; setPanel(pane); if (view) insight.show(view); };
  window.spShowcase = { show, keep: showcase.keep };
  showcase.kept((key, text) => { if (key === theme.KEPT_KEYS[0]) theme.take(text); });   // the framing page's colours, when they change
  document.body.classList.add("showcased");   // a picture: no status bar (style.css). Not "showcase", the frame's own name on the page round it (site.css .showcase): its rules matched this body too, a second edge inside the frame
  fillShown(window);
  document.body.classList.toggle("flat", showcase.flat);   // drawn in one layer (showcase.js drawFlat)
  if (showcase.plugin) dressAsPlugin(document);   // a picture of the plugin: its bar
  show(showcase.view);
  run();
  // shown from the line asked for, once the editor has its size (it is laid out a frame or two after the page)
  if (showcase.line > 1) { const from = () => editor.showFrom(showcase.line); requestAnimationFrame(() => requestAnimationFrame(from)); setTimeout(from, 600); }
}
