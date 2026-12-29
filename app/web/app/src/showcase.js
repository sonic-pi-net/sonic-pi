// SPDX-License-Identifier: AGPL-3.0-or-later
// A showcase: the app in a frame on another page, playing a piece to be looked at (the plugin page's opening,
// site.js mountShowcase). The page that frames it asks by putting a `showcase` on the frame's element before the
// frame loads:
//
//   iframe.showcase = { code, view, audio, storage };   iframe.src = "code.html";
//
//   code     the piece: the editor opens holding it (it is the workspace's starter), and it is run at once
//   line     the code's first line on show (1, its top, unless said): a piece is shown from where there is most to see
//   view     what the panel shows, a name of VIEWS; the framed page offers window.spShowcase.show(name) for a change
//   audio    an AudioContext the framing page made and started in a press: the piece is heard on it. With none (or
//            one that is closed) the piece is silent
//   storage  what the app finds kept, as { key: text } (a preference: how small the log's text is)
//   follows  keys the framing page may keep under later though it has nothing under them now (its colour scheme,
//            not yet chosen): see keep, below
//   plugin   "VST" or "AU": the app is shown as that plugin is, its bar the plugin's (its name, its few tabs). A
//            picture of the plugin on the page that sells it; the app is still the web's
//
// What the framing page keeps afterwards under a key it handed over (its colour scheme, changed while the showcase
// plays) it tells the showcase: the framed page offers window.spShowcase.keep(key, text).
//
// A showcase has no status bar (main.js, style.css): the line of a running app, its state and its version, is not
// part of the picture.
//
// As a showcase the app keeps nothing (its storage is this page's own and goes with it), takes nothing a person does
// to it (it is looked at; the framing page owns every control), and needs no gesture to start.
//
// A browser won't start an audio context without a gesture. So a silent showcase has no engine and no audio context:
// only the runtime runs, against silentEngine below, which keeps time from the page's clock and drops every sound.
// The code flashes, the processes, the timeline, the log and the cues all come from the runtime, so they move as
// they do with sound. The scope is flat. At Sound on the framing page loads the frame again with an audio context it
// started in the press, and the app boots its real engine on that.
// (Until 9 Dec 2026 the silent piece ran the real engine on an OfflineAudioContext paced by page timers. In Safari
// that stalled, let the engine's time fall behind the runtime's, and kept memory WebKit never gave back.)
//
// This module is the first thing main.js imports, so the storage and the audio context are in place before any other
// module of the app looks for them.

/** What the panel shows for a view's name: the pane, and for the processes pane which of its views. */
export const VIEWS = { processes: ["insight", "processes"], timeline: ["insight", "timeline"], roll: ["insight", "roll"], metrics: ["debug"], logs: ["logs"] };

/** What the framing page asked for, or null: the app opened as itself, or in a frame that asks for no showcase. */
export function request(win) {
  try {
    const asked = win.frameElement?.showcase;
    return asked && typeof asked.code === "string" ? asked : null;
  } catch { return null; }   // a frame of another origin's page: its element is not ours to read
}

/** A storage like the browser's (text by key) that is kept nowhere. */
export function memoryStorage(seed = {}) {
  const items = new Map(Object.entries(seed).map(([k, v]) => [k, String(v)]));
  return {
    get length() { return items.size; },
    key: (i) => [...items.keys()][i] ?? null,
    getItem: (k) => items.get(String(k)) ?? null,
    setItem: (k, v) => void items.set(String(k), String(v)),
    removeItem: (k) => void items.delete(String(k)),
    clear: () => items.clear(),
  };
}

const NTP_UNIX = 2208988800;   // seconds from 1900 (NTP's zero, the engine clock's) to 1970
/**
 * What a silent showcase's runtime has in place of the engine. It answers the calls a session and its bridge make
 * (web/sonic_pi.js LiveSession, Bridge): the clock reads the page's clock in NTP seconds, as the engine's does; a
 * synthdef or a sample "loads" at once; whatever is sent is dropped. It reports no nodes (reportsNodes: false), so
 * the runtime ends each sound when its envelope says (live-core.js engineReportsNodes).
 * @param {{ now?: () => number }} [deps] now: milliseconds since 1970
 */
export function silentEngine({ now = () => performance.timeOrigin + performance.now() } = {}) {
  const done = () => Promise.resolve();
  return {
    reportsNodes: false,
    audioContext: null,
    clock: { now: () => now() / 1000 + NTP_UNIX, setBpm() {} },
    send() {}, sendOSC() {},
    sync: done, purge: done, request: done, loadSample: done, allocSample: done,
    loadSynthDef: (name) => Promise.resolve({ name }),
    getMetrics: () => ({}),
  };
}

/**
 * What a silent showcase's scope shows: a recording of the piece as the app plays it, one time round, read where the
 * piece has got to. Nothing sounds: the recording is decoded and looked at. It is read as an engine's scope is
 * (getDeviceScope), and gives nothing until it has come and the piece has begun (begin, given how long ago it did).
 */
export function heardScope(url, { now = () => performance.now() } = {}) {
  let sound = null, began = null;
  fetch(url).then((r) => (r.ok ? r.arrayBuffer() : Promise.reject(new Error(String(r.status))))).then((b) => new OfflineAudioContext(2, 1, 48000).decodeAudioData(b))
    .then((b) => { sound = [b.getChannelData(0), b.getChannelData(b.numberOfChannels > 1 ? 1 : 0)]; }).catch((e) => console.warn("showcase: no scope", e));
  return {
    audioContext: null,
    begin(at = now()) { began ??= at; },
    getDeviceScope(_, frames) {
      if (!sound || began === null || now() < began) return null;
      const [l, r] = sound, n = l.length, played = Math.floor((now() - began) * 48), end = played % n, interleaved = new Float32Array(frames * 2);
      for (let i = 0; i < frames; i++) { const k = (end - frames + i + n) % n; interleaved[2 * i] = l[k]; interleaved[2 * i + 1] = r[k]; }
      return { channels: 2, frames, interleaved, writePosition: played };
    },
  };
}

const HANDS = ["pointerdown", "pointerup", "pointermove", "pointerover", "mousedown", "mouseup", "mousemove", "mouseover", "click", "dblclick", "contextmenu", "wheel", "keydown", "keyup", "keypress", "beforeinput", "paste", "cut", "drop", "dragstart"];
/** Whatever a person does to `target` is stopped before the app hears it. What a script does (the app pressing its own Run) is not. */
export function quietInput(target) {
  for (const type of HANDS) target.addEventListener(type, (e) => { if (!e.isTrusted) return; e.stopImmediatePropagation(); if (e.cancelable) e.preventDefault(); }, { capture: true, passive: false });
}

/**
 * The showcase drawn flat: on a touch screen, in one layer. The app fades what it lights in layers of their own, which
 * costs less work a frame, and a copy of the pixels under each. Pinched bigger, a page has every layer drawn again at
 * every size on the way, whole until it is very big, and the app's 35 took two gigabytes in an iPhone's Safari, which
 * ended the page (17 December 2026). Flat, what fades is drawn with the code it is on: an opacity is animated as --flat-opacity,
 * a property of ours, as a browser gives anything whose opacity it animates a layer (style.css body.flat).
 */
export function drawFlat(win) {
  const animate = win.Element.prototype.animate;
  win.Element.prototype.animate = function (keyframes, timing) {
    const flat = Array.isArray(keyframes) ? keyframes.map(({ opacity, ...rest }) => (opacity === undefined ? rest : { ...rest, "--flat-opacity": opacity })) : keyframes;
    return animate.call(this, flat, timing);
  };
}

/** The app as tall as the framing page shows of the frame, where that is not all of it (--app on the frame, site.css), now
 *  and as the frame changes (a phone turned on its side). */
export function fillShown(win) {
  const frame = win.frameElement, fill = () => win.document.body.style.setProperty("--shown", win.parent.getComputedStyle(frame).getPropertyValue("--app"));
  fill();
  win.addEventListener("resize", fill);
}

/** The page made a showcase, if it was asked for one: null otherwise, and nothing touched. */
export function begin(win) {
  const asked = request(win);
  if (!asked) return null;
  Object.defineProperty(win, "localStorage", { configurable: true, value: memoryStorage(asked.storage) });
  const loud = asked.audio && asked.audio.state !== "closed" ? asked.audio : null;   // the framing page's, started in its press (the app resumes it again as it boots)
  if (loud) win.spAudioContext = loud;
  quietInput(win);
  const flat = !!win.matchMedia?.("(pointer: coarse)").matches;
  if (flat) drawFlat(win);
  // what the framing page keeps afterwards under a key it handed over: it says so (keep), and whoever follows is told
  const followers = new Set();
  const handed = new Set([...Object.keys(asked.storage ?? {}), ...(Array.isArray(asked.follows) ? asked.follows : [])]);
  const keep = (key, text) => {
    if (!handed.has(key) || text == null) return;
    win.localStorage.setItem(key, text);
    for (const fn of followers) fn(key, text);
  };
  return { code: asked.code, view: asked.view in VIEWS ? asked.view : "processes", heard: loud ? "" : String(asked.heard || ""), loud: !!loud, flat, line: Number.isInteger(asked.line) && asked.line > 1 ? asked.line : 1, plugin: FORMATS.includes(asked.plugin) ? asked.plugin : "",
    keep, kept: (fn) => void followers.add(fn) };
}

const FORMATS = ["VST", "AU"];
// The plugin's bar: the tabs its build has (scripts/build-site.mjs: the pages marked plugin, the tutorial, the editor).
const PLUGIN_TABS = ["examples", "tutorial", "code"];
/** The page's bar as the plugin has it: its name and its tabs. It has no Learn page, and the tutorial in its place. */
export function dressAsPlugin(document) {
  const learn = document.querySelector('.ic-tabs .ic-tab[data-tab="learn"]');
  if (learn) { learn.dataset.tab = "tutorial"; learn.textContent = "Tutorial"; }
  for (const tab of document.querySelectorAll(".ic-tabs .ic-tab")) if (!PLUGIN_TABS.includes(tab.dataset.tab)) tab.remove();
  const brand = document.querySelector("#site-nav .sn-brand");
  if (brand) brand.textContent = "Sonic Pi";
  document.querySelector("#site-nav")?.setAttribute("aria-label", "Sonic Pi");
}

/** This page's showcase, or null. */
export const showcase = typeof window === "undefined" ? null : begin(window);
