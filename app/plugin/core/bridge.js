// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Runs before the page and defines window.__sonicPiPlugin, the page's
// connection to its plugin instance. post() sends a request (run, stop) over
// the web view's message channel. pump() (below) fetches the instance's
// messages from the plugin and passes them to the callbacks registered with
// listen(). web/sonic_pi.js checks for window.__sonicPiPlugin to know it is
// in a plugin.
(() => {
  if (window.top !== window) return;
  const listeners = new Set();
  const backlog = [];   // what arrived before anyone listened: a log line from before the page asked
  const pathsAsked = new Map();   // droppedPaths requests waiting for the plugin's answer, by id
  let lastPathsAsk = 0;
  const hand = (fn, kind, b) => {
    try { fn(kind, b); } catch (e) { console.error("plugin message", kind, e); }
  };
  window.__sonicPiPlugin = {
    /** The plugin's version from Cargo.toml (lib.rs sets it). DAWs show the same number. */
    version: window.__sonicPiPluginVersion,
    /** The plugin's format as the page names it, "VST" or "AU" (lib.rs sets it from the shell's). */
    format: window.__sonicPiPluginFormat,
    /** The name of the host's MIDI port, in and out (lib.rs sets it from instance.cpp's). */
    midiPort: window.__sonicPiPluginMidiPort,
    /** The address the last window's page was at, or null (lib.rs sets it; the page's place.js). */
    place: window.__sonicPiPluginPlace ?? null,
    /** Whether the plugin takes the page full screen itself, asked by post({t: "fullScreen"}) (lib.rs; mac.mm, win.cpp). */
    ownFullScreen: window.__sonicPiPluginFullScreen === true,
    /** One verb for the instance: {t: "run", code, group} and the rest (sonic_pi.js PluginSession). */
    post(message) { window.ipc.postMessage(JSON.stringify(message)); },
    /**
     * The paths of files just dropped on the page, which a web page is never told (editor.js asks, to put in a sample
     * by its path as native does). The plugin sees the drop before the page does and matches these files' names to
     * its paths (lib.rs droppedPaths). Resolves to one path per file, "" for a file the plugin has no path for, and
     * to all "" if the plugin doesn't answer within 2 s.
     *
     * On Windows the plugin sees no drop (lib.rs attach says why), so the page hands it the dropped File objects
     * first, over WebView2's own channel: native code is given them as they are, paths and all (lockdown's
     * dropped.rs), and the request that follows is answered from them. The page itself still learns no path but
     * those of files a person gave it.
     */
    droppedPaths(files) {
      const id = ++lastPathsAsk;
      const webview2 = window.chrome?.webview;
      if (typeof webview2?.postMessageWithAdditionalObjects === "function") {
        try { webview2.postMessageWithAdditionalObjects('{"t":"droppedFiles"}', files); } catch { /* not files WebView2 takes: no paths */ }
      }
      return new Promise((resolve) => {
        pathsAsked.set(id, resolve);
        window.__sonicPiPlugin.post({ t: "droppedPaths", id, names: files.map((f) => f.name) });
        setTimeout(() => { if (pathsAsked.delete(id)) resolve(files.map(() => "")); }, 2000);
      });
    },
    /**
     * The paths of the files being dragged over the page now, a folder's ending in a slash, or null when none are:
     * the plugin sees a drag enter and leave before the page does (lib.rs), and says so here, so the editor can show
     * what the files will put in while they are still in the air (drop-preview.js).
     */
    dragging: null,
    /** From the plugin: files have been dragged onto the page, or (null) have left it or been dropped. */
    dragIs(paths) { this.dragging = Array.isArray(paths) ? paths.filter((p) => typeof p === "string") : null; },
    /** From the plugin: the answer to droppedPaths request `id`. */
    droppedPathsFound(id, paths) {
      const resolve = pathsAsked.get(id);
      if (!resolve) return;
      pathsAsked.delete(id);
      resolve(Array.isArray(paths) ? paths.map((p) => (typeof p === "string" ? p : "")) : []);
    },
    /**
     * Saves `blob` as a file, suggesting `name` for it: the plugin asks where with the system's Save dialog and writes
     * it there (lockdown's files.rs). Resolves to {saved: true, name}, with the name of the file it was saved as,
     * {saved: false} when the dialog was cancelled, or {saved: false, error} when it couldn't be saved. The page's
     * file-dialogs.js saves every file this way in the plugin. The bytes go as an ArrayBuffer, with their count: WebKit
     * gives the plugin no bytes at all for a Blob, and the plugin saves a file only when every byte has arrived.
     */
    async save(name, blob) {
      const bytes = await blob.arrayBuffer();
      const r = await fetch(`/__plugin/save?name=${encodeURIComponent(name)}&size=${bytes.byteLength}`, { method: "POST", body: bytes });
      return r.ok ? await r.json() : { saved: false, error: `the plugin answered ${r.status}` };
    },
    /**
     * Asks for a file to open: the plugin shows the system's Open dialog and reads the file picked (lockdown's
     * files.rs). `kinds` are the extensions of the files that can be picked (["txt", "rb"]); with none, any file can
     * be. Resolves to the File, or to null when the dialog was cancelled. Rejects with an Error saying why when the
     * file couldn't be read. The page's file-dialogs.js opens every file this way in the plugin.
     */
    async open(kinds = []) {
      const r = await fetch(`/__plugin/open?kinds=${encodeURIComponent(kinds.join(","))}`, { method: "POST" });
      if (r.status === 204) return null;
      const name = r.headers.get("X-File-Name");
      if (r.ok && name !== null) return new File([await r.arrayBuffer()], decodeURIComponent(name));
      const said = await r.json().catch(() => null);
      throw new Error(said?.error ?? `the plugin answered ${r.status}`);
    },
    /**
     * fn(kind, bytes) for each thing the instance says; what came before anyone listened is replayed to the first,
     * once this has returned, so fn may stop listening with what this returns.
     */
    listen(fn) {
      listeners.add(fn);
      const missed = backlog.splice(0);
      if (missed.length) queueMicrotask(() => { for (const [kind, b] of missed) hand(fn, kind, b); });
      return () => listeners.delete(fn);
    },
    /** Passes each [kind, Uint8Array] in `batch` to the listeners (pump calls it). */
    receive(batch) {
      for (const [kind, b] of batch) {
        if (!listeners.size) backlog.push([kind, b]);
        for (const fn of [...listeners]) hand(fn, kind, b);
      }
    },
  };
  // Fetches the instance's messages from the plugin. GET /__plugin/messages returns every message queued since the
  // last request (lib.rs pending_frames) as frames of [kind u32][length u32][bytes], little-endian. After a response
  // with messages, pump() sends the next request immediately; after an empty response it waits POLL_MS. The plugin
  // does not send these messages with evaluateJavaScript: WebKit treats each such call as a user gesture and
  // re-times every pending DOM timer, which slows a busy page further with each batch.
  const POLL_MS = 16;
  const framesIn = (buffer) => {
    const view = new DataView(buffer), batch = [];
    for (let at = 0; at + 8 <= view.byteLength;) {
      const kind = view.getUint32(at, true), length = view.getUint32(at + 4, true);
      if (at + 8 + length > view.byteLength) break;   // truncated frame: discard it and the rest of the body
      batch.push([kind, new Uint8Array(buffer, at + 8, length)]);
      at += 8 + length;
    }
    return batch;
  };
  const pump = async () => {
    let wait = POLL_MS;
    try {
      const response = await fetch("/__plugin/messages", { cache: "no-store" });
      const batch = response.ok ? framesIn(await response.arrayBuffer()) : [];
      if (batch.length) {
        wait = 0;
        window.__sonicPiPlugin.receive(batch);
      }
    } catch { wait = 250; }   // the request failed: try again in a quarter of a second
    setTimeout(pump, wait);
  };
  pump();
  // The page's storage is the instance's, kept in the host's project with the plugin's state (plugin.cpp), not the
  // host's WebKit storage, which every Sonic Pi in the host would share: its buffers, its sets, its preferences. Seeded
  // as the editor opens (lib.rs, __sonicPiPluginSeed), each write sent to the plugin. A reload keeps what was written
  // since (this window's sessionStorage, its own); a state the host gives the plugin with the editor open comes in by
  // replaceStore, and the page starts again on it.
  const KEPT = "sp-plugin-store";
  const seeded = (() => {
    try { const kept = sessionStorage.getItem(KEPT); if (kept) return JSON.parse(kept); } catch { /* none kept */ }
    return window.__sonicPiPluginSeed ?? {};
  })();
  const items = new Map(Object.entries(seeded));
  const keep = () => { try { sessionStorage.setItem(KEPT, JSON.stringify(Object.fromEntries(items))); } catch { /* the plugin has it */ } };
  const said = (message) => { try { window.__sonicPiPlugin.post(message); } catch { /* no plugin to tell */ } };
  const storage = {
    get length() { return items.size; },
    key: (i) => [...items.keys()][i] ?? null,
    getItem: (k) => items.get(String(k)) ?? null,
    setItem(k, v) {
      k = String(k); v = String(v);
      if (items.get(k) === v) return;
      items.set(k, v);
      keep();
      said({ t: "store", key: k, value: v });
    },
    removeItem(k) {
      if (!items.delete(String(k))) return;
      keep();
      said({ t: "store", key: String(k), value: null });
    },
    clear() {
      if (!items.size) return;
      items.clear();
      keep();
      said({ t: "store", clear: true });
    },
  };
  Object.defineProperty(window, "localStorage", { value: storage, configurable: true });
  window.__sonicPiPlugin.replaceStore = (entries) => {
    try { sessionStorage.setItem(KEPT, JSON.stringify(entries)); } catch { /* the seed is the old one */ }
    location.reload();
  };

  // what the page reports as an error, in the plugin's log too: there is no console to read in a host
  const consoleError = console.error.bind(console);
  console.error = (...args) => {
    consoleError(...args);
    try { window.__sonicPiPlugin.post({ t: "page-error", text: args.map((a) => a?.stack ?? String(a)).join(" ") }); } catch {}
  };
  // what the page was refused because it is not in the bundle: the plugin loads nothing from the network
  document.addEventListener("securitypolicyviolation", (e) => {
    try { window.__sonicPiPlugin.post({ t: "page-error", text: `refused, not in the bundle: ${e.blockedURI} (${e.violatedDirective})` }); } catch {}
  });
  window.addEventListener("error", (e) => window.__sonicPiPlugin.post({ t: "page-error", text: `${e.message} (${e.filename}:${e.lineno})` }));
  window.addEventListener("unhandledrejection", (e) => window.__sonicPiPlugin.post({ t: "page-error", text: String(e.reason?.stack ?? e.reason) }));
})();
