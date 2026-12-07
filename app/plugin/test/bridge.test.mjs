// SPDX-License-Identifier: AGPL-3.0-or-later
// How the page asks its plugin for the paths of files dropped on it (core/bridge.js droppedPaths). On macOS the
// plugin has seen the drop already, so the page only asks by name. On Windows the plugin sees no drop: the page hands
// WebView2 the dropped File objects themselves, which is the one way native code learns their paths, and then asks.
//
//   node --test app/plugin/test/bridge.test.mjs
import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import vm from "node:vm";

const BRIDGE = readFileSync(new URL("../core/bridge.js", import.meta.url), "utf8");

/** bridge.js run in a page of its own: `webview` is what WebView2 gives a page as window.chrome.webview (none on
 *  macOS). Returns the bridge, and everything the page sent the plugin, in the order it was sent. */
function page(webview) {
  const sent = [];
  const window = {
    ipc: { postMessage: (text) => sent.push(["message", JSON.parse(text)]) },
    addEventListener() {},
  };
  window.top = window;
  if (webview) window.chrome = { webview: webview(sent) };
  const context = {
    window,
    document: { addEventListener() {} },
    sessionStorage: { getItem: () => null, setItem() {} },
    location: { reload() {} },
    console: { error() {} },
    setTimeout: () => 0,   // the 2 s the bridge waits for an answer: never, here
    atob, queueMicrotask,
  };
  vm.runInNewContext(BRIDGE, context);
  return { bridge: window.__sonicPiPlugin, sent };
}

// WebView2's own channel: a message with objects beside it, which native code is given as they are
const webview2 = (sent) => ({ postMessageWithAdditionalObjects: (message, objects) => sent.push(["objects", message, [...objects]]) });
const files = [{ name: "kick.wav" }, { name: "drums" }];

test("on Windows, the dropped files are handed to the plugin, then their paths are asked for by name", async () => {
  const { bridge, sent } = page(webview2);
  const asked = bridge.droppedPaths(files);
  assert.deepEqual(sent, [
    ["objects", '{"t":"droppedFiles"}', files],
    ["message", { t: "droppedPaths", id: 1, names: ["kick.wav", "drums"] }],
  ]);
  bridge.droppedPathsFound(1, ["C:\\samples\\kick.wav", "C:\\samples\\drums/"]);
  assert.deepEqual(await asked, ["C:\\samples\\kick.wav", "C:\\samples\\drums/"]);
});

test("on macOS, where the plugin saw the drop itself, the paths are only asked for", () => {
  const { bridge, sent } = page(null);
  bridge.droppedPaths(files);
  assert.deepEqual(sent, [["message", { t: "droppedPaths", id: 1, names: ["kick.wav", "drums"] }]]);
});

test("a WebView2 too old to hand files over is asked as macOS is", () => {
  const { bridge, sent } = page(() => ({ postMessage() {} }));
  bridge.droppedPaths(files);
  assert.deepEqual(sent, [["message", { t: "droppedPaths", id: 1, names: ["kick.wav", "drums"] }]]);
});

test("files WebView2 will not take are still asked for, and get whatever answer the plugin has", async () => {
  const { bridge, sent } = page(() => ({ postMessageWithAdditionalObjects() { throw new TypeError("not a File"); } }));
  const asked = bridge.droppedPaths(files);
  assert.deepEqual(sent, [["message", { t: "droppedPaths", id: 1, names: ["kick.wav", "drums"] }]]);
  bridge.droppedPathsFound(1, ["", ""]);
  assert.deepEqual(await asked, ["", ""]);
});

// pump() in bridge.js fetches the instance's messages from the plugin (lib.rs pending_frames) as frames of
// [kind u32][length u32][bytes], little-endian, and passes each one to the functions registered with listen().
function encodeFrames(messages) {
  const size = messages.reduce((n, [, bytes]) => n + 8 + bytes.length, 0);
  const body = new Uint8Array(size);
  const view = new DataView(body.buffer);
  let at = 0;
  for (const [kind, bytes] of messages) {
    view.setUint32(at, kind, true);
    view.setUint32(at + 4, bytes.length, true);
    body.set(bytes, at + 8);
    at += 8 + bytes.length;
  }
  return body.buffer;
}

/** Runs bridge.js in a stub page. fetch() records each URL in `fetched` and returns `bodies` one per request, then
 *  empty bodies. setTimeout only records its timers and tick() runs the oldest one, so each test controls when
 *  pump() sends its next request. */
function pumping(bodies) {
  const fetched = [], timers = [];
  const window = { ipc: { postMessage() {} }, addEventListener() {} };
  window.top = window;
  const context = {
    window,
    document: { addEventListener() {} },
    sessionStorage: { getItem: () => null, setItem() {} },
    location: { reload() {} },
    console: { error() {} },
    setTimeout: (fn, ms) => timers.push({ fn, ms }),
    fetch: async (url) => { fetched.push(url); return { ok: true, arrayBuffer: async () => bodies.shift() ?? new ArrayBuffer(0) }; },
    atob, queueMicrotask,
  };
  vm.runInNewContext(BRIDGE, context);
  const settle = () => new Promise((resolve) => setImmediate(resolve));
  return { bridge: window.__sonicPiPlugin, fetched, timers, settle, tick: async () => { timers.shift().fn(); await settle(); } };
}

test("pump() fetches /__plugin/messages and passes each frame to the listen() callbacks in order", async () => {
  const page = pumping([encodeFrames([[2, Uint8Array.of(104, 105)], [3, Uint8Array.of(1)]]), encodeFrames([[5, Uint8Array.of()]])]);
  const received = [];
  page.bridge.listen((kind, bytes) => received.push([kind, [...bytes]]));
  await page.settle();
  assert.deepEqual(page.fetched, ["/__plugin/messages"]);
  assert.deepEqual(received, [[2, [104, 105]], [3, [1]]]);
  await page.tick();
  assert.deepEqual(received, [[2, [104, 105]], [3, [1]], [5, []]]);
});

test("pump() sets a 0 ms timer after a response with messages and a 16 ms timer after an empty response", async () => {
  const page = pumping([encodeFrames([[2, Uint8Array.of(1)]])]);
  await page.settle();
  assert.equal(page.timers[0].ms, 0, "after a response with messages");
  await page.tick();
  assert.equal(page.timers[0].ms, 16, "after an empty response");
});

test("a frame whose length runs past the end of the response is discarded, with the frames after it", async () => {
  const body = new Uint8Array(encodeFrames([[2, Uint8Array.of(7)], [3, Uint8Array.of(1, 2, 3)]]));
  new DataView(body.buffer).setUint32(9 + 4, 1000, true);   // the second frame's length field
  const page = pumping([body.buffer]);
  const received = [];
  page.bridge.listen((kind, bytes) => received.push([kind, [...bytes]]));
  await page.settle();
  assert.deepEqual(received, [[2, [7]]]);
});

// save() in bridge.js hands the plugin a file the page saves (lockdown's files.rs): the bytes in a POST to
// /__plugin/save, as an ArrayBuffer (WebKit gives the plugin none for a Blob), with the file's name and size.

/** bridge.js's save() of `blob` as `name`, with the plugin answering `status` and `answer`: the request it sent, and
 *  what it resolved to. */
async function saving(blob, name, status = 200, answer = { saved: true, name: "picked.txt" }) {
  const sent = [];
  const window = { ipc: { postMessage() {} }, addEventListener() {} };
  window.top = window;
  const context = {
    window,
    document: { addEventListener() {} },
    sessionStorage: { getItem: () => null, setItem() {} },
    location: { reload() {} },
    console: { error() {} },
    setTimeout: () => 0,
    fetch: async (url, init) => {
      if (url.startsWith("/__plugin/save")) sent.push({ url, ...init });
      return url.startsWith("/__plugin/save") ? { ok: status === 200, status, json: async () => answer } : { ok: false };
    },
    atob, queueMicrotask,
  };
  vm.runInNewContext(BRIDGE, context);
  const said = await window.__sonicPiPlugin.save(name, blob);
  return { sent, said };
}

test("save() sends the file's bytes as an ArrayBuffer to /__plugin/save, with its name and size, and resolves to the plugin's answer", async () => {
  const name = "live loop ♪ & 100% #1?.txt", text = "play 60 ♪";
  const { sent, said } = await saving(new Blob([text]), name);
  assert.equal(sent.length, 1);
  const [{ url, method, body }] = sent;
  assert.equal(url, `/__plugin/save?name=${encodeURIComponent(name)}&size=11`);
  assert.equal(method, "POST");
  assert.equal(Object.prototype.toString.call(body), "[object ArrayBuffer]", "an ArrayBuffer, not a Blob");
  assert.deepEqual([...new Uint8Array(body)], [...new TextEncoder().encode(text)]);
  assert.deepEqual(said, { saved: true, name: "picked.txt" });
});

test("save() passes on the plugin's answer when the file wasn't saved", async () => {
  assert.deepEqual((await saving(new Blob(["x"]), "a.txt", 200, { saved: false })).said, { saved: false });
  assert.deepEqual((await saving(new Blob(["x"]), "a.txt", 200, { saved: false, error: "Permission denied (os error 13)" })).said, { saved: false, error: "Permission denied (os error 13)" });
});

test("an answer that isn't the plugin's is a file not saved", async () => {
  // an object of the page's, made in bridge.js: compared as JSON
  assert.deepEqual(JSON.parse(JSON.stringify((await saving(new Blob(["x"]), "a.txt", 404)).said)), { saved: false, error: "the plugin answered 404" });
});

// open() in bridge.js asks the plugin for a file to open (lockdown's files.rs): a POST to /__plugin/open with the kinds
// of file the page takes. The answer is the file's bytes with its name in a header, a 204 for a dialog cancelled, or
// why the file couldn't be read.

/** bridge.js's open() of `kinds`, with the plugin answering `answer` ({status, name, bytes, json}): the requests it
 *  sent, and what it resolved to or why it rejected. */
async function opening(kinds, answer) {
  const sent = [];
  const window = { ipc: { postMessage() {} }, addEventListener() {} };
  window.top = window;
  const context = {
    window,
    document: { addEventListener() {} },
    sessionStorage: { getItem: () => null, setItem() {} },
    location: { reload() {} },
    console: { error() {} },
    setTimeout: () => 0,
    fetch: async (url, init) => {
      if (!url.startsWith("/__plugin/open")) return { ok: false };
      sent.push({ url, ...init });
      return {
        ok: answer.status >= 200 && answer.status < 300,
        status: answer.status,
        headers: { get: (header) => (header === "X-File-Name" && answer.name !== undefined ? answer.name : null) },
        arrayBuffer: async () => answer.bytes.buffer,
        json: async () => { if (answer.json === undefined) throw new SyntaxError("not JSON"); return answer.json; },
      };
    },
    atob, queueMicrotask, File, decodeURIComponent, encodeURIComponent,
  };
  vm.runInNewContext(BRIDGE, context);
  try {
    return { sent, file: await (kinds === undefined ? window.__sonicPiPlugin.open() : window.__sonicPiPlugin.open(kinds)) };
  } catch (e) {
    return { sent, error: e.message };
  }
}

test("open() asks /__plugin/open for a file of the kinds given, and resolves to the file the plugin read, by its name", async () => {
  const name = "my set ♪ & 100% #1?.sonicpi", text = "play 60 ♪";
  const { sent, file } = await opening(["txt", "rb", "sonicpi"], { status: 200, name: encodeURIComponent(name), bytes: new TextEncoder().encode(text) });
  assert.deepEqual(sent.map(({ url, method, body }) => ({ url, method, body })), [{ url: "/__plugin/open?kinds=txt%2Crb%2Csonicpi", method: "POST", body: undefined }]);
  assert.equal(file.name, name);
  assert.equal(await file.text(), text);
});

test("open() with no kinds asks for any file", async () => {
  const { sent, file } = await opening(undefined, { status: 200, name: "a.bin", bytes: new Uint8Array([0, 255, 7]) });
  assert.equal(sent[0].url, "/__plugin/open?kinds=");
  assert.deepEqual([...new Uint8Array(await file.arrayBuffer())], [0, 255, 7]);
});

test("open() resolves to null when the Open dialog was cancelled", async () => {
  const { file, error } = await opening(["ini"], { status: 204, bytes: new Uint8Array() });
  assert.equal(file, null);
  assert.equal(error, undefined);
});

test("open() rejects with the plugin's reason when the file couldn't be read, and with the status when there is none", async () => {
  assert.equal((await opening(["txt"], { status: 500, bytes: new Uint8Array(), json: { error: "Permission denied (os error 13)" } })).error, "Permission denied (os error 13)");
  assert.equal((await opening(["txt"], { status: 404, bytes: new Uint8Array() })).error, "the plugin answered 404");
  // a 200 that names no file isn't one
  assert.equal((await opening(["txt"], { status: 200, bytes: new Uint8Array() })).error, "the plugin answered 200");
});
