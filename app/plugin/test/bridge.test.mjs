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
