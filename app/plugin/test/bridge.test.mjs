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
