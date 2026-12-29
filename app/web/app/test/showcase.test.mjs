// SPDX-License-Identifier: AGPL-3.0-or-later
// The showcase (app/src/showcase.js): the parts of it that need no browser. The whole of it, the app playing in a
// frame on the plugin page, is in scripts/browser-check.mjs.
import test from "node:test";
import assert from "node:assert/strict";
import { request, memoryStorage, silentEngine, heardScope, quietInput, VIEWS, begin, dressAsPlugin } from "../src/showcase.js";

test("a page not framed for a showcase is not one", () => {
  assert.equal(request({ frameElement: null }), null, "the app opened as itself");
  assert.equal(request({ frameElement: {} }), null, "framed, with nothing asked");
  assert.equal(request({ frameElement: { showcase: { view: "roll" } } }), null, "asked, with no code to play");
  assert.equal(request({ get frameElement() { throw new Error("another origin's frame"); } }), null, "a frame it may not read");
});

test("a page framed with code to play is a showcase of it", () => {
  const asked = { code: "play 60", view: "timeline" };
  assert.equal(request({ frameElement: { showcase: asked } }), asked);
});

test("the storage keeps what it is given, as text, and nothing of it leaves", () => {
  const s = memoryStorage({ a: "1" });
  assert.equal(s.getItem("a"), "1");
  assert.equal(s.getItem("b"), null);
  s.setItem("b", 2);
  assert.equal(s.getItem("b"), "2", "kept as text, as a browser's storage keeps it");
  assert.equal(s.length, 2);
  assert.deepEqual([s.key(0), s.key(1), s.key(2)], ["a", "b", null]);
  s.removeItem("a");
  assert.equal(s.getItem("a"), null);
  s.clear();
  assert.equal(s.length, 0);
  assert.equal(memoryStorage().length, 0, "another one starts empty: they share nothing");
});

test("the stand-in engine's clock is the page's clock in NTP seconds", () => {
  let ms = Date.UTC(2026, 11, 9);
  const engine = silentEngine({ now: () => ms });
  assert.equal(engine.clock.now(), ms / 1000 + 2208988800);
  ms += 1500;
  assert.equal(engine.clock.now(), (ms - 1500) / 1000 + 2208988800 + 1.5);
});

test("the stand-in engine loads at once, takes whatever is sent, and reports no nodes", async () => {
  const engine = silentEngine({ now: () => 0 });
  assert.deepEqual(await engine.loadSynthDef("sonic-pi-beep"), { name: "sonic-pi-beep" });
  for (const call of ["loadSample", "allocSample", "sync", "purge", "request"]) assert.equal(await engine[call](1, "x"), undefined, call);
  assert.equal(engine.send("/s_new", "sonic-pi-beep"), undefined);
  assert.equal(engine.sendOSC(new Uint8Array(8)), undefined);
  assert.equal(engine.clock.setBpm(120), undefined);
  assert.deepEqual(engine.getMetrics(), {});
  assert.equal(engine.reportsNodes, false);
  assert.equal(engine.audioContext, null);
});

test("a silent showcase's scope reads the recording where the piece has got to, round and round, once it has begun", async () => {
  const kept = { fetch: globalThis.fetch, OfflineAudioContext: globalThis.OfflineAudioContext };
  const left = Float32Array.from({ length: 96 }, (_, i) => i), right = left.map((v) => -v);   // 2 ms of sound
  let decoded;
  const ready = new Promise((ok) => { decoded = ok; });
  globalThis.fetch = async () => ({ ok: true, arrayBuffer: async () => new ArrayBuffer(8) });
  globalThis.OfflineAudioContext = class { async decodeAudioData() { queueMicrotask(() => queueMicrotask(decoded)); return { numberOfChannels: 2, getChannelData: (c) => (c ? right : left) }; } };
  try {
    let ms = 1000;
    const scope = heardScope("piece.m4a", { now: () => ms });
    await ready;
    await new Promise((ok) => setImmediate(ok));
    assert.equal(scope.getDeviceScope(0, 4), null, "not begun");
    scope.begin(1001);
    assert.equal(scope.getDeviceScope(0, 4), null, "begins in a moment");
    ms = 1002;
    assert.deepEqual([...scope.getDeviceScope(0, 2).interleaved], [46, -46, 47, -47], "1 ms in: the last frames played");
    scope.begin(5000);
    ms = 1003.0;
    assert.deepEqual([...scope.getDeviceScope(0, 2).interleaved], [94, -94, 95, -95], "its first beginning is the one kept");
    ms = 1004;
    assert.deepEqual([...scope.getDeviceScope(0, 2).interleaved], [46, -46, 47, -47], "round again");
  } finally { Object.assign(globalThis, kept); }
});

test("a silent showcase makes no audio context; a loud one takes the framing page's", () => {
  const made = (audio) => { const win = { frameElement: { showcase: { code: "play 60", audio } }, document: { addEventListener() {}, documentElement: {} }, addEventListener() {} }; const got = begin(win); return { win, got }; };
  const silent = made(null);
  assert.equal(silent.got.loud, false);
  assert.equal(silent.win.spAudioContext, undefined);
  const context = { state: "running" };
  const loud = made(context);
  assert.equal(loud.got.loud, true);
  assert.equal(loud.win.spAudioContext, context);
});

test("what a person does to it is stopped before the app hears it, and what a script does is not", () => {
  const heard = new Map();
  const target = { addEventListener: (type, fn, opts) => heard.set(type, { fn, opts }) };
  quietInput(target);
  for (const type of ["pointerdown", "click", "keydown", "wheel", "paste", "drop"]) assert.ok(heard.has(type), `${type} is listened for`);
  assert.equal(heard.get("click").opts.capture, true, "before the app's own listeners");
  const event = (isTrusted) => ({ isTrusted, cancelable: true, stopped: false, prevented: false, stopImmediatePropagation() { this.stopped = true; }, preventDefault() { this.prevented = true; } });
  const person = event(true), script = event(false);
  heard.get("click").fn(person);
  heard.get("click").fn(script);
  assert.deepEqual([person.stopped, person.prevented], [true, true], "a person's click goes no further");
  assert.deepEqual([script.stopped, script.prevented], [false, false], "the app's own click (a button it presses) does");
});

test("every view names a pane of the app", () => {
  assert.deepEqual(Object.keys(VIEWS), ["processes", "timeline", "roll", "metrics", "logs"]);
  for (const [pane, view] of Object.values(VIEWS)) {
    assert.ok(["insight", "debug", "logs"].includes(pane));
    if (pane === "insight") assert.ok(["processes", "timeline", "roll"].includes(view));
  }
});

test("a showcase asked to look like the plugin says which format, and otherwise is the web app it is", () => {
  const win = (showcase) => ({ frameElement: { showcase }, document: { addEventListener() {}, documentElement: {} }, addEventListener() {} });
  assert.equal(begin(win({ code: "play 60", plugin: "VST" })).plugin, "VST");
  assert.equal(begin(win({ code: "play 60" })).plugin, "");
  assert.equal(begin(win({ code: "play 60", plugin: "Nonsense" })).plugin, "", "only a format the plugin comes in");
  assert.equal(begin(win({ code: "play 60" })).line, 1, "from its first line, unless said");
  assert.equal(begin(win({ code: "play 60", line: 15 })).line, 15);
  assert.equal(begin(win({ code: "play 60", line: "15; drop" })).line, 1, "a line is a whole number");
});

test("dressed as the plugin, the bar has the plugin's name and only the plugin's tabs", () => {
  const tab = (key) => ({ dataset: { tab: key }, removed: false, remove() { this.removed = true; } });
  const tabs = ["about", "examples", "learn", "support", "plugin", "code"].map(tab);
  const brand = { textContent: "sonic-pi.net" }, nav = { attrs: {}, setAttribute(k, v) { this.attrs[k] = v; } };
  const document = { querySelectorAll: (q) => (q.includes(".ic-tab") ? tabs : []), querySelector: (q) => (q.includes('[data-tab="learn"]') ? tabs[2] : q.includes("sn-brand") ? brand : q.includes("site-nav") ? nav : null) };
  dressAsPlugin(document);
  assert.deepEqual(tabs.filter((t) => !t.removed).map((t) => t.dataset.tab), ["examples", "tutorial", "code"]);
  assert.equal(tabs[2].textContent, "Tutorial");
  assert.equal(brand.textContent, "Sonic Pi");
  assert.equal(nav.attrs["aria-label"], "Sonic Pi");
});

test("a change the framing page keeps under a key it handed over reaches the showcase; other keys do not", () => {
  const win = { frameElement: { showcase: { code: "play 60", storage: { "sp-theme": "{}" }, follows: ["sp-later"] } }, document: { addEventListener() {}, documentElement: {} }, addEventListener() {} };
  const made = begin(win);
  const told = [];
  made.kept((key, text) => told.push([key, text]));
  made.keep("sp-theme", '{"scheme":"light"}');
  made.keep("sp-buffers", "someone's code");
  made.keep("sp-theme", null);
  made.keep("sp-later", "x");
  assert.deepEqual(told, [["sp-theme", '{"scheme":"light"}'], ["sp-later", "x"]], "and a key it said it may keep under later");
  assert.equal(win.localStorage.getItem("sp-theme"), '{"scheme":"light"}', "and it is what the showcase finds kept");
  assert.equal(win.localStorage.getItem("sp-buffers"), null);
});
