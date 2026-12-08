#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The smallest page that crashes WebKit's page process the way the showcase did, found by elimination. Playwright's
// WebKit on Linux aborted on its "offline renderer" thread when a page with a silent showcase was reloaded again and
// again, and only while the showcase's offline context was resumed on pagehide (webkit-reload-probe.mjs). This
// script serves a page with nothing of Sonic Pi in it, made of the parts that showcase had, each one switched on or
// off by a flag, and reloads each configuration as the browser check does: a new browser, the page loaded, then
// reloaded `loads` times, 700 ms apart.
//
// The parts (the page's flags):
//   frame     the context is made in an iframe, as a showcase's is; without it, in the page itself
//   worklet   its source is an AudioWorkletNode with a processor that outputs silence, as the engine's is; without
//             it, an OscillatorNode
//   paced     it renders a block at a time: suspend() at the end of each 2048 frames, resume() when the clock has
//             caught up (showcase.js pacedContext); without it, it renders all 150 s at once
//   release   on pagehide, resume() it so it renders to its end, and again at each suspend reached after (the reverted
//             showcase.js release())
//   stop      on pagehide, tell the processor to return false from process(), as Clockwork stops its worklet
//   memory    the processor is given 64 MB of shared wasm memory and writes to it in every process(), as the
//             engine's worklet holds its memory (the page is cross-origin isolated, so the memory can be shared)
//
// The first configuration has every part. It prints, for each configuration, whether the context rendered at all
// (from the first load), then the crashes in its runs and the loads they came at.
//
//   node scripts/webkit-crash-minimal.mjs [runs of each, 5] [loads in a run, 45] [configurations, all]
// A configuration is its flags joined by "+", e.g. frame+worklet+paced+release+stop; "all" is the list below.
import http from "node:http";
import { webkit } from "playwright";
import { quiet } from "./lib/quiet.mjs";

const [runsArg, loadsArg, configsArg] = process.argv.slice(2);
const RUNS = Number(runsArg || 5), LOADS = Number(loadsArg || 45);
const ALL = [
  "frame+worklet+paced+release+stop",   // the showcase as it was with release()
  "frame+worklet+paced+stop",           // the same without release(): the showcase as it is now
  "frame+paced+release+stop",           // no AudioWorklet
  "worklet+paced+release+stop",         // no frame
  "frame+worklet+release+stop",         // not paced: one render of 150 s in flight
  "frame+worklet+paced+release",        // the processor not stopped on pagehide
  "frame+worklet+paced+release+stop+memory", // the first, with the engine's shared memory
];
const CONFIGS = !configsArg || configsArg === "all" ? ALL : configsArg.split(",").map((c) => c.trim()).filter(Boolean);

const PROCESSOR = `
class Silent extends AudioWorkletProcessor {
  constructor(options) {
    super();
    this.on = true;
    this.port.onmessage = (e) => { if (e.data === "stop") this.on = false; };
    const memory = options.processorOptions?.memory;
    this.words = memory ? new Int32Array(memory.buffer) : null;
  }
  process() {
    if (this.words) for (let i = 0; i < this.words.length; i += 4096) this.words[i]++;
    return this.on;
  }
}
registerProcessor("silent", Silent);
`;

// The context's page. Its flags are its query string.
const CONTEXT_PAGE = `<!doctype html><meta charset="utf-8"><title>offline context</title>
<script type="module">
const flags = new Set((new URLSearchParams(location.search).get("flags") ?? "").split(" "));
const rate = 48000, seconds = 150, block = 2048;
const ctx = new OfflineAudioContext(1, rate * seconds, rate);
window.offline = ctx;
let source;
if (flags.has("worklet")) {
  await ctx.audioWorklet.addModule("processor.js");
  const memory = flags.has("memory") ? new WebAssembly.Memory({ initial: 1024, maximum: 1024, shared: true }) : null;
  source = new AudioWorkletNode(ctx, "silent", { processorOptions: { memory } });
} else {
  source = new OscillatorNode(ctx);
  source.start();
}
source.connect(ctx.destination);
let gone = false, next = 0;
const origin = performance.now();
const resume = () => ctx.resume().catch(() => {});
function arm() {
  next += block / rate;
  ctx.suspend(next).then(() => (gone ? resume() : setTimeout(onward, Math.max(0, origin + next * 1000 - performance.now()))));
}
function onward() { arm(); resume(); }
if (flags.has("paced")) arm();
ctx.startRendering().catch(() => {});
addEventListener("pagehide", () => {
  if (flags.has("stop") && flags.has("worklet")) source.port.postMessage("stop");
  if (flags.has("release")) { gone = true; resume(); }
});
</script>`;

const frameOf = (flags) => `<!doctype html><meta charset="utf-8"><title>frame</title>
<iframe src="context.html?flags=${encodeURIComponent(flags)}" width="640" height="360"></iframe>`;

// The pages, with the headers a cross-origin isolated page has, as Sonic Pi's do.
const server = http.createServer((req, res) => {
  const url = new URL(req.url, "http://localhost");
  const flags = (url.searchParams.get("flags") ?? "").split("+").join(" ");
  const send = (type, body) => {
    res.writeHead(200, { "content-type": type, "cross-origin-opener-policy": "same-origin", "cross-origin-embedder-policy": "require-corp", "cache-control": "no-store" });
    res.end(body);
  };
  if (url.pathname === "/processor.js") return send("text/javascript", PROCESSOR);
  if (url.pathname === "/context.html") return send("text/html", CONTEXT_PAGE);
  if (url.pathname === "/page.html") return send("text/html", flags.split(" ").includes("frame") ? frameOf(flags) : CONTEXT_PAGE.replace("new URLSearchParams(location.search)", `new URLSearchParams(${JSON.stringify(`flags=${flags}`)})`));
  res.writeHead(404).end();
});
await new Promise((r) => server.listen(0, "127.0.0.1", r));
const BASE = `http://127.0.0.1:${server.address().port}/`;

// How far the context has rendered, in the frame or the page itself: what shows the page did what it was built to.
const renderedTo = async (page) => {
  for (const f of page.frames()) {
    const t = await f.evaluate(() => window.offline?.currentTime ?? null).catch(() => null);
    if (t != null) return t;
  }
  return null;
};

async function run(config) {
  const browser = quiet(await webkit.launch());
  const page = await browser.newPage({ viewport: { width: 1280, height: 900 } });
  let load = 0, crashedAt = null;
  page.on("crash", () => { crashedAt ??= load; });
  await page.goto(BASE + "page.html?flags=" + encodeURIComponent(config)).catch(() => {});
  await page.waitForTimeout(1500).catch(() => {});
  const rendered = await renderedTo(page);
  for (load = 1; load <= LOADS && crashedAt == null; load++) {
    await page.reload({ waitUntil: "load" }).catch(() => {});
    await page.waitForTimeout(700).catch(() => {});
  }
  await browser.close().catch(() => {});
  return { rendered, crashedAt };
}

for (const config of CONFIGS) {
  const crashes = [];
  let rendered = null;
  for (let n = 1; n <= RUNS; n++) {
    const r = await run(config);
    if (n === 1) rendered = r.rendered;
    if (r.crashedAt != null) crashes.push(r.crashedAt);
  }
  const shown = rendered == null ? "NO CONTEXT FOUND" : `rendered to ${rendered.toFixed(2)} s 1.5 s after the first load`;
  console.log(`${config.padEnd(34)} crashes ${crashes.length} of ${RUNS}${crashes.length ? ` (at loads ${crashes.join(", ")})` : ""}; ${shown}`);
}
server.close();
