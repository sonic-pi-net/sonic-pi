#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The browser check's showcase reload loop ("a page with a showcase, loaded … times in quick succession"), as it was
// on 8 Dec 2026, run again and again in WebKit, to find why WebKit's page process crashed in it on Linux. Each run
// opens a new browser, loads plugin.html and reloads it `loads` times, 700 ms apart, as the check did then (it now
// loads five times, each once the showcase runs).
//
// Two cases, run in turn:
//   plain     the page as it is: on pagehide the showcase's offline context stays suspended part-way
//   release   an init script renders every offline context in the frame to its end on pagehide, as showcase.js did
//             for a time (resume() on pagehide, and again at each suspend reached after it). In Linux WebKit the page
//             process crashed in 2 of 10 runs of this case and in none of 10 without it.
//   bare      as release, on a page with nothing but the showcase's frame, set up as site.js mountShowcase sets it
//             up (frame.showcase, then code.html): the app runs only inside the frame. The plugin page runs the app
//             around the frame too, but starts no engine, worker or audio context there.
//
// After every load it prints the memory of WebKit's web content processes and the machine's available memory
// (lib/process-memory.mjs). A run ends at the last load, or at a crash, with the load it crashed at. Run it with
// DEBUG=pw:browser to have Playwright print the output of WebKit's processes.
//
// Each run's line also gives how far the showcase's context had rendered 1.5 s after the first load, to show the
// showcase played.
//
//   node scripts/webkit-reload-probe.mjs <base url> [runs of each case, 10] [loads in a run, 45] [cases, release,plain]
import { webkit } from "playwright";
import { quiet } from "./lib/quiet.mjs";
import { webProcessMB, availableMB } from "./lib/process-memory.mjs";

const [BASE, runsArg, loadsArg, casesArg] = process.argv.slice(2);
if (!BASE) { console.error("usage: node scripts/webkit-reload-probe.mjs <base url> [runs] [loads] [cases]"); process.exit(2); }
const RUNS = Number(runsArg || 10), LOADS = Number(loadsArg || 45);
const CASES = (casesArg || "release,plain").split(",").map((c) => c.trim()).filter((c) => ["release", "plain", "bare"].includes(c));

// In every frame, before the frame's script: each OfflineAudioContext made is kept, and on pagehide each one is
// resumed, so it renders to its end. A context in the middle of a block refuses resume(); it is resumed again when it
// reaches the suspend it was given next.
function renderOfflineToEndOnPagehide() {
  if (typeof OfflineAudioContext === "undefined") return;
  const made = new Set();
  let hidden = false;
  const Offline = OfflineAudioContext;
  const resume = Offline.prototype.resume, suspend = Offline.prototype.suspend;
  window.OfflineAudioContext = function (...args) { const c = new Offline(...args); made.add(c); return c; };
  window.OfflineAudioContext.prototype = Offline.prototype;
  Offline.prototype.suspend = function (at) {
    return suspend.call(this, at).then((v) => { if (hidden) resume.call(this).catch(() => {}); return v; });
  };
  addEventListener("pagehide", () => {
    hidden = true;
    for (const c of made) resume.call(c).catch(() => {});
  });
}

// The showcase's frame alone: the piece the plugin page's showcase plays, read from plugin.html, handed to the frame
// as site.js does.
const BARE = `<!doctype html><meta charset="utf-8"><title>the showcase's frame alone</title>
<style>iframe { width: 1100px; height: 640px; border: 0 }</style>
<script type="module">
const html = await (await fetch("plugin.html")).text();
const code = JSON.parse(new DOMParser().parseFromString(html, "text/html").querySelector("script.showcase-code").textContent).code;
const frame = document.createElement("iframe");
frame.showcase = { code, view: "processes", audio: null, line: 1, storage: {}, follows: [] };
frame.src = "code.html";
document.body.append(frame);
</script>`;

// How far the showcase's context has rendered, in seconds, or null where there is none.
const renderedTo = async (page) => {
  for (const f of page.frames()) {
    const t = await f.evaluate(() => window.spShowcase ? window.spAudioContext?.currentTime ?? null : null).catch(() => null);
    if (t != null) return t;
  }
  return null;
};

async function run(kind, n) {
  const browser = quiet(await webkit.launch());
  const context = await browser.newContext({ viewport: { width: 1280, height: 900 } });
  if (kind === "release" || kind === "bare") await context.addInitScript(renderOfflineToEndOnPagehide);
  if (kind === "bare") {
    await context.route(BASE + "bare-showcase.html", (route) => route.fulfill({
      contentType: "text/html", body: BARE,
      headers: { "cross-origin-opener-policy": "same-origin", "cross-origin-embedder-policy": "require-corp", "cache-control": "no-store" },
    }));
  }
  const page = await context.newPage();
  page.on("dialog", (d) => d.accept().catch(() => {}));
  let load = 0, crashedAt = null;
  page.on("crash", () => { crashedAt ??= load; });
  await page.goto(BASE + (kind === "bare" ? "bare-showcase.html" : "plugin.html"));
  await page.waitForTimeout(1500).catch(() => {});
  const rendered = await renderedTo(page);
  const lines = [];
  for (load = 1; load <= LOADS && crashedAt == null; load++) {
    await page.reload({ waitUntil: "load" }).catch(() => {});
    await page.waitForTimeout(700).catch(() => {});
    lines.push(`${webProcessMB("webkit")}/${availableMB() ?? "-"}`);
    if (crashedAt != null) break;
  }
  console.log(`${kind} run ${n}: ${crashedAt != null ? `CRASHED at load ${crashedAt}` : `no crash in ${LOADS} loads`}; showcase ${rendered == null ? "NOT FOUND" : `rendered to ${rendered.toFixed(2)} s`}`);
  console.log(`  web content MB / available MB after each load: ${lines.join(" ")}`);
  await browser.close().catch(() => {});
  return crashedAt != null;
}

const crashes = Object.fromEntries(CASES.map((c) => [c, 0]));
for (let n = 1; n <= RUNS; n++) {
  for (const kind of CASES) if (await run(kind, n)) crashes[kind]++;
}
console.log(`crashes in ${RUNS} runs of ${LOADS} loads: ${CASES.map((c) => `${c} ${crashes[c]}`).join(", ")}`);
