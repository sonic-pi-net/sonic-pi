#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The browser check's showcase reload loop ("a page with a showcase, loaded 45 times in quick succession"), run again
// and again in WebKit, to find why WebKit's page process crashed in it on Linux. Each run opens a new browser, loads
// plugin.html and reloads it `loads` times, 700 ms apart, as the check does.
//
// Two cases, run in turn:
//   plain     the page as it is: on pagehide the showcase's offline context stays suspended part-way
//   release   an init script renders every offline context in the frame to its end on pagehide, as showcase.js did
//             for a time (resume() on pagehide, and again at each suspend reached after it). In Linux WebKit the page
//             process crashed in 2 of 10 runs of this case and in none of 10 without it.
//
// After every load it prints the memory of WebKit's web content processes and the machine's available memory
// (lib/process-memory.mjs). A run ends at the last load, or at a crash, with the load it crashed at. Run it with
// DEBUG=pw:browser to have Playwright print the output of WebKit's processes.
//
//   node scripts/webkit-reload-probe.mjs <base url> [runs of each case, 10] [loads in a run, 45] [cases, release,plain]
import { webkit } from "playwright";
import { quiet } from "./lib/quiet.mjs";
import { webProcessMB, availableMB } from "./lib/process-memory.mjs";

const [BASE, runsArg, loadsArg, casesArg] = process.argv.slice(2);
if (!BASE) { console.error("usage: node scripts/webkit-reload-probe.mjs <base url> [runs] [loads] [cases]"); process.exit(2); }
const RUNS = Number(runsArg || 10), LOADS = Number(loadsArg || 45);
const CASES = (casesArg || "release,plain").split(",").map((c) => c.trim()).filter((c) => c === "release" || c === "plain");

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

async function run(kind, n) {
  const browser = quiet(await webkit.launch());
  const context = await browser.newContext({ viewport: { width: 1280, height: 900 } });
  if (kind === "release") await context.addInitScript(renderOfflineToEndOnPagehide);
  const page = await context.newPage();
  page.on("dialog", (d) => d.accept().catch(() => {}));
  let load = 0, crashedAt = null;
  page.on("crash", () => { crashedAt ??= load; });
  await page.goto(BASE + "plugin.html");
  const lines = [];
  for (load = 1; load <= LOADS && crashedAt == null; load++) {
    await page.reload({ waitUntil: "load" }).catch(() => {});
    await page.waitForTimeout(700).catch(() => {});
    lines.push(`${webProcessMB("webkit")}/${availableMB() ?? "-"}`);
    if (crashedAt != null) break;
  }
  console.log(`${kind} run ${n}: ${crashedAt != null ? `CRASHED at load ${crashedAt}` : `no crash in ${LOADS} loads`}`);
  console.log(`  web content MB / available MB after each load: ${lines.join(" ")}`);
  await browser.close().catch(() => {});
  return crashedAt != null;
}

const crashes = Object.fromEntries(CASES.map((c) => [c, 0]));
for (let n = 1; n <= RUNS; n++) {
  for (const kind of CASES) if (await run(kind, n)) crashes[kind]++;
}
console.log(`crashes in ${RUNS} runs of ${LOADS} loads: ${CASES.map((c) => `${c} ${crashes[c]}`).join(", ")}`);
