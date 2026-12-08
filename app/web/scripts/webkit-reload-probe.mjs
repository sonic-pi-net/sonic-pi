#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The browser check's showcase reload loop ("a page with a showcase, loaded 45 times in quick succession"), run again
// and again in WebKit, to find why WebKit's page process crashed in it on Linux in CI. Each run opens a new browser,
// loads plugin.html and reloads it `loads` times, 700 ms apart, as the check does.
//
// Two cases, run in turn:
//   release   the page as it is: on pagehide the showcase's offline context renders to its end (showcase.js release())
//   held      that render held back: an init script makes an OfflineAudioContext's resume() do nothing once its
//             window has had pagehide, so the context stays suspended part-way, as before release() was written
//
// After every load it prints the memory of WebKit's web content processes and the machine's available memory
// (lib/process-memory.mjs). A run ends at the last load, or at a crash, with the load it crashed at. Run it with
// DEBUG=pw:browser to have Playwright print the output of WebKit's processes, where a crash leaves its reason.
//
//   node scripts/webkit-reload-probe.mjs <base url> [runs of each case, 10] [loads in a run, 45]
import { webkit } from "playwright";
import { quiet } from "./lib/quiet.mjs";
import { webProcessMB, availableMB } from "./lib/process-memory.mjs";

const [BASE, runsArg, loadsArg] = process.argv.slice(2);
if (!BASE) { console.error("usage: node scripts/webkit-reload-probe.mjs <base url> [runs] [loads]"); process.exit(2); }
const RUNS = Number(runsArg ?? 10), LOADS = Number(loadsArg ?? 45);

// In every frame, before the frame's script: resume() on an OfflineAudioContext does nothing after the frame's pagehide.
// Its listener is added first, so it runs before showcase.js's.
function holdOfflineRenderOnPagehide() {
  if (typeof OfflineAudioContext === "undefined") return;
  let hidden = false;
  addEventListener("pagehide", () => { hidden = true; });
  const resume = OfflineAudioContext.prototype.resume;
  OfflineAudioContext.prototype.resume = function () { return hidden ? Promise.resolve() : resume.call(this); };
}

async function run(kind, n) {
  const browser = quiet(await webkit.launch());
  const context = await browser.newContext({ viewport: { width: 1280, height: 900 } });
  if (kind === "held") await context.addInitScript(holdOfflineRenderOnPagehide);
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

const crashes = { release: 0, held: 0 };
for (let n = 1; n <= RUNS; n++) {
  for (const kind of ["release", "held"]) if (await run(kind, n)) crashes[kind]++;
}
console.log(`crashes in ${RUNS} runs of ${LOADS} loads: release ${crashes.release}, held ${crashes.held}`);
