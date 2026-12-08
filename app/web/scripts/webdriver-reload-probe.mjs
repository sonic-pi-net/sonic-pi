#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// The showcase reload loop of webkit-reload-probe.mjs, in a WebKit driven over W3C WebDriver instead of through
// Playwright: Ubuntu's WebKitGTK (WebKitWebDriver and its MiniBrowser), whose debug symbols Ubuntu's debuginfod server
// gives gdb, so the stack in a crash's core file has WebKit's function names. Playwright's WebKit has no symbols.
//
// WebDriver has no way to run a script before the page's script, so the page is served as the workflow built it
// (with the showcase rendering to its end on pagehide put back). Each run starts a session, loads plugin.html and
// reloads it `loads` times, 700 ms apart. A crash shows as a new core file in the cores folder (the workflow's
// core_pattern), and ends the run.
//
//   node scripts/webdriver-reload-probe.mjs <webdriver url> <base url> <cores folder> [runs, 10] [loads, 45] [browser]
// <browser> is the browser program for webkitgtk:browserOptions; without it WebKitWebDriver starts its default browser.
import fs from "node:fs";

const [DRIVER, BASE, CORES, runsArg, loadsArg, BINARY] = process.argv.slice(2);
if (!DRIVER || !BASE || !CORES) {
  console.error("usage: node scripts/webdriver-reload-probe.mjs <webdriver url> <base url> <cores folder> [runs] [loads] [browser]");
  process.exit(2);
}
const RUNS = Number(runsArg || 10), LOADS = Number(loadsArg || 45);
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const cores = () => { try { return fs.readdirSync(CORES).filter((f) => f.startsWith("core.")).length; } catch { return 0; } };

// One W3C WebDriver command: its value, or an error with the driver's answer.
async function wd(method, path, body) {
  const res = await fetch(DRIVER + path, {
    method,
    headers: { "content-type": "application/json" },
    body: body === undefined ? undefined : JSON.stringify(body),
    signal: AbortSignal.timeout(60000),
  });
  const json = await res.json().catch(() => ({}));
  if (!res.ok) throw new Error(`${method} ${path}: ${res.status} ${JSON.stringify(json.value ?? json).slice(0, 300)}`);
  return json.value;
}

async function run(n) {
  const options = { args: ["--automation"], ...(BINARY ? { binary: BINARY } : {}) };
  const session = await wd("POST", "/session", { capabilities: { alwaysMatch: { "webkitgtk:browserOptions": options } } });
  const id = session.sessionId;
  if (n === 1) console.log(`browser: ${session.capabilities?.browserName} ${session.capabilities?.browserVersion}`);
  const before = cores();
  let end = `no crash in ${LOADS} loads`;
  try {
    await wd("POST", `/session/${id}/url`, { url: BASE + "plugin.html" });
    for (let load = 1; load <= LOADS; load++) {
      try { await wd("POST", `/session/${id}/refresh`, {}); } catch (e) { end = `error at load ${load}: ${e.message}`; }
      await sleep(700);
      if (cores() > before) { end = `CRASHED at load ${load}`; break; }
      if (end.startsWith("error")) break;
    }
  } catch (e) {
    end = `error before the loads: ${e.message}`;
  }
  console.log(`run ${n}: ${end}`);
  await wd("DELETE", `/session/${id}`).catch(() => {});
  return end.startsWith("CRASHED");
}

let crashes = 0;
for (let n = 1; n <= RUNS; n++) if (await run(n)) crashes++;
console.log(`crashes in ${RUNS} runs of ${LOADS} loads: ${crashes}; core files: ${cores()}`);
