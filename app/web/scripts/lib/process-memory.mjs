// SPDX-License-Identifier: AGPL-3.0-or-later
// The memory of the browsers' web content processes, for the checks' reports: how much a page's process held at each
// step before it crashed or ran out of memory. Read with ps, as resident size, on Linux and macOS. WebKit runs pages
// in WPEWebProcess or WebKitWebProcess on Linux and com.apple.WebKit.WebContent on macOS; Chromium in its renderer
// processes. Only the browsers Playwright installed (their paths have ms-playwright in them) are counted.
//
//   import { webProcessMB, availableMB } from "./lib/process-memory.mjs";
//   webProcessMB("webkit")   // MB, or null where ps cannot be run
import { execFileSync } from "node:child_process";
import fs from "node:fs";

const WEB_PROCESS = {
  webkit: /WPEWebProcess|WebKitWebProcess|WebKit\.WebContent/,
  chromium: /--type=renderer/,
};

/** The resident memory of the engine's web content processes, all together, in MB; null if ps cannot be run. */
export function webProcessMB(engine) {
  const match = WEB_PROCESS[engine];
  if (!match) return null;
  let out;
  try { out = execFileSync("ps", ["-Ao", "rss=,args="], { encoding: "utf8" }); } catch { return null; }
  let kb = 0;
  for (const line of out.split("\n")) {
    if (line.includes("ms-playwright") && match.test(line)) kb += Number(line.trim().split(/\s+/, 1)[0]) || 0;
  }
  return Math.round(kb / 1024);
}

/** The memory the machine has free for new use (Linux's MemAvailable), in MB; null on a system without /proc/meminfo. */
export function availableMB() {
  try {
    const kb = /^MemAvailable:\s+(\d+) kB/m.exec(fs.readFileSync("/proc/meminfo", "utf8"))?.[1];
    return kb ? Math.round(Number(kb) / 1024) : null;
  } catch { return null; }
}
