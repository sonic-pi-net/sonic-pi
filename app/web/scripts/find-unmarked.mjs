#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// Finds the app's texts nobody marked for translation (app/src/i18n.js tr). It opens the built page in a made-up
// language, every text a translator is given between ⟦ and ⟧, goes round the interface, and lists each text, title
// and label it meets without them. Some it lists are right as they are: names (Sonic Pi, FX), the reference pages,
// the cards and the website's bar, which are content and not the interface, SuperSonic's metrics, the logs.
//
//   node scripts/build-web.mjs && python3 -m http.server -d build/web 3000     # any static server
//   node scripts/find-unmarked.mjs http://127.0.0.1:3000/
import path from "node:path";
import { fileURLToPath } from "node:url";
import { keyOf } from "./lib/po.mjs";
import { template } from "./lib/lang.mjs";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const BASE = process.argv[2] ?? "http://127.0.0.1:8460/web/";
const { chromium } = await import(process.env.PLAYWRIGHT ?? "playwright");

const FORMS = "\u0004plural";   // i18n.js: which form a count takes. As English's: the first for one
const table = { [FORMS]: Array.from({ length: 200 }, (_, n) => (n === 1 ? 0 : 1)).join("") };
for (const e of template(ROOT).entries) table[keyOf(e.msgctxt, e.msgid)] = e.plural ? [`⟦${e.msgid}⟧`, `⟦${e.plural}⟧`] : `⟦${e.msgid}⟧`;

const browser = await chromium.launch();
const context = await browser.newContext({ locale: "de-DE", viewport: { width: 1400, height: 900 } });
await context.addInitScript(() => localStorage.setItem("sp-language", JSON.stringify("de")));
await context.route("**/data/lang/de.json", (r) => r.fulfill({ json: table }));   // German's file is the made-up language
const page = await context.newPage(), errors = [], found = new Map();
page.on("pageerror", (e) => errors.push(e.message));

// every text, title and label on show, in shadow roots too, but for code, the logs' lines and the reference's words. A
// text with elements in it (an error's `code`) is one text
async function look(where) {
  await page.waitForTimeout(300);
  for (const [kind, text, at] of await page.evaluate(() => {
    const out = [], word = /\p{L}{2}/u, attrs = ["title", "aria-label", "placeholder", "data-tip", "data-tip-title", "aria-description", "aria-valuetext", "alt"];
    const skip = ".cm-content, #site-nav, .site-body, .docs-item, .sample-grid, clockwork-metrics, script, style, .logs-body, code, pre, .log-line, .log-head, .cue-row, .qs-blurb, .qs-desc, .qs-card-title, .dial, .sp-doc p, .doc-summary, #err-code";
    const name = (e) => (e.id ? `#${e.id}` : typeof e.className === "string" && e.className ? `.${e.className.split(" ")[0]}` : e.localName);
    const walk = (n, at) => {
      for (const c of n.childNodes) {
        if (c.nodeType === 3 && word.test(c.data) && !n.textContent.includes("⟦")) out.push(["text", c.data.trim(), at]);
        if (c.nodeType !== 1 || c.matches(skip) || !c.checkVisibility()) continue;
        const here = `${at.split(" ").slice(-2).join(" ")} ${name(c)}`;
        for (const a of attrs) if (word.test(c.getAttribute(a) ?? "")) out.push([a, c.getAttribute(a), here]);
        if (c.shadowRoot) walk(c.shadowRoot, here);
        walk(c, here);
      }
    };
    walk(document.body, "");
    return out;
  })) if (!/[⟦⟧]/.test(text)) found.set(`${kind}: ${text.replace(/\s+/g, " ").slice(0, 120)}  (${at.trim()})`, where);
}
const press = async (selector, where = selector) => { await page.evaluate((s) => document.querySelector(s)?.click(), selector); await look(where); };

await page.goto(`${BASE}code.html`);
await page.waitForFunction(() => window.sonicPi?.keys);
await look("the page");
await press("#btn-prefs", "the preferences");
for (const id of await page.evaluate(() => [...document.querySelectorAll(".pref-tabs button")].map((b) => b.id))) await press(`#${id}`);
await page.evaluate(() => window.sonicPi.shortcuts.open?.()); await look("the keyboard shortcuts");
for (const mode of ["custom", "win", "emacs"]) await press(`.sc-modes [data-mode=${mode}]`);
await press(".sc-done"); await press("#btn-prefs");
for (const [button, name] of [["#btn-share", "Save and Share"], ["#btn-scope-mode", "the scope's looks"], [".set-chip", "the sets"]]) await press(button, name);
await press(".sv-new", "a new set"); await press(".sv-save"); await press(".set-chip"); await press(".sv-more", "a set's details"); await press(".sv-delete"); await page.keyboard.press("Escape");
for (let i = 0; i < 3; i += 1) await press(".jam-toggle", "jam");
await press("#btn-info", "About"); await press("#about-close");
await press("#btn-help", "the help");
await page.evaluate(() => window.sonicPi.editor.setCode("live_loop :a do\n  play :e4\n  sync :b\nend\nwith_fx :reverb do\n  sample :bd_haus\n  sleep 8\nend"));
await press("#btn-run"); await page.waitForTimeout(3000);
for (const drawer of await page.evaluate(() => [...document.querySelectorAll("#drawer-rail [data-drawer]")].map((b) => b.dataset.drawer))) {
  await press(`#drawer-rail [data-drawer="${drawer}"]`, `the ${drawer} drawer`);
  if (drawer === "docs") for (let i = 0; i < 5; i += 1) { await page.evaluate((n) => document.querySelectorAll("#docs-pane .docs-tabs button")[n]?.click(), i); await look(`the docs' tab ${i + 1}`); }
}
await press("#btn-stop");
for (const code of ["play :e44", "sample :loop_amenn", "play 60 do", "live_loop :x do\n  play 1\nend", "play 60, amp: -1"]) {
  await page.evaluate((c) => window.sonicPi.editor.setCode(c), code);
  await press("#btn-run", `the error of ${code.split("\n")[0]}`);
}
await browser.close();

const places = new Map();
for (const [text, where] of found) places.set(where, [...(places.get(where) ?? []), text]);
for (const [where, texts] of places) console.log(`${where}\n${texts.map((t) => `  ${t}`).join("\n")}`);
console.log(`${found.size} texts not marked, of ${Object.keys(table).length - 1} marked`);
if (errors.length) { console.error(`errors on the page: ${errors.join("; ")}`); process.exitCode = 1; }
