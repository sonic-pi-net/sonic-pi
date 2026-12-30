#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// Drives both pages in headless Chromium and headless WebKit against a
// running dev server and says what worked. Every check runs in both, each
// line saying which engine said it.
// Audio is not heard (headless), but everything up to the bundles reaching
// SuperSonic is: boot, run, live loops, redefinition, errors, stop,
// highlighting, autocomplete, docs, quickstart cards, themes, the share link,
// files loaded and dropped, links and QR codes, and the spec browser's verdicts.
//
//   node scripts/serve.mjs &
//   node  [http://127.0.0.1:8460/web/]
//
// Needs Playwright (npm install); PLAYWRIGHT=/path/to/playwright/index.mjs
// points at another copy.
import { quiet } from "./lib/quiet.mjs";
import { webProcessMB, availableMB } from "./lib/process-memory.mjs";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { versionLine, sonicPiVersion, buildName } from "../app/src/versions.js";
import { FLASH_FADE } from "../app/src/flash.js";
import { bufferRuns, cardRuns } from "../app/src/run-owners.js";
import { contrastRatio } from "../app/src/theme.js";
// Sonic Pi's own synthdefs, which every synthdef the page fetches must be byte for byte
const COMPILED = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../../../etc/synthdefs/compiled");
// the studio's random stream's first values, as native's scsynth reads them: 16-bit samples over 32768
const RAND_STREAM = fs.readFileSync(path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../../../etc/buffers/rand-stream.wav"));
const RAND_FIRST = Array.from({ length: 8 }, (_, i) => Math.fround(RAND_STREAM.readInt16LE(44 + 2 * i) / 32768));
// The version the page should show the major of, read straight from package.json (not from the build's output)
const WEB_VERSION = JSON.parse(fs.readFileSync(path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../package.json"), "utf8")).version;
const BASE = process.argv[2] ?? "http://127.0.0.1:8460/web/";
const { chromium, webkit, devices } = await import(process.env.PLAYWRIGHT ?? "playwright");
// a QR code read off the page as a phone's camera would, and the link in it read as the app reads one
const { default: jsQR } = await import("jsqr");
const { decodeCode, loadShareCodec } = await import("../app/src/share.js");
await loadShareCodec();

const results = [];
let engine = "";
const say = (mark, name, detail) => console.log(`${engine.padEnd(8)} ${mark} ${name}${detail ? ` — ${detail}` : ""}`);
const check = (name, ok, detail = "") => { results.push({ engine, name, ok, at: Date.now() }); say(ok ? "ok  " : "FAIL", name, detail); };
// The check that had last been made at a moment (ms since the epoch, as the page's Date.now() gives): where in the
// run something the page noted happened.
const checkBefore = (at) => results.filter((r) => r.engine === engine && r.at <= at).pop()?.name ?? "the start";
// No check waits an amount of time, watches for one, or bounds one on the wall clock: a check waits for the thing it
// looks at, counts what the page does (sounds sent, lines lit, rows arrived), and steps a page's own clock where a
// duration is what it looks at (Playwright's page.clock). The one timer kept is HANG, on a wait for something that must
// happen: it only stops a run that is stuck, a wait that reaches it fails, and no verdict rests on it.
const HANG = 60000;
// A Flash fade so long that a line lit by hand is still lit when it is read, however slow the machine. An edit puts it out.
const LONG_FADE = 600000;
// What a page-wide watcher hears in ms: an ad blocker's (AdBlock's element hiding: a MutationObserver on the document,
// then every hiding rule tried against the whole page a second after any change), which a page changing as a program
// plays keeps scanning back to back, the page frozen through each. Each change by the nearest element with an id, and
// its kind, counted: nothing, where the page is still (app/src/shadow.js says what may change, and where).
// Call before stillness(). Two unrelated things mutate the DOM and would be counted: the tooltip of the button the
// test just clicked (shown 1500 ms after hover) and a status bar message being cleared by its timer. This moves the
// mouse to an empty corner and waits until no tooltip is visible and no status message is pending.
const calm = async (pg) => {
  await pg.mouse.move(5, 5);
  await pg.waitForFunction(() => !window.sonicPi?.statusMessageShowing && !document.querySelector(".sp-tip.in"), null, { timeout: HANG }).catch(timedOut);
};
// The watch lasts until the playing program has sent SOUNDS more sounds to the engine (session.bridge.sent), not for
// an amount of time: the same amount of playing is watched on a fast machine and a slow one. A page with no session
// yet (a site page before its card plays) is watched from when it has one. A watch that reaches HANG says so among
// what it heard, so it never passes as still. A scope's data-sound is not counted: it goes "off" by a timer, after two
// seconds with no sound, which a slow machine can bring in the middle of a program. app/test/loopscope.test.mjs checks when
// it changes, on a fake clock.
const SOUNDS = 8;
const stillness = async (pg) => {
  await calm(pg);
  return watchForChanges(pg, SOUNDS);
};
const watchForChanges = (pg, sounds) => pg.evaluate(({ sounds, hang }) => new Promise((resolve) => {
  const by = {};
  const mo = new MutationObserver((list) => { for (const m of list) { if (m.attributeName === "data-sound") continue; let e = m.target.nodeType === 1 ? m.target : m.target.parentElement; while (e && !e.id) e = e.parentElement; const t = m.target.nodeType === 1 ? m.target : m.target.parentElement; const what = t ? `<${t.localName}${t.className && typeof t.className === "string" ? "." + t.className.trim().split(/\s+/).join(".") : ""}>` : ""; const k = `${e ? "#" + e.id : "the page"} ${what} ${m.type}${m.attributeName ? ":" + m.attributeName : ""}`; by[k] = (by[k] ?? 0) + 1; } });
  mo.observe(document, { childList: true, attributes: true, subtree: true, characterData: true });
  const sent = () => window.sonicPi?.session?.bridge?.sent;
  let from = null, hung = false;
  const guard = setTimeout(() => { hung = true; mo.disconnect(); by[`the hang guard: ${sounds} more sounds not sent in ${hang / 1000} s`] = 1; resolve(by); }, hang);
  const look = () => {
    if (hung) return;
    const n = sent();
    if (from == null && typeof n === "number") from = n;
    if (from != null && n >= from + sounds) { clearTimeout(guard); mo.disconnect(); resolve(by); } else requestAnimationFrame(look);
  };
  requestAnimationFrame(look);
}), { sounds, hang: HANG });
const still = (heard) => !Object.keys(heard).length;
// Error handler for waits: `.catch(timedOut)`. A TimeoutError is ignored, because the check after the wait reports
// the missing state. Any other error means the wait's predicate threw (for example on a null), so it never waited;
// that is recorded as a failed check. Do not use `.catch(() => {})` on a wait: it hides a throwing predicate.
const timedOut = (e) => { if (e?.name !== "TimeoutError") check("a wait's condition ran without an error of its own", false, String(e?.message ?? e).split("\n")[0].slice(0, 200)); };
// Asks the async function `probe` again and again until it returns a truthy value, and returns that value. Use it when
// the state can only be read from Node (through a locator, which pierces shadow roots). Between asks it waits for a
// frame of `pg`; given no page (one that runs no scripts, so has no frames to wait for), the probe's own trip to the
// page is the wait, so a probe must ask the page. At HANG it gives up and returns the last value, for the check after
// it to report.
const until = async (probe, pg = null) => {
  const end = Date.now() + HANG;
  for (;;) {
    const answer = await probe();
    if (answer || Date.now() > end) return answer;
    if (pg) await pg.evaluate(() => new Promise((r) => requestAnimationFrame(r)));
  }
};
// Waits until the playing program has sent `n` more sounds to the engine. For a check that something is still
// playing after an action: the same amount of playing passes on a fast machine and a slow one.
const played = async (pg, n) => {
  const from = await pg.evaluate(() => window.sonicPi.session.bridge.sent);
  await pg.waitForFunction(([from, n]) => window.sonicPi.session.bridge.sent >= from + n, [from, n], { timeout: HANG }).catch(timedOut);
};
// A page on a fake clock (Playwright's, the whole context's: a page of its own context, see appPage): its timers,
// its frames and its performance.now() move only when a check moves them, so what a timer in the page brings (a
// completion list, CodeMirror's wait before working one out; a hover popup; a tooltip's second measure) comes after
// the same amount of the page's time on every run and every machine. The helpers below move the clock for such a
// page where they wait on the real one for any other. What the page itself awaits from outside (a fetch, the engine)
// is waited for before the clock goes on.
const CLOCKED = new WeakSet(), CLOCK_FRAME = 16;   // the fake clock's frames come every 16 ms of its time
const clockOn = async (pg) => { const t = Date.now(); await pg.clock.install({ time: t }); await pg.clock.pauseAt(t + 1000); CLOCKED.add(pg); };
// What `fn` says in the page once it says something truthy; false when it never does. On a clocked page it is asked
// and the clock moved a frame, again and again, up to HANG of the page's time; on any other it is Playwright's wait.
const seen = async (pg, fn, arg = null) => {
  if (!CLOCKED.has(pg)) return pg.waitForFunction(fn, arg, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return false; });
  for (let t = 0; t <= HANG; t += CLOCK_FRAME) {
    const said = await pg.evaluate(fn, arg);
    if (said) return said;
    await pg.clock.runFor(CLOCK_FRAME);
  }
  return false;
};
// What the page is working out over frames and timers of its own (`working`, a promise from pg.evaluate), its clock
// moved a frame at a time until it has.
const driven = async (pg, working) => {
  if (!CLOCKED.has(pg)) return working;
  let done = false;
  const result = working.finally(() => { done = true; });
  result.catch(() => {});
  while (!done) await pg.clock.runFor(CLOCK_FRAME);
  return result;
};
// Waits two animation frames in the page, so a change made just before has been rendered.
const twoFrames = (pg) => (CLOCKED.has(pg) ? pg.clock.runFor(2 * CLOCK_FRAME) : pg.evaluate(() => new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r)))));
// The buffer's editor at rest, what floats over its code (the completion popup) placed where the editor as it now
// stands puts it. CodeMirror places it in its measure (@codemirror/view): one is asked for by a scroll, as the scroll
// is heard, and by a change, and EditorView.measureScheduled is -1 with none waiting. And its tooltips measure again
// on a timer of their own, 50 ms on (the tooltip plugin's measureSoon, measureTimeout -1 with none waiting), when one
// changes size (a ResizeObserver) or is not wholly in view (an IntersectionObserver): a popup that grows as its
// summary comes is first placed for its old size. So: a frame with no scroll since the frame before and neither
// waiting, then an IntersectionObserver of this one's delivered (CodeMirror's, made before it, is delivered with it and
// first) with still neither waiting; else again. True when it comes, false at HANG.
const editorAtRest = (pg) => driven(pg, pg.evaluate((hang) => new Promise((resolve) => {
  const view = window.sonicPi.editor.view;
  const tooltipPlugins = () => (view.plugins ?? []).map((p) => p.value).filter((v) => v && typeof v.measureSoon === "function" && "measureTimeout" in v);
  let scrolled = true, done = false, guard = null;
  const heard = () => { scrolled = true; };
  view.scrollDOM.addEventListener("scroll", heard, { passive: true });
  const finish = (ok) => { if (done) return; done = true; clearTimeout(guard); view.scrollDOM.removeEventListener("scroll", heard); resolve(ok); };
  guard = setTimeout(() => finish(false), hang);   // the hang guard
  const quiet = () => !scrolled && view.measureScheduled < 0 && tooltipPlugins().every((t) => t.measureTimeout < 0);
  const frame = () => {
    if (done) return;
    if (!quiet()) { scrolled = false; requestAnimationFrame(frame); return; }
    const io = new IntersectionObserver(() => { io.disconnect(); if (quiet()) finish(true); else { scrolled = false; requestAnimationFrame(frame); } }, { threshold: [1] });
    io.observe(view.dom);
  };
  requestAnimationFrame(frame);
}), HANG));
// Waits for layout to finish after a resize, a drawer opening or a divider drag. A size change is handled one frame
// later by ResizeObservers, which can then start a CSS transition, so one look at document.getAnimations() is not
// enough. Loop: wait two frames, await every running finite animation, and stop after two consecutive passes with
// none running. Infinite animations (spinners) are ignored. The 200-pass limit is a hang guard.
const settled = (pg) => driven(pg, pg.evaluate(async () => {
  const frames = (n) => new Promise((r) => { const step = () => (n-- > 0 ? requestAnimationFrame(step) : r()); step(); });
  const running = () => document.getAnimations().filter((a) => a.playState !== "finished" && Number.isFinite(a.effect?.getComputedTiming().endTime ?? Infinity));
  for (let quiet = 0, looks = 0; quiet < 2 && looks < 200; looks++) {
    await frames(2);
    const now = running();
    if (!now.length) { quiet++; continue; }
    quiet = 0;
    await Promise.all(now.map((a) => a.finished.catch(() => {})));
  }
}));
// The cue pane's window: the numbers its /cue/fill rows carry (logScrollChecks adds them with sonicPi.addCue), top to
// bottom; how many rows it holds; `seen`, the first row whose top edge is in view, and `seenAt`, how far that edge is
// below the pane's top in px; and whether the pane is scrolled to its end
const cueWindow = (pg) => pg.evaluate(() => {
  const box = document.querySelector("#cues"), rows = [...box.shadowRoot.querySelectorAll(".cue-row")], top = box.getBoundingClientRect().top;
  const n = (r) => +(r.textContent.match(/\/cue\/fill\[(\d+)\]$/)?.[1] ?? NaN);
  const first = rows.find((r) => !Number.isNaN(n(r)) && r.querySelector(".cue-path").getBoundingClientRect().top >= top - 0.5);
  return { ns: rows.map(n).filter((x) => !Number.isNaN(x)), rows: rows.length, seen: first ? n(first) : null,
    seenAt: first ? Math.round((first.querySelector(".cue-path").getBoundingClientRect().top - top) * 10) / 10 : null, atEnd: box.scrollHeight - box.scrollTop - box.clientHeight < 40 };
});
const runsOn = (ns) => ns.length > 1 && ns.every((n, i) => !i || n === ns[i - 1] + 1);   // one by one, none missing
// Preferences opened from the bar and its groups waited for: null once they show, else what the page was doing (the
// body's states, the drawer, the preferences pane, what is at the button's centre), for the check to say. Once (the
// live site, Chromium, 2026-11-09) they did not show and the run stopped there; not seen since in 40 tries.
const openPrefs = async (pg) => {
  await pg.click("#btn-prefs");
  return pg.waitForSelector("#prefs-pane .pref-group", { timeout: HANG }).then(() => null, () => pg.evaluate(() => {
    const b = document.getElementById("btn-prefs").getBoundingClientRect(), at = document.elementFromPoint(b.left + b.width / 2, b.top + b.height / 2);
    const pane = document.getElementById("prefs-pane");
    return { body: document.body.className, drawer: document.body.dataset.drawer, pane: pane && { display: getComputedStyle(pane).display, groups: pane.querySelectorAll(".pref-group").length },
      atButton: at && (at.id || String(at.className) || at.tagName) };
  }));
};
// One of its tabs shown (main.js PREF_TABS), and a control in it by its group's heading and its own name: "Glow" is in three
const prefTab = (pg, id) => pg.click(`#pref-tab-${id}`).catch(timedOut);
const prefIn = (pg, group) => pg.locator("#prefs-pane .pref-group", { has: pg.locator("h3", { hasText: group }) });
// What appears in the editor's code (its .cm-content, editable) from before `act` until the playing program has sent
// SOUNDS more sounds after it, each kind counted: nothing, where the code stays still. iOS Safari takes a tap that sees
// an element appear in editable text for a hover and sends it no click (WebKit's ContentChangeObserver counts anything
// in editable text as clickable): flashes put into the code as a program played left a phone's buttons all but
// unpressable. They are painted over its text instead (flash-fade.js). A watch that reaches HANG says so among what it
// counted.
const codeStillness = async (pg, act = async () => {}) => {
  await pg.evaluate(() => {
    const by = {};
    const mo = new MutationObserver((list) => { for (const m of list) for (const n of m.addedNodes) if (n.nodeType === 1) { const k = n.tagName.toLowerCase() + (n.className ? "." + n.className : ""); by[k] = (by[k] ?? 0) + 1; } });
    mo.observe(document.querySelector("#editor-mount").shadowRoot.querySelector(".cm-content"), { childList: true, subtree: true });
    window.__codeWatch = { by, mo };
  });
  await act();
  return pg.evaluate(({ sounds, hang }) => new Promise((resolve) => {
    const { by, mo } = window.__codeWatch, sent = () => window.sonicPi.session.bridge.sent, from = sent();
    let hung = false;
    const guard = setTimeout(() => { hung = true; mo.disconnect(); by[`the hang guard: ${sounds} more sounds not sent in ${hang / 1000} s`] = 1; resolve(by); }, hang);
    const look = () => { if (hung) return; if (sent() >= from + sounds) { clearTimeout(guard); mo.disconnect(); resolve(by); } else requestAnimationFrame(look); };
    requestAnimationFrame(look);
  }), { sounds: SOUNDS, hang: HANG });
};
// Waits until no flash of another run is still to come and no line is lit, so what a watch then sees is the next
// run's: a stopped run's flashes go on lighting lines until they have all come (main.js flashLine), each queued
// as its record arrives, and its records have all arrived once the page says nothing is sounding (main.js
// sounding: no thread of any run left, no group live).
const flashQuiet = (pg) => pg.waitForFunction(() => {
  const root = document.querySelector("#editor-mount").shadowRoot;
  return !document.body.classList.contains("sounding") && window.sonicPi.flashesWaiting === 0
    && !root.querySelector(".sp-flash-wash");
}, null, { timeout: HANG }).catch(timedOut);
// The lines lit as a program plays, watched for `moments` of them, not for an amount of time. A moment is the lines a
// thread lit at one virtual time (a loop's header, its sound and its end): main.js flashLine gives them to the editor
// in one call (editor.js flashLines), or to a card's deck (quickstart.js flashLines). Two frames after each moment,
// once it has been drawn, what is lit is read: the lines lit (`moments`, one entry each), every line lit,
// and whether each lit shape lies round just its lines' code (flash-fade.js: it stands PAD_X off the code at each
// side, scaled with the line, so its indent and the room past its end are left unlit), and whether its code is in its
// lit colours (`inked`: the editor's line has its sp-lit class, a card's code is in the sp-lit highlight); on a card,
// the length of each fade its shapes start (a held shape's rest, an animation of no length, is no fade). With
// `sounds` instead, the watch lasts until
// the program has sent that many more sounds, for a watch that expects nothing to light (which has no moments to
// count), and says whether any flash was queued meanwhile. Start it after flashQuiet(), so no other run's flashes are
// still to come. A watch that reaches HANG says so in `hung`.
// A moment read late, on a machine that stalled, may have faded by then: it is left out and the next one is read instead.
const flashWatch = (pg, where, { moments = 3, sounds = 0 } = {}) => pg.evaluate(({ where, moments, sounds, hang, late }) => new Promise((resolve) => {
  const editor = where === "editor";
  const scope = () => editor ? document.querySelector("#editor-mount").shadowRoot
    : [...document.querySelectorAll("#quickstart-pane .qs-card:not(.qs-intro)")].find((c) => c.textContent.includes("live_loop"));
  const rowsOf = (s) => [...s.querySelectorAll(editor ? ".cm-content > .cm-line" : ".qs-card-body .cm-line")];
  // the lit shapes: the editor's, in their layer while their lines are lit; a card's, left in its body unseen when out
  const shapesOf = (s) => [...s.querySelectorAll(editor ? ".sp-flash-washes > svg.sp-flash-wash" : ".qs-card-body > svg.sp-flash-wash")].filter((w) => +getComputedStyle(w).opacity > 0.01);
  // a row's code on screen: its first character to its last
  const codeRect = (row) => {
    const text = row.textContent, from = text.search(/\S/), to = text.trimEnd().length;
    if (from < 0) return null;
    const r = document.createRange(), walk = document.createTreeWalker(row, NodeFilter.SHOW_TEXT);
    let at = 0, set = 0;
    for (let n = walk.nextNode(); n && set !== 3; n = walk.nextNode()) {
      const len = n.data.length;
      if (!(set & 1) && from < at + len) { r.setStart(n, from - at); set |= 1; }
      if (!(set & 2) && to <= at + len) { r.setEnd(n, to - at); set |= 2; }
      at += len;
    }
    return set === 3 ? r.getBoundingClientRect() : null;
  };
  const lit = [], washed = new Set(), holds = new Set();
  let hugs = true, inked = true, queued = false, done = false;
  const litText = () => [...(CSS.highlights?.get("sp-lit") ?? [])];
  // what is lit now: each shape's lines (the lines it is round, and a block's end, where its bottom is), each shape
  // checked against its lines' code
  const look = () => {
    const s = scope(), now = new Map();
    if (s) {
      const rows = rowsOf(s);
      for (const w of shapesOf(s)) {
        const r = w.getBoundingClientRect();
        if (r.width === 0) continue;
        const lines = [...(w.sp_lines ?? [Number(w.dataset.line)])];
        if (w.classList.contains("sp-flash-block")) {   // a do and its end, joined: the end is the line its bottom is on
          const end = rows.findIndex((row) => { const b = row.getBoundingClientRect(); return r.bottom - 4 >= b.top && r.bottom - 4 < b.bottom; });
          if (end >= 0) lines.push(end + 1);
        }
        const codes = lines.map((n) => rows[n - 1] && codeRect(rows[n - 1])).filter(Boolean);
        const row = rows[lines[0] - 1], k = row ? parseFloat(getComputedStyle(row).lineHeight) / 36 : 1, off = 11 * k + 1;   // flash-fade.js PAD_X and LINE_REF, and the shape's 1px of room
        const left = Math.min(...codes.map((c) => c.left)), right = Math.max(...codes.map((c) => c.right));
        if (codes.length !== lines.length || Math.abs(r.left - (left - off)) > 3 || Math.abs(r.right - (right + off)) > 3) hugs = false;
        for (const n of lines) if (rows[n - 1]) now.set(n, rows[n - 1]);
      }
    }
    for (const [line, row] of now) {
      washed.add(line);
      if (!(editor ? row.classList.contains("sp-lit") : litText().some((r) => row.contains(r.startContainer)))) inked = false;
    }
    return [...now.keys()].sort((a, b) => a - b).join();
  };
  const sorted = (set) => [...set].sort((a, b) => a - b);
  const finish = (hung) => {
    if (done) return;
    done = true;
    clearTimeout(guard);
    unhook();
    resolve({ moments: lit, washed: sorted(washed), hugs, inked, ...(!editor && { holds: sorted(holds) }), ...(sounds && { queued }), ...(hung && { hung }) });
  };
  const guard = setTimeout(() => finish(true), hang);
  const drawn = (then) => requestAnimationFrame(() => requestAnimationFrame(then));
  const moment = () => {
    if (done) return;
    const at = performance.now();
    drawn(() => { if (done || (!sounds && performance.now() - at > late)) return; lit.push(look()); if (!sounds && lit.length >= moments) finish(false); });
  };
  let unhook;
  if (editor) {
    const ed = window.sonicPi.editor, was = ed.flashLines;
    ed.flashLines = function (...a) { const r = was.apply(this, a); moment(); return r; };
    unhook = () => { ed.flashLines = was; };
  } else {
    // a card's lit lines, given its deck a moment at a time (main.js flashLine)
    const qs = window.sonicPi.quickstart(), was = qs.flashLines;
    qs.flashLines = function (...a) { const r = was.apply(this, a); moment(); return r; };
    // and each fade its shapes start, by its own length
    const animate = Element.prototype.animate;
    Element.prototype.animate = function (frames, opts) {
      const r = animate.call(this, frames, opts), ms = typeof opts === "number" ? opts : opts?.duration;
      if (this.classList?.contains("sp-flash-wash") && ms > 1) holds.add(Math.round(ms));
      return r;
    };
    unhook = () => { qs.flashLines = was; Element.prototype.animate = animate; };
  }
  if (sounds) {
    const sent = () => window.sonicPi.session.bridge.sent, from = sent();
    const step = () => {
      if (done) return;
      if (window.sonicPi.flashesWaiting > 0) queued = true;
      if (sent() >= from + sounds) drawn(() => { look(); finish(false); });
      else requestAnimationFrame(step);
    };
    requestAnimationFrame(step);
  }
}), { where, moments, sounds, hang: HANG, late: FLASH_FADE.ms / 4 });
// lit as native's code flash: in every moment a loop's header, its sound and its end at once (lines 1, 2 and `end`)
// and no other line, each round just its code and its code in its lit colours (so a symbol in the accent does not
// vanish into the accent's wash); on a card each fade over `fade` ms, by its animation's own length. How long the editor's stay lit is the fake-clock check's (below, "how a flash lights and fades").
const litAsNative = (w, end, fade) => !w.hung && w.moments.length > 0 && w.moments.every((m) => m === `1,2,${end}`) && w.hugs && w.inked
  && (fade == null || (w.holds.length > 0 && w.holds.every((d) => d === fade)));
// What a Run lights (main.js run): the editor's gutter (editor.js flash: sp-run-flash), its code (run-kick.js: a
// shape round it, laid as the gutter lights) and the Run button's glyph (flashRunButton), each heard as it lights, from
// before `act` (the Run) until the run's first sound has been sent, which comes after them (main.js run lights them
// before it plays), and two frames on, for the glyph's animation to start.
const runLit = (pg, act) => pg.evaluate(({ hang }) => {
  const root = document.querySelector("#editor-mount").shadowRoot, cm = root.querySelector(".cm-editor"), btn = document.getElementById("btn-run");
  const seen = window.__runLit = new Set();
  const mo = window.__runLitWatch = new MutationObserver(() => {
    if (cm.classList.contains("sp-run-flash")) seen.add("gutter");
    if (cm.querySelector(".sp-kick-lights .sp-kick-shape")) seen.add("code");   // behind the code (run-kick.js)
    if (btn.querySelector(".tb-glyph").getAnimations().some((a) => /^run-flash/.test(a.animationName))) seen.add("run button");
  });
  mo.observe(cm, { attributes: true, attributeFilter: ["class"], childList: true, subtree: true });
  mo.observe(btn, { attributes: true, attributeFilter: ["class"] });
  window.__runLitFrom = window.sonicPi.session.bridge.sent;
  window.__runLitHang = hang;
}, { hang: HANG }).then(act).then(() => pg.evaluate(() => new Promise((resolve) => {
  const guard = setTimeout(() => end("(the hang guard: the run sent no sound)"), window.__runLitHang);
  const end = (extra) => { clearTimeout(guard); window.__runLitWatch.disconnect(); resolve([...window.__runLit].sort().join() + (extra ?? "")); };
  const look = () => (window.sonicPi.session.bridge.sent > window.__runLitFrom
    ? requestAnimationFrame(() => requestAnimationFrame(() => end()))
    : requestAnimationFrame(look));
  look();
})));
// what only one engine can be asked: said with its reason, and counted apart from what passed
const skip = (name, why) => { results.push({ engine, name, ok: true, skipped: true }); say("skip", name, why); };
// On a wide page the editor's foot (the caret readout, the buffers) floats over the code's last lines rather than taking a row of its
// own (style.css #editor-foot): the code is padded by the foot's measured height (main.js --editor-foot-h), so its last
// line, and the caret on it, scroll clear of the foot. A press in the foot's gaps is the foot's, which drags the help panel's divider. Asked of a long
// program with the caret at its end; the buffer is put back as it was.
const footFloats = async (pg, where) => {
  const r = await pg.evaluate(async () => {
    const ed = window.sonicPi.editor, view = ed.view;
    const before = view.state.doc.toString();
    ed.setCode(Array.from({ length: 150 }, (_, i) => `# line ${i + 1}`).join("\n"));
    view.focus();
    view.dispatch({ selection: { anchor: view.state.doc.length }, scrollIntoView: true });
    await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
    const foot = document.getElementById("editor-foot"), column = document.getElementById("editor-stage");   // the code's own box, which goes on down behind what is under it (style.css --under-h)
    const f = foot.getBoundingClientRect();
    const caret = view.coordsAtPos(view.state.doc.length);
    // the foot's padding strip above its chips: the foot itself, not a chip, is under the pointer there
    const hit = document.elementFromPoint(f.left + f.width / 2, f.top + 1);
    const out = {
      position: getComputedStyle(foot).position, footBottom: f.bottom, columnBottom: column.getBoundingClientRect().bottom,
      footTop: f.top, footH: parseFloat(getComputedStyle(column).getPropertyValue("--editor-foot-h")), measured: foot.offsetHeight,
      pad: parseFloat(getComputedStyle(view.contentDOM).paddingBottom), caretBottom: caret?.bottom ?? null, hit: hit?.id || hit?.tagName,
    };
    ed.setCode(before);
    return out;
  });
  // past the column's end by a whole pixel at least: a blur is cut to whole ones, and the column ends between two
  check(`${where}: the editor's foot floats over the code's last lines, to their very end`, r.position === "absolute" && r.footBottom - r.columnBottom >= 1 && r.footBottom - r.columnBottom <= 3,
    `${r.position}, foot ends at ${r.footBottom}, the column at ${r.columnBottom}`);
  check(`${where}: the code is padded by the foot's height, as measured`, r.footH === r.measured && r.pad === r.footH,
    `--editor-foot-h ${r.footH}, foot ${r.measured}, padding ${r.pad}`);
  check(`${where}: the last line, and the caret on it, scroll clear of the foot`, r.caretBottom !== null && r.caretBottom <= r.footTop + 0.5,
    `caret ends at ${r.caretBottom}, the foot starts at ${r.footTop}`);
  check(`${where}: a press in the foot's gaps is the foot's, which drags, and not the code's under it`, r.hit === "editor-foot", `under the pointer: ${r.hit}`);
};
// the dev server speaks https with a certificate it signed itself (scripts/serve.mjs): the browser is told to go on
const HTTPS = { ignoreHTTPSErrors: BASE.startsWith("https:") };

// CHECK_ENGINES=chromium (or webkit) runs one engine only. CHECK_CPU_THROTTLE=6 slows the app page's main thread
// six times in Chromium (the DevTools CPU throttle), to see what a slow machine does without loading this one.
const ENGINES = (process.env.CHECK_ENGINES ?? "chromium,webkit").split(",");
const CPU_THROTTLE = Number(process.env.CHECK_CPU_THROTTLE ?? 0);
// CHECK_ONLY=panes runs the panes' controls checks alone, CHECK_ONLY=docs the docs pane's (Insert dragged too),
// CHECK_ONLY=cards the instrument cards', CHECK_ONLY=server the lost server's, CHECK_ONLY=reopen a plugin's window's
// that reopens on a page of the site, CHECK_ONLY=corner the status bar's version, CHECK_ONLY=opening the plugin page's preview, CHECK_ONLY=tempo a plugin's tempo
// field when its host says the tempo, CHECK_ONLY=share a plugin's Save and Share links, CHECK_ONLY=hint a first
// visit's pointer to Help, CHECK_ONLY=brand Sonic Pi's icon and name on a phone, CHECK_ONLY=scope the main scope's
// resting out of sight and in silence, CHECK_ONLY=record Record's run of the code, CHECK_ONLY=history the plugin's History page in About,
// CHECK_ONLY=fonts the fonts, each once, CHECK_ONLY=indent end lined up with its block as it is typed, CHECK_ONLY=window the home page's Plugin card alone, CHECK_ONLY=home the home page's three cards, its demo on a phone and the headline's place on every page, CHECK_ONLY=learn the Learn page's ways in, CHECK_ONLY=prefs the preferences' tabs, CHECK_ONLY=height a phone's page when Safari has
// its height wrong, CHECK_ONLY=refused fills a phone's sample memory and plays a sample, CHECK_ONLY=growth counts DOM elements after filling the six logs, CHECK_ONLY=logs scrolls the logs and the cues back and to their end, and CHECK_ONLY=layout runs the layout
// checks below alone (the page at a zoomed-in laptop's width, a phone's and a wide window's), without the rest of the
// run.
const ONLY = process.env.CHECK_ONLY ?? "";
// The app's page in a context of its own, booted, its welcome card already seen.
const appPage = async (browser, opts) => {
  const ctx = await browser.newContext({ ...HTTPS, ...opts });
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage();
  const errors = [];
  ctx.setDefaultTimeout(HANG);   // its clicks, gotos and locators wait on the one hang guard
  pg.on("pageerror", (e) => errors.push(e.message));
  await pg.goto(BASE + "#app");
  await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
  return { ctx, pg, errors };
};
// A narrow page (a phone, or a laptop window zoomed in until it is as narrow) is one column, and loses nothing a wide
// one has: the toolbar keeps every button, the buffers are in the bar over the foot of the code, the metronome opens
// from the tempo in that row, and there is a scope for the scope button to switch.
const NARROW = [
  ["a zoomed-in laptop window", { viewport: { width: 600, height: 700 } }],
  ["a phone", devices["iPhone 15"]],
  ["a small phone", { ...devices["iPhone 15"], viewport: { width: 320, height: 568 } }],
];
const TOOLBAR = ["run", "stop", "record", "load", "share", "size-down", "size-up", "scope", "info", "help", "prefs", "zen"];
// A click on what should be there and shown: one that does not come by HANG leaves the page as it was, and the check
// after it says so by what it reads.
const tap = (pg, selector) => pg.click(selector).then(() => true, (e) => { timedOut(e); return false; });
// A completion list opened for the checks of how it looks and where it sits: the code put in the editor with the
// caret at its end, on the first line or (low) the last of thirty, and the list asked for as the trigger key asks
// (TriggerAutocomplete). No keys are typed: these checks are not about typing, and a typed key goes through the
// browser's keyboard and CodeMirror's wait after a key before a list is worked out. The checks about typing type
// their own keys. True when a list came up: the list worked out for the code, not one kept up (greyed, CodeMirror's
// cm-tooltip-autocomplete-disabled) while it is still being worked out. The chosen row's docs come in the same update
// as the list (CodeMirror adds them as it marks the row chosen, and completion/cm.js detailFor makes them at once).
// `before` is the code ahead of `code`.
const acOpen = async (pg, code, { low = false, before = low ? "\n".repeat(30) : "" } = {}) => {
  await pg.keyboard.press("Escape");
  await pg.evaluate((all) => {
    const ed = window.sonicPi.editor, v = ed.view;
    ed.setCode(all);
    v.dispatch({ selection: { anchor: all.length }, scrollIntoView: true });
    v.focus();
    ed.command("TriggerAutocomplete");
  }, before + code);
  return acListed(pg, code);
};
// True when the list is up for the code ending in `code`, and placed.
const acListed = async (pg, code) => {
  const listed = !!(await seen(pg, (code) => {
    const ed = window.sonicPi.editor, tip = ed.view.root.querySelector(".cm-tooltip-autocomplete");
    return ed.getCode().endsWith(code) && ed.completionStatus() === "active" && !!tip && !tip.classList.contains("cm-tooltip-autocomplete-disabled") && !!tip.querySelector("li[aria-selected]");
  }, code));
  // the caret scrolled to (low down, the editor scrolls) and the popup placed for where the code then is
  const rested = listed && await editorAtRest(pg);
  // A list that did not come says what the editor held and how far the completion got: a typed letter lost and a
  // list stuck being worked out both end as the same wait, and look the same in the popup read after it.
  if (!rested) {
    const held = await pg.evaluate(() => {
      const ed = window.sonicPi.editor, v = ed.view, tip = v.root.querySelector(".cm-tooltip-autocomplete");
      return { code: ed.getCode().slice(-60), caret: v.state.selection.main.head, length: v.state.doc.length, status: ed.completionStatus(), tip: !!tip, greyed: !!tip?.classList.contains("cm-tooltip-autocomplete-disabled"), chosen: !!tip?.querySelector("li[aria-selected]"), focused: v.hasFocus, composing: v.composing, measureScheduled: v.measureScheduled };
    });
    check(`the completion list came for the code typed, \`${code}\``, false, JSON.stringify({ gaveUp: listed ? "waiting for the editor to be at rest" : "waiting for the list", typed: code, ...held }));
  }
  return rested;
};
// The completion popup as it stands, its motion finished: the box, the list and its rows, the head (the List | Docs
// switch and the chosen word's summary), the docs, and the room it is in.
const acLook = (pg) => pg.evaluate(() => {
  const view = window.sonicPi.editor.view, tip = view.root.querySelector(".cm-tooltip-autocomplete");
  if (!tip) return null;
  for (const a of tip.getAnimations({ subtree: true })) a.finish();
  const rect = (el) => { if (!el || getComputedStyle(el).display === "none") return null; const r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0 ? { top: r.top, bottom: r.bottom, left: r.left, right: r.right, w: r.width, h: r.height } : null; };
  const probe = document.createElement("i");
  probe.style.background = "var(--HighlightedBackground)";
  document.body.append(probe);
  const accent = getComputedStyle(probe).backgroundColor;
  probe.remove();
  const ul = tip.querySelector(":scope > ul"), lis = [...ul.children], u = rect(ul);
  const inList = (li) => { const r = li.getBoundingClientRect(); return r.bottom > u.top + 0.5 && r.top < u.bottom - 0.5; }, whole = (li) => { const r = li.getBoundingClientRect(); return r.top >= u.top - 0.5 && r.bottom <= u.bottom + 0.5; };
  const info = tip.querySelector(":scope > .cm-completionInfo"), title = tip.querySelector(".sp-ac-title"), paneTitle = info?.querySelector(".sp-cinfo-title");
  const line = (el) => { if (!el || !rect(el)) return null; const cs = getComputedStyle(el); return { says: el.textContent, italic: cs.fontStyle === "italic", oneLine: el.getBoundingClientRect().height < 1.7 * parseFloat(cs.fontSize), h: el.getBoundingClientRect().height }; };
  const usage = info?.querySelector(".sp-cinfo-usage pre");
  return {
    box: rect(tip), above: tip.classList.contains("cm-tooltip-above"), list: u, rows: lis.length, shown: u ? lis.filter(inList).length : 0, whole: u ? lis.filter(whole).length : 0, rowH: lis[0]?.getBoundingClientRect().height ?? 0,
    selected: lis.findIndex((li) => li.hasAttribute("aria-selected")), lit: lis.map((li, i) => (getComputedStyle(li).backgroundColor === accent ? i : -1)).filter((i) => i >= 0), labels: lis.slice(0, 8).map((li) => li.querySelector(".cm-completionLabel")?.textContent),
    titleBox: rect(title), sw: rect(tip.querySelector(".sp-ac-switch")), views: [...tip.querySelectorAll(".sp-ac-switch button")].map((b) => `${b.textContent}${b.getAttribute("aria-pressed") === "true" ? "*" : ""}`), title: line(title),
    info: rect(info), paneText: info?.textContent.slice(0, 160) ?? null, paneTitle: line(paneTitle), usage: rect(usage) ? { size: getComputedStyle(usage).fontSize, h: usage.getBoundingClientRect().height } : null, words: rect(info?.querySelector(".sp-cinfo-doc")) ? info.querySelector(".sp-cinfo-doc").textContent.trim().length : 0,
    buttons: [...(info?.querySelectorAll("button") ?? [])].filter((b) => rect(b)).map((b) => b.textContent),
    mount: ((r, bar) => r && { ...r, top: r.top + bar, h: r.h - bar })(rect(document.getElementById("editor-mount")), parseFloat(getComputedStyle(document.getElementById("editor-column")).getPropertyValue("--editor-top-h")) || 0),   // the code on show: under the toolbar over its top
    dock: rect(document.getElementById("input-dock")), vw: innerWidth, vh: innerHeight, focused: view.hasFocus,
  };
});
const near = (a, b, by = 1) => Math.abs(a - b) <= by;
const sameBox = (a, b, by = 1) => !!a && !!b && near(a.top, b.top, by) && near(a.left, b.left, by) && near(a.w, b.w, by) && near(a.h, b.h, by);
// The completion popup's looks and place, each size of page on a fake clock (clockOn): a list is asked for and the
// page's clock moved until it is up, so CodeMirror's waits (before a list is worked out, before one is shown, before
// a tooltip is measured again) take the same of the page's time on every run. Before the clock goes on, on the real
// one: the on-screen keyboard up where there is one, the engine booted (the last check here suspends its sound), and
// the completion's data fetched, by asking for a list where one is offered.
const completionPage = async (browser, opts) => {
  const { ctx, pg, errors } = await appPage(browser, opts);
  const touch = !!opts.hasTouch;
  if (touch) { await pg.evaluate(() => window.sonicPi.keyboard.open()); await pg.waitForSelector("#input-dock:not([hidden])", { timeout: HANG }).catch(timedOut); }
  await pg.evaluate(() => window.sonicPi.editor.setCode("sleep 0.1"));
  await tap(pg, "#btn-run");   // the engine boots at the first Run
  const booted = await seen(pg, () => window.sonicPi.engine?.audioContext?.state === "running", null).then(Boolean);
  await pg.evaluate(() => { const ed = window.sonicPi.editor, v = ed.view; ed.setCode("sample "); v.dispatch({ selection: { anchor: 7 } }); v.focus(); ed.command("TriggerAutocomplete"); });
  const data = await pg.waitForFunction(() => window.sonicPi.api.loaded, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  await pg.keyboard.press("Escape");
  await clockOn(pg);
  return { ctx, pg, errors, touch, booted, data };
};
// A line that ends its block goes out to the block's own depth as it is typed (typed-outdent.js), on a computer's keyboard, a
// phone's code keyboard and in a card; and Return moves out one left at the depth inside it. Return after a do writes its end,
// the caret between the two; an end typed takes that one's place.
const indentChecks = async (browser) => {
  const LOOP = "live_loop :foo do\n  sleep 1\nend";
  const open = async (options, page) => {
    const ctx = await browser.newContext({ ...HTTPS, ...options }), pg = await ctx.newPage();
    ctx.setDefaultTimeout(HANG);
    await pg.goto(BASE + page);
    await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
    return { ctx, pg };
  };
  const code = (pg) => pg.evaluate(() => window.sonicPi.editor.getCode());
  // the lines up to the last, there already, and the caret at the end
  const put = (pg, text) => pg.evaluate((text) => { const { view } = window.sonicPi.editor; view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text }, selection: { anchor: text.length } }); view.focus(); }, text);
  {
    const { ctx, pg } = await open({ viewport: { width: 1280, height: 800 } }, "code.html");
    await put(pg, "live_loop :foo do\n  sleep 1");
    await pg.keyboard.press("Enter");
    await pg.keyboard.type("end");
    const typed = await code(pg);
    await put(pg, "live_loop :foo do");
    await pg.keyboard.press("Enter");
    const written = await code(pg);
    await pg.keyboard.type("sleep 1");
    const between = await code(pg);
    await pg.keyboard.press("Enter");
    await pg.keyboard.type("end");
    const over = await code(pg);
    await put(pg, "live_loop :foo do");
    await pg.keyboard.press("Enter");
    await pg.keyboard.press("ControlOrMeta+z");
    const undone = await code(pg);
    check("Return after a do writes its end, the caret between the two, an end typed takes its place, and an undo takes it away", written === "live_loop :foo do\n  \nend" && between === LOOP && over === LOOP && undone === "live_loop :foo do\n  ", JSON.stringify({ written, between, over, undone }));
    await put(pg, "live_loop :foo do\n  sleep 1\n  end");
    await pg.keyboard.press("Enter");
    await pg.keyboard.type("4");
    const returned = await code(pg);
    check("end typed on a keyboard lines up with its live_loop, and Return lines up one that does not, the caret at the start of the new line", typed === LOOP && returned === `${LOOP}\n4`, JSON.stringify({ typed, returned }));
    await ctx.close();
  }
  {
    const { ctx, pg } = await open({ viewport: { width: 393, height: 760 }, isMobile: true, hasTouch: true }, "code.html");
    await pg.evaluate(() => window.sonicPi.keyboard.open());
    await put(pg, "live_loop :foo do");
    for (const key of ["{enter}", "p"]) await pg.tap(`#input-dock .hg-button[data-skbtn="${key}"]`);
    const between = await code(pg);
    check("Return after a do on a phone's code keyboard writes its end, and what is tapped next goes between the two", between === "live_loop :foo do\n  p\nend", JSON.stringify(between));
    await put(pg, "live_loop :foo do\n  sleep 1");
    for (const key of ["{enter}", "e", "n", "d"]) await pg.tap(`#input-dock .hg-button[data-skbtn="${key}"]`);
    const typed = await code(pg);
    check("end tapped on a phone's code keyboard lines up with its live_loop", typed === LOOP, JSON.stringify(typed));
    await ctx.close();
  }
  {
    const { ctx, pg } = await open({ viewport: { width: 1280, height: 900 } }, "examples.html");
    const card = pg.locator(".qs-card.flip-front");
    await card.getByRole("button", { name: "Edit", exact: true }).click();
    await pg.waitForFunction(() => { let a = document.activeElement; while (a?.shadowRoot?.activeElement) a = a.shadowRoot.activeElement; return a?.classList.contains("cm-content"); }, null, { timeout: HANG }).catch(timedOut);
    await pg.keyboard.press("ControlOrMeta+a");
    await pg.keyboard.type("live_loop :foo do");
    await pg.keyboard.press("Enter");
    await pg.keyboard.type("sleep 1");
    await pg.keyboard.press("Enter");
    await pg.keyboard.type("end");
    const typed = await card.locator(".cm-content > .cm-line").evaluateAll((lines) => lines.map((l) => l.textContent).join("\n"));
    check("end typed in a card lines up with its live_loop", typed === LOOP, JSON.stringify(typed));
    await ctx.close();
  }
};
const completionChecks = async (browser) => {
  for (const [where, opts] of NARROW) {
    const { ctx, pg, errors, touch, booted, data } = await completionPage(browser, opts);
    check(`${where}: the completion's data is fetched when a list is first asked for`, data, `loaded ${data}`);
    // The completion popup where there is little room: a list of five whole rows as wide as its words, and under it a
    // foot with the chosen word's summary and, at its far end, a List | Docs switch. It never covers the code with
    // docs unasked. Docs shows the chosen word's docs in the list's place, the box the same size and the switch where
    // it was; List brings the list back, and the trigger key (⌃Space) switches the two as well.
    // On a touch screen, with the code keyboard up, as it is typed with.
    for (const [what, code, low] of [["a function, the caret on the first line", "use_", false], ["a function, the caret low down", "use_", true], ["a sample", "sample :bd_", false]]) {
      const listed = await acOpen(pg, code, { low });
      const list = await acLook(pg);
      // on a touch screen the keyboard is up (a dock that never came is a failure, not a popup clear of it)
      const inRoom = (l) => !!l?.box && l.box.left >= -0.5 && l.box.right <= l.vw + 0.5 && l.box.top >= l.mount.top - 0.5 && l.box.bottom <= l.mount.bottom + 0.5 && (!touch || !!l.dock) && (!l.dock || l.box.bottom <= l.dock.top + 0.5);
      const five = !!list?.list && list.rows >= 6 && list.shown === 5 && list.whole === 5 && near(list.list.h, 5 * list.rowH, 1.5);
      const footed = !!list?.titleBox && !!list.sw && !!list.list && list.titleBox.top >= list.list.bottom - 0.5 && list.sw.top >= list.list.bottom - 0.5 && list.titleBox.right <= list.sw.left + 0.5 && near(list.sw.right, list.box.right, 8)
        && list.views.join(" ") === "List* Docs" && !!list.title && list.title.says.length > 3 && list.title.italic && list.title.oneLine && /^[^A-Z]/.test(list.title.says);
      const playable = code.startsWith("sample") ? list?.buttons.some((b) => /Play/.test(b)) : list?.buttons.length === 0;   // a sample's Play stays with the list: each can be heard without leaving it
      check(`${where}, the completion list for ${what}: five whole rows as wide as its words, under them the word's summary on one line and a List | Docs switch at the far end, no docs over the code, inside the editor${touch ? " and off the keyboard" : ""}`,
        listed && five && footed && inRoom(list) && list.words === 0 && !list.paneTitle && playable && list.box.w <= Math.min(list.vw, 420) && list.above === low,
        JSON.stringify({ listed, five, footed, inRoom: inRoom(list), playable, list }));
      // the switch's tip is the app's own hover popup (tooltip.js), its key as the shortcut chip
      await pg.hover('.cm-tooltip-autocomplete .sp-ac-switch [data-view="docs"]');
      const tipped = await seen(pg, () => { const t = document.querySelector(".sp-tip"); return !!t && !t.hidden && /Space/.test(t.querySelector(".sp-tip-chip")?.textContent ?? "") && t.textContent; }, null);
      await tap(pg, '.cm-tooltip-autocomplete .sp-ac-switch [data-view="docs"]');
      await twoFrames(pg);
      const docs = await acLook(pg);
      await tap(pg, '.cm-tooltip-autocomplete .sp-ac-switch [data-view="list"]');
      await twoFrames(pg);
      const back = await acLook(pg);
      const viewNow = () => pg.evaluate(() => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete")?.classList.contains("sp-ac-docs") ?? null);
      await pg.keyboard.press("Control+Space"); await twoFrames(pg);
      const keyed = await viewNow();
      await pg.keyboard.press("Control+Space"); await twoFrames(pg);
      const unkeyed = await viewNow();
      check(`${where}, the completion list for ${what}: Docs shows the word's docs in the list's place, the box as tall and where it was, the switch where it was and the editor still typed in; List brings the list back as it was; ⌃Space switches them too, and the switch's hover popup is the app's own, with ⌃Space`,
        !!docs?.sw && !!list?.sw && sameBox(docs.sw, list.sw, 0.5) && near(docs.box.top, list.box.top, 0.5) && near(docs.box.h, list.box.h, 0.5) && near(docs.box.left, list.box.left, 0.5) && docs.views.join(" ") === "List Docs*" && !docs.list && !!docs.info && docs.words > 20 && inRoom(docs) && docs.focused && docs.title?.says === list.title?.says
          && !!back?.sw && sameBox(back.sw, list.sw, 0.5) && back.views.join(" ") === "List* Docs" && sameBox(back.box, list.box) && sameBox(back.list, list.list) && back.words === 0 && back.focused && keyed === true && unkeyed === false && !!tipped,
        JSON.stringify({ list: { sw: list?.sw, box: list?.box }, docs: docs && { sw: docs.sw, box: docs.box, views: docs.views, list: !!docs.list, words: docs.words, inRoom: inRoom(docs), focused: docs.focused, title: docs.title?.says }, back: back && { sw: back.sw, box: back.box, views: back.views, words: back.words }, keyed, unkeyed, tipped }));
      await pg.keyboard.press("Escape");
    }
    // Typed at a person's pace, key by key, the list goes on being worked out between keys ("pending"), the popup
    // up all the while: it keeps one foot, and its summary is the chosen word's, in lower case ("a loop", not "A loop").
    // A person's pace is each key once the list for the keys before it has been worked out (CodeMirror does it a
    // moment after a key, its typing delay): from the second key on, each comes with the popup up and sends it back to
    // "pending". The key's own change makes the completion pending, so the code saying the key means the status read
    // with it is that key's.
    {
      await pg.keyboard.press("Escape");
      await pg.evaluate(() => { const ed = window.sonicPi.editor, v = ed.view; ed.setCode(""); v.focus(); });
      let keys = "";
      for (const k of "live_") {
        keys += k;
        await pg.keyboard.type(k);
        await seen(pg, (keys) => { const ed = window.sonicPi.editor; return ed.getCode() === keys && ed.completionStatus() !== "pending"; }, keys);
      }
      await seen(pg, () => !!window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete li[aria-selected]"));
      await twoFrames(pg);
      const typed = await pg.evaluate(() => { const tip = window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete"); return { feet: tip?.querySelectorAll(".sp-ac-foot").length ?? 0, titles: [...(tip?.querySelectorAll(".sp-ac-title") ?? [])].map((t) => t.textContent), chosen: tip?.querySelector("li[aria-selected] .cm-completionLabel")?.textContent }; });
      // a name in a summary keeps its capitals: only the first word is lower-cased
      await pg.keyboard.press("Escape");
      await pg.evaluate(() => { const ed = window.sonicPi.editor, v = ed.view; ed.setCode(""); v.focus(); });
      await pg.keyboard.type("link");
      await seen(pg, () => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete li[aria-selected] .cm-completionLabel")?.textContent === "link", null);
      await twoFrames(pg);
      const named = await pg.evaluate(() => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete .sp-ac-title")?.textContent ?? null);
      check(`${where}, the completion list typed key by key: one foot, its summary the chosen word's in lower case but for the names in it`,
        typed.feet === 1 && typed.chosen === "live_loop" && /^a loop/.test(typed.titles[0] ?? "") && /^use Ableton Link/.test(named ?? ""), JSON.stringify({ ...typed, named }));
      await pg.keyboard.press("Escape");
    }
    if (touch) await pg.evaluate(() => window.sonicPi.keyboard.close());
    // the editor's popups stay under the card that asks for a tap to resume the sound, as they do under a dialog
    const listed = await acOpen(pg, "sample :bd_");
    if (booted) await pg.evaluate(() => window.sonicPi.engine.audioContext.suspend());
    // the card comes as SuperSonic tells the page its audio context was suspended (main.js audioLost)
    const asked = booted && !!(await seen(pg, () => !document.getElementById("resume-overlay").hidden));
    const tipShown = () => pg.evaluate(() => { const t = window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete"); return !!t && getComputedStyle(t).display !== "none"; });
    const under = await tipShown();
    if (asked) await tap(pg, "#resume-go");
    await seen(pg, () => document.getElementById("resume-overlay").hidden, null);
    const after = await tipShown();
    check(`${where}: the completion list is hidden while the card asks for a tap to resume the sound, and back after it`, booted && listed && asked && !under && after, JSON.stringify({ booted, listed, asked, under, after }));
    await pg.keyboard.press("Escape");
    check(`${where}, the completion popup: no uncaught errors on the page`, errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
  {
    const { ctx, pg, errors, data } = await completionPage(browser, { viewport: { width: 1440, height: 900 } });
    check("a wide page: the completion's data is fetched when a list is first asked for", data, `loaded ${data}`);
    // The completion popup with room: the word's docs beside the list as one box, the same box for every row of a
    // list (its place, its size, the docs' title and usage each one line, the usage one size whatever its length),
    // no taller than half the window and its docs no wider than 45% of the editor, the list whole rows; no switch needed.
    {
      const walk = async (code, n) => {
        const listed = await acOpen(pg, code), looks = [await acLook(pg)];
        for (let i = 1; i < n; i++) { await pg.keyboard.press("ArrowDown"); await seen(pg, (i) => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete > ul")?.children[i]?.hasAttribute("aria-selected"), i); await twoFrames(pg); await twoFrames(pg); looks.push(await acLook(pg)); }
        return { listed, looks };
      };
      const fns = await walk("play", 4), samples = await walk("sample :bd_", 6);
      const all = [...fns.looks, ...samples.looks];
      const beside = (l) => !!l?.info && !!l.box && (near(l.info.left, l.box.right, 3) || near(l.info.right, l.box.left, 3)) && near(l.info.top, l.box.top, 3) && near(l.info.bottom, l.box.bottom, 3);
      const bounded = (l) => !!l?.box && l.box.h <= l.vh / 2 + 1 && l.info.w <= 0.45 * l.mount.w + 1 && l.info.w <= 481 && l.shown === l.whole && l.box.top >= l.mount.top && l.info.right <= l.vw;
      const steady = (looks) => looks.every((l) => sameBox(l?.box, looks[0]?.box, 0.5) && sameBox(l?.info, looks[0]?.info, 0.5));
      const oneLine = (l) => !!l?.paneTitle && l.paneTitle.oneLine && l.paneTitle.italic && /^[^A-Z]/.test(l.paneTitle.says);
      const usages = [...new Set(fns.looks.map((l) => l?.usage && `${l.usage.size} ${Math.round(l.usage.h)}`))];
      check("a wide page: the docs stand beside the completion list as one box, the same for every row (place, size, a one-line title and usage of one size), no taller than half the window, the docs no wider than 45% of the editor, with no switch",
        fns.listed && samples.listed && all.every((l) => beside(l) && bounded(l) && oneLine(l) && !l.head) && steady(fns.looks) && steady(samples.looks) && usages.length === 1 && !!fns.looks[0]?.usage && new Set(all.map((l) => l.paneText)).size === all.length,
        JSON.stringify({ beside: all.map(beside), bounded: all.map(bounded), oneLine: all.map(oneLine), heads: all.filter((l) => l?.head).length, steady: [steady(fns.looks), steady(samples.looks)], usages, box: all[0]?.box, info: all[0]?.info, mount: all[0]?.mount, titles: all.map((l) => l?.paneTitle?.says) }));
      // The docs' outer bottom corner is a grip. Dragged, the docs' width and the box's height follow it: the box in
      // whole rows, still one box with the docs beside the list, no taller than half the window and the docs no wider
      // than 60% of the editor, the code keeping the keys. The size is kept for the next popup and the next visit; a double
      // click on the grip gives the popup back the size it works out for itself.
      {
        const cornerOf = (l) => ({ x: l.info.left >= l.box.right - 3 ? l.info.right - 4 : l.info.left + 4, y: l.info.bottom - 4, out: l.info.left >= l.box.right - 3 ? 1 : -1 });
        const drag = async (l, dx, dy) => { const c = cornerOf(l); await pg.mouse.move(c.x, c.y); await pg.mouse.down(); await pg.mouse.move(c.x + c.out * dx, c.y + dy, { steps: 8 }); await pg.mouse.up(); await twoFrames(pg); await twoFrames(pg); return acLook(pg); };
        const own = (await walk("play", 1)).looks[0];
        const cursor = await pg.evaluate(({ x, y }) => { const at = window.sonicPi.editor.view.root.elementFromPoint(x, y); return at ? getComputedStyle(at.closest(".cm-completionInfo") ?? at).cursor : null; }, await (async () => { const c = cornerOf(own); await pg.mouse.move(c.x - 1, c.y - 1); await pg.mouse.move(c.x, c.y); await twoFrames(pg); return c; })());
        const dragged = await drag(own, 90, -70);
        const kept = () => pg.evaluate(() => localStorage.getItem("sp-ac-size"));
        const stored = await kept();
        const again = (await walk("play", 3)).looks;
        const huge = await drag(again[2], 3000, 3000);
        const c = cornerOf(huge); await pg.mouse.dblclick(c.x, c.y); await twoFrames(pg); await twoFrames(pg);
        const reset = await acLook(pg), forgotten = await kept();
        const rowsOf = (l) => l.box.h / l.rowH;
        check("a wide page: the docs' corner drags the completion popup to a size (whole rows, one box, half the window at most, the docs 60% of the editor at most), which is kept; a double click there gives it back its own",
          /resize/.test(cursor ?? "") && !!dragged && near(dragged.info.w, own.info.w + 90, 2) && dragged.box.h < own.box.h - 30 && near(dragged.box.h % dragged.rowH, 0, 3) && beside(dragged) && dragged.focused && dragged.selected === own.selected
            && !!stored && again.every((l) => sameBox(l.box, dragged.box, 1) && near(l.info.w, dragged.info.w, 1) && beside(l))
            && beside(huge) && huge.box.h <= huge.vh / 2 + 1 && huge.box.h > dragged.box.h && huge.info.w <= 0.6 * huge.mount.w + 1 && huge.info.w > dragged.info.w && huge.info.right <= huge.vw
            && sameBox(reset.box, own.box, 1) && near(reset.info.w, own.info.w, 1) && forgotten == null,
          JSON.stringify({ cursor, own: { box: own.box, info: own.info, rowH: own.rowH }, dragged: dragged && { box: dragged.box, info: dragged.info, beside: beside(dragged), focused: dragged.focused }, stored, again: again.map((l) => [l.box.h, l.info.w]), huge: { h: huge.box.h, w: huge.info.w, half: huge.vh / 2, most: 0.6 * huge.mount.w }, reset: { box: reset.box, w: reset.info.w }, forgotten }));
      }
      // A panel open under the code leaves the editor short (under 440px here) but still wide: the docs stand beside
      // the list as they do over a tall editor, the box no taller than half the window (Sam, 13 Dec 2026: "odd that this
      // is deemed too big to show the docs in the autocomplete by default")
      {
        if (!(await pg.evaluate(() => !!document.body.dataset.drawer))) { await tap(pg, "#btn-help"); await settled(pg); }
        const short = (await walk("play", 1)).looks[0];
        const shape = await pg.evaluate(() => window.sonicPi.editor.view.dom.dataset.ac);
        check("a wide page, a panel open under the code: the completion docs still stand beside the list, no taller than half the window",
          shape === "roomy" && !!short && short.mount.h < 440 && beside(short) && bounded(short) && !short.head,
          JSON.stringify({ shape, box: short?.box, info: short?.info, mount: short?.mount, vh: short?.vh, head: !!short?.head }));
        await pg.keyboard.press("Escape");
        if (await pg.evaluate(() => !!document.body.dataset.drawer)) { await tap(pg, "#btn-help"); await settled(pg); }
      }
      // The docs of a one or two row list never cover the caret's line (Sam, 14 Dec 2026: "the autocomplete hides my
      // cursor"). Three cases, typing `cutoff` for a supersaw:
      //   - low down, key by key: CodeMirror moves the six row list for `c` over the line and keeps it there as it
      //     narrows, so the docs go over the list;
      //   - higher up, key by key: the list stays under the line, so the docs go under the list;
      //   - near the bottom, the list opened at the last key: one row under the line with no room beneath it, so the
      //     docs go over the line, apart from the list.
      // After each key the popup comes to rest, its docs placed once: cm.js once took the box's scale from its own
      // fractional width against its whole-pixel offsetWidth, which flipped between just over and just under 1, and
      // the popup was placed again and again for as long as it was up.
      {
        const placed = () => pg.evaluate(() => {
          const view = window.sonicPi.editor.view, tip = view.root.querySelector(".cm-tooltip-autocomplete"), info = tip?.querySelector(":scope > .cm-completionInfo");
          if (!tip || !info) return null;
          for (const a of tip.getAnimations({ subtree: true })) a.finish();
          const c = view.coordsAtPos(view.state.selection.main.head), d = info.getBoundingClientRect();
          return { rows: tip.querySelectorAll(":scope > ul > li").length, above: tip.classList.contains("cm-tooltip-above"), caret: { top: c.top, bottom: c.bottom, left: c.left }, info: { top: d.top, bottom: d.bottom, left: d.left, right: d.right, h: d.height }, vh: innerHeight };
        });
        // the docs on the caret's line, at or right of the caret, where the typing goes
        const covers = (p) => p.info.top < p.caret.bottom - 0.5 && p.info.bottom > p.caret.top + 0.5 && p.info.right > p.caret.left;
        const keyByKey = async (lines) => {
          const steps = [];
          let typed = "c";
          await acOpen(pg, typed, { before: `use_synth :supersaw\n${"\n".repeat(lines)}play 60, ` });
          for (const ch of "utoff") {
            await pg.keyboard.type(ch);
            typed += ch;
            if (await acListed(pg, typed)) steps.push({ typed, ...(await placed()) });
          }
          return steps;
        };
        const low = await keyByKey(15), high = await keyByKey(12);
        await acOpen(pg, "f", { before: `use_synth :supersaw\n${"\n".repeat(19)}play 60, cutof` });
        const bottom = await placed();
        const short = [...low, ...high, bottom].filter((p) => p?.rows <= 2);
        const fine = (p) => !covers(p) && p.info.h >= 100 && p.info.top >= -0.5 && p.info.bottom <= p.vh + 0.5;
        check("a wide page: the docs of a completion list of a row or two never cover the caret's line, whether the list is over the line, under it, or under it with no room beneath, and the popup comes to rest after every key",
          low.length === 5 && high.length === 5 && low.some((p) => p.above && p.rows <= 2) && high.some((p) => !p.above && p.rows <= 2) && !!bottom && !bottom.above && bottom.rows <= 2 && bottom.info.bottom <= bottom.caret.top + 0.5
            && short.length >= 3 && short.every(fine),
          JSON.stringify({ low: low.map((p) => [p.typed, p.rows, p.above, covers(p), Math.round(p.info.h)]), high: high.map((p) => [p.typed, p.rows, p.above, covers(p), Math.round(p.info.h)]), bottom: bottom && { rows: bottom.rows, above: bottom.above, caret: bottom.caret, info: bottom.info } }));
        await pg.keyboard.press("Escape");
      }
      // One highlight, the pointer's or the keys', whichever moved last. A row the pointer moves onto is lit, alone,
      // and its docs follow; an arrow key moves the highlight from there, the pointer ignored until it moves again; a
      // list that opens under a resting pointer is as if the pointer were not there; Return takes the lit row.
      // a row's centre in whole pixels, so a mousemove sent there in the page (below) is where the pointer is, exactly
      const rowAt = (i) => pg.evaluate((i) => { const r = window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete > ul").children[i].getBoundingClientRect(); return { x: Math.round(r.left + r.width / 2), y: Math.round(r.top + r.height / 2) }; }, i);
      // a pointed row's selection, and its docs, follow a moment after the pointer stops on it (completion/cm.js INTENT)
      const selectedIs = (i) => seen(pg, (i) => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete > ul")?.children[i]?.hasAttribute("aria-selected"), i).then(Boolean);
      await pg.mouse.move(5, 5);
      await acOpen(pg, "sample :bd_");
      const unpointed = await acLook(pg);
      const at3 = await rowAt(3);
      await pg.mouse.move(at3.x - 3, at3.y - 2);
      await pg.mouse.move(at3.x, at3.y);
      const pointed = await acLook(pg);
      const followed = await selectedIs(3);
      await twoFrames(pg);
      const docsOf3 = await acLook(pg);
      await pg.keyboard.press("ArrowDown");
      const keyed = await selectedIs(4);
      const afterKey = await acLook(pg);
      await acOpen(pg, "sample :bd_");   // a new list, the pointer where it was: over a row, and still
      // What a browser sends when what lies under a pointer that has not moved changes (a list opening there): a
      // mousemove where the pointer already is. Sent here rather than waited for, as when the browser sends its own
      // is its own affair. The popup takes it for no move (completion/cm.js moved: the pointer where it last was), and
      // only a row it points at is ever followed (point marks the row .sp-ac-point at once, then starts the wait), so
      // what is lit straight after is what stays.
      const restPointed = await pg.evaluate(({ x, y }) => {
        const root = window.sonicPi.editor.view.root;
        root.elementFromPoint(x, y)?.dispatchEvent(new MouseEvent("mousemove", { bubbles: true, composed: true, clientX: x, clientY: y }));
        return !!root.querySelector(".sp-ac-point");
      }, at3);
      const resting = await acLook(pg);
      const at2 = await rowAt(2);
      await pg.mouse.move(at2.x - 3, at2.y - 2);
      await pg.mouse.move(at2.x, at2.y);
      // Return once the pointed row is followed: CodeMirror takes no row in a list's first 75 ms (Return is a new line
      // then), and the follow comes a little later than that after a move made once the list was up
      const followed2 = await selectedIs(2);
      await pg.keyboard.press("Enter");
      const took = await pg.evaluate(() => window.sonicPi.editor.getCode().trim());
      check("a wide page: a completion row the pointer moves onto is the one lit row and its docs follow; an arrow key moves the highlight on from it; a list opening under a resting pointer keeps its first row; Return takes the lit row",
        unpointed?.lit.join() === "0" && pointed?.lit.join() === "3" && followed && docsOf3?.lit.join() === "3" && !!docsOf3.paneText && docsOf3.paneText !== unpointed.paneText
          && keyed && afterKey?.lit.join() === "4" && !restPointed && resting?.selected === 0 && resting.lit.join() === "0" && followed2 && took === `sample ${resting.labels[2]}`,
        JSON.stringify({ pointed: pointed && { lit: pointed.lit, selected: pointed.selected }, followed, docsOf3: docsOf3 && { lit: docsOf3.lit, title: docsOf3.paneTitle?.says }, keyed, afterKey: afterKey?.lit, restPointed, resting: resting && { selected: resting.selected, lit: resting.lit }, followed2, took, want: resting && `sample ${resting.labels[2]}` }));
    }
    check("a wide page, the completion popup: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
};
const layoutChecks = async (browser) => {
  for (const [where, opts] of NARROW) {
    const { ctx, pg, errors } = await appPage(browser, opts);
    // every button of a wide page's toolbar, whole and inside the row, all one size; a gap between save and code size
    const bar = await pg.evaluate((ids) => {
      const tb = document.getElementById("toolbar"), box = tb.getBoundingClientRect();
      // but a button this browser has no use for, which the page takes away itself (an iPhone has no full screen: main.js)
      const buttons = ids.filter((id) => !document.getElementById(`btn-${id}`).hidden).map((id) => { const b = document.getElementById(`btn-${id}`), r = b.getBoundingClientRect(); return { id, shown: getComputedStyle(b).display !== "none" && r.width > 0, left: r.left, right: r.right, w: r.width, h: r.height }; });
      return { left: box.left, right: box.right, scrolls: tb.scrollWidth > tb.clientWidth + 1, buttons };
    }, TOOLBAR);
    const by = Object.fromEntries(bar.buttons.map((b) => [b.id, b]));
    const hidden = bar.buttons.filter((b) => !b.shown).map((b) => b.id), outside = bar.buttons.filter((b) => b.shown && (b.left < bar.left - 0.5 || b.right > bar.right + 0.5)).map((b) => b.id);
    const sizes = [...new Set(bar.buttons.filter((b) => b.shown).flatMap((b) => [Math.round(b.w), Math.round(b.h)]))];
    check(`${where}: the toolbar has every button a wide page has, each whole inside the row and one size, with a gap between save and code size`,
      bar.buttons.length >= TOOLBAR.length - 1 && hidden.length === 0 && outside.length === 0 && !bar.scrolls && sizes.length === 1 && sizes[0] >= 20 && sizes[0] <= 38 && by["size-down"].left - by.share.right >= 5,
      JSON.stringify({ hidden, outside, scrolls: bar.scrolls, sizes, gap: Math.round(by["size-down"].left - by.share.right) }));
    // the buffers: the bar over the foot of the code, as on a wide page (it had a row of its own here until 23 December
    // 2026), the code padded by its height, so its last line scrolls clear, with a panel open (the editor short) as without
    for (const panel of [false, true]) {
      if (panel !== await pg.evaluate(() => !!document.body.dataset.drawer)) { await tap(pg, "#btn-help"); await settled(pg); }
      const foot = await pg.evaluate(async () => {
        const ed = window.sonicPi.editor, view = ed.view, before = view.state.doc.toString();
        ed.setCode(Array.from({ length: 150 }, (_, i) => `# line ${i + 1}`).join("\n"));
        view.dispatch({ selection: { anchor: view.state.doc.length }, scrollIntoView: true });
        await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
        const f = document.getElementById("editor-foot").getBoundingClientRect(), m = document.getElementById("editor-mount").getBoundingClientRect(), caret = view.coordsAtPos(view.state.doc.length);
        const out = { position: getComputedStyle(document.getElementById("editor-foot")).position, footTop: f.top, footBottom: f.bottom, footH: f.height, frost: getComputedStyle(document.getElementById("editor-foot"), "::before").display !== "none", codeBottom: m.bottom, caretBottom: caret?.bottom ?? null, pad: parseFloat(getComputedStyle(view.contentDOM).paddingBottom) };
        ed.setCode(before);
        return out;
      });
      check(`${where}${panel ? ", a panel open" : ""}: the buffers are in the frosted bar over the foot of the code, and the code's last line scrolls clear of it`,
        foot.position === "absolute" && foot.frost && foot.footH >= 40 && Math.abs(foot.footBottom - foot.codeBottom) <= 2.5 && foot.caretBottom !== null && foot.caretBottom <= foot.footTop + 0.5 && Math.abs(foot.pad - foot.footH) <= 1, JSON.stringify(foot));
    }
    // under the buffers, the divider over an open pane is in their sheet of frost, and a narrow page's metronome strip
    // with it: each a plain grey of its own, the code's colours in the frost stopped dead at it (Sam, 23 Dec 2026)
    if (!await pg.evaluate(() => !!document.body.dataset.drawer)) { await tap(pg, "#btn-help"); await settled(pg); }
    {
      const sheet = () => pg.evaluate(() => {
        const r = (id) => document.getElementById(id).getBoundingClientRect(), clear = (el) => getComputedStyle(el).backgroundColor === "rgba(0, 0, 0, 0)", metro = document.querySelector("#editor-column > #link-section"), shown = !!metro?.offsetHeight;
        return { past: Math.round((r("editor-foot").bottom - r("drawer-divider").bottom) * 10) / 10, buffers: r("buffer-tabs").bottom <= (shown ? metro : document.getElementById("drawer-divider")).getBoundingClientRect().top + 2, clear: clear(document.getElementById("drawer-divider")) && (!shown || clear(metro)) };
      });
      const sheets = [await sheet()];
      if (await pg.locator("#buffer-tabs .metro-toggle").isVisible()) { await tap(pg, "#buffer-tabs .metro-toggle"); await twoFrames(pg); sheets.push(await sheet()); await tap(pg, "#buffer-tabs .metro-toggle"); }
      check(`${where}, a panel open: the buffers' frost goes on down behind the divider over it, and the metronome's strip where that is under the code`, sheets.every((s) => Math.abs(s.past) <= 0.5 && s.buffers && s.clear), JSON.stringify(sheets));
    }
    // two taps on the status line put the panel away and bring it back, the pointer in one place throughout: once it was
    // open the line took no taps (Sam, 23 Dec 2026)
    {
      if (!await pg.evaluate(() => !!document.body.dataset.drawer)) { await tap(pg, "#btn-help"); await settled(pg); }
      const at = await pg.evaluate(() => { const r = document.querySelector("#statusbar .spacer").getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2, y2: document.getElementById("statusbar").getBoundingClientRect().top + document.getElementById("statusbar").offsetHeight / 2 }; });
      const open = () => pg.evaluate(() => !!document.body.dataset.drawer), seen = [await open()];
      await pg.mouse.move(at.x, at.y2);
      for (let i = 0; i < 4; i++) { await pg.mouse.dblclick(at.x, at.y2); await settled(pg); seen.push(await open()); }
      check(`${where}: two taps on the status line put the panel away and bring it back, over and over, the pointer never moved`, seen.join() === "true,false,true,false,true", seen.join());
    }
    if (await pg.evaluate(() => !!document.body.dataset.drawer)) { await tap(pg, "#btn-help"); await settled(pg); }
    // the toggle in the buffers' row, named for the strip it shows, the metronome, drive and volume, with no words of
    // its own, its face the strip's Level meter in small (eight cells across, read along its top row); a tap shows the
    // strip under the code, where a new tempo can be set, and hides it
    const metro = () => pg.evaluate(() => {
      const rect = (el) => { const r = el?.getBoundingClientRect(); return r && r.width > 0 && r.height > 0 ? { top: r.top, bottom: r.bottom, left: r.left, right: r.right } : null; };
      const chip = document.querySelector("#buffer-tabs .metro-toggle"), face = chip?.querySelector("canvas");
      const cells = (() => {
        if (!face?.width) return null;
        const row = face.getContext("2d").getImageData(0, Math.floor(face.height * 0.2), face.width, 1).data;
        let n = 0, on = false;
        for (let i = 3; i < row.length; i += 4) { if (row[i] > 0 && !on) n++; on = row[i] > 0; }
        return n;
      })();
      return { chip: rect(chip), cells, says: chip?.textContent.trim() ?? null, name: chip?.getAttribute("aria-label") ?? null, heading: document.querySelector("#link-section .pane-head span")?.textContent ?? null, pressed: chip?.getAttribute("aria-pressed") ?? null, field: document.getElementById("lk-bpm").value, strip: rect(document.getElementById("link-section")), bpm: rect(document.getElementById("lk-bpm")),
        rows: [["lk-tap", "lk-bpm", "lk-levels"], ["lk-warp-slider", "lk-warp", "lk-drive"]].map((row) => row.map((id) => rect(document.getElementById(id)))),
        buffers: rect(document.getElementById("buffer-tabs")), column: rect(document.getElementById("editor-column")), vw: innerWidth };
    });
    const shut = await metro();
    if (shut.chip) await tap(pg, "#buffer-tabs .metro-toggle");
    if (await pg.locator("#lk-more").isVisible()) await pg.click("#lk-more");   // beside the code, the second row is behind its arrow
    const open = await metro();
    // every control at once, in two rows on the same columns (a second button for the second row was one too many: Sam, 23 December 2026)
    const [tops, unders] = open.rows, level = (a, b) => Math.abs(a - b) <= 0.5;
    check(`${where}: the meter's button shows the tempo, volume, time warp and Drive together, in two rows whose edges line up`,
      [...tops, ...unders].every((r) => r && r.right - r.left > 30 && r.right <= open.vw) && [0, 1].every((i) => level(tops[i].left, unders[i].left) && level(tops[i].right, unders[i].right) && tops[i].right < tops[i + 1].left && unders[i].right < unders[i + 1].left) && level(tops[2].right, unders[2].right) && tops[0].bottom < unders[0].top,
      JSON.stringify({ rows: open.rows.map((row) => row.map((r) => r && [r.left, r.right, r.top, r.bottom])) }));
    if (open.bpm) { await pg.fill("#lk-bpm", "90"); await pg.keyboard.press("Enter"); }
    const set = await until(async () => { const m = await metro(); return m.field === "90 bpm" && m; }, pg) || await metro();
    if (set.chip) await tap(pg, "#buffer-tabs .metro-toggle");
    const again = await metro();
    check(`${where}: a toggle in the buffers' row, named for the metronome, drive and volume, its face a level meter, shows them under the code and hides them again`,
      !!shut.chip && !shut.says && shut.cells === 8 && !!shut.name && shut.name === shut.heading && shut.pressed === "false" && !shut.strip && shut.chip.right <= shut.vw + 0.5
        && !!open.strip && !!open.bpm && open.pressed === "true" && open.strip.top >= open.buffers.bottom - 2.5 && open.strip.bottom <= open.column.bottom + 0.5 && open.strip.right <= open.vw + 0.5
        && set.field === "90 bpm" && !again.strip && again.pressed === "false",
      JSON.stringify({ shut: { chip: !!shut.chip, cells: shut.cells, says: shut.says, name: shut.name, heading: shut.heading, strip: !!shut.strip }, open: { strip: open.strip, buffers: open.buffers?.bottom, pressed: open.pressed }, set: set.field, again: { strip: !!again.strip, pressed: again.pressed } }));
    // a scope for the scope button: in the top bar's spare room when the bar is folded, a strip over the code's top edge,
    // under the toolbar, when it is not (the toolbar keeps no room for it: its buttons are in its middle); the button turns it off and on; it is there only while it has sound to show, its room kept
    for (const folded of [true, false]) {
      if (folded !== await pg.evaluate(() => document.getElementById("site-nav").classList.contains("folded"))) { await tap(pg, "#site-nav .sn-close"); await settled(pg); }
      const scope = () => pg.evaluate(() => {
        const c = document.querySelector(".sn-scope"), r = c.getBoundingClientRect(), shown = getComputedStyle(c).display !== "none" && r.width > 0 && r.height > 0;
        const nav = document.getElementById("site-nav").getBoundingClientRect(), bar = document.getElementById("toolbar").getBoundingClientRect();
        const buttons = document.querySelector("#toolbar > button.tb-icon").getBoundingClientRect();
        // what else of the bar it lies over
        const over = [...document.querySelectorAll("#site-nav > :not(.sn-scope)")].filter((e) => { const o = e.getBoundingClientRect(); return o.width > 0 && o.height > 0 && o.left < r.right - 0.5 && r.left < o.right - 0.5 && o.top < r.bottom - 0.5 && r.top < o.bottom - 0.5; }).map((e) => e.className);
        for (const a of c.getAnimations()) a.finish();
        return { shown, w: r.width, h: r.height, inBar: r.top >= nav.top - 0.5 && r.bottom <= nav.bottom + 0.5, underToolbar: r.top >= bar.bottom - 0.5 && r.bottom <= bar.bottom + 20, centred: Math.abs(buttons.top + buttons.bottom - bar.top - bar.bottom) <= 2, over: shown ? over : [],
          opacity: getComputedStyle(c).opacity, fade: getComputedStyle(c).transitionDuration, on: document.getElementById("btn-scope").classList.contains("on"), vw: innerWidth };
      });
      const quiet = await scope();
      await pg.evaluate(() => { document.querySelector(".sn-scope").dataset.sound = "on"; });   // what a scope says of itself while it has sound (loopscope.js sayHeard)
      const loud = await scope();
      await pg.evaluate(() => { document.querySelector(".sn-scope").dataset.sound = "off"; });
      await tap(pg, "#btn-scope");
      const off = await scope();
      await tap(pg, "#btn-scope");
      const back = await scope();
      const placed = folded ? quiet.inBar && quiet.w >= 40 && quiet.over.length === 0 : quiet.underToolbar && quiet.centred && quiet.w >= 0.8 * quiet.vw;
      check(`${where}, the top bar ${folded ? "folded" : "unfolded"}: the scope is ${folded ? "in the bar's spare room" : "a strip under the toolbar"}, the scope button turns it off and on, and it fades away when nothing sounds, its room kept`,
        quiet.shown && placed && quiet.on && !off.shown && !off.on && back.shown && back.on
          && quiet.opacity === "0" && quiet.fade === "3s" && loud.opacity === "1" && loud.fade === "0.25s" && loud.h === quiet.h && loud.w === quiet.w,
        JSON.stringify({ quiet, loud: { opacity: loud.opacity, fade: loud.fade }, off: { shown: off.shown, on: off.on }, back: { shown: back.shown, on: back.on } }));
    }
    // the Info dialog's pages scroll down only: nothing in them is wider than the dialog, with every licence's text open.
    // A dialog that never opened fails (its hidden pages measure nothing, which would pass)
    await tap(pg, "#btn-info");
    const opened = await pg.waitForSelector("#about-overlay:not([hidden]) #info-page", { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    const wide = [];
    for (const key of opened ? await pg.evaluate(() => [...document.querySelectorAll("#about-overlay [data-info]")].map((b) => b.dataset.info)) : []) {
      // each page is fetched when first shown: waited for by the page's own section changing. One that never came
      // fails (the page before it would be measured again in its place)
      const showing = await pg.evaluate((key) => document.querySelector(`#about-overlay [data-info="${key}"]`).classList.contains("active"), key);
      if (!showing) {
        await pg.evaluate(() => { document.getElementById("info-page").firstElementChild.dataset.seen = "1"; });
        await tap(pg, `#about-overlay [data-info="${key}"]`);
        const loaded = await pg.waitForFunction(() => { const s = document.getElementById("info-page").firstElementChild; return !!s && !s.dataset.seen && s.querySelectorAll("*").length > 5; }, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
        if (!loaded) { wide.push({ key, loaded }); continue; }
      }
      const page = await pg.evaluate(() => {
        const p = document.getElementById("info-page"), box = p.getBoundingClientRect();
        for (const d of p.querySelectorAll("details")) d.open = true;
        // wider than the dialog, or its own words running out of it (which the dialog would cut off)
        const past = [...p.querySelectorAll("*")].filter((e) => { const r = e.getBoundingClientRect(); return r.width > 0 && !e.closest("svg") && (r.right > box.right + 1 || (e.clientWidth > 0 && e.scrollWidth > e.clientWidth + 1 && getComputedStyle(e).overflowX === "visible")); });
        return { elements: p.querySelectorAll("*").length, scrolls: p.scrollWidth > p.clientWidth + 1, overflowX: getComputedStyle(p).overflowX, past: past.slice(0, 3).map((e) => `${e.tagName.toLowerCase()} ${Math.round(e.getBoundingClientRect().right - box.right)}px`) };
      });
      // (not the page's scrollWidth: a link's glyph that pulses adds to it in WebKit, from inside, and nothing can be scrolled to there)
      if (page.elements < 5 || page.past.length || !["hidden", "clip"].includes(page.overflowX)) wide.push({ key, ...page });
    }
    check(`${where}: the Info dialog's pages scroll down only, every licence's text open`, opened && wide.length === 0, JSON.stringify({ opened, wide }));
    check(`${where}: no uncaught errors on the page`, errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
  // A wide page: the metronome stays in the side column with no toggle for it in the buffers' row, the top bar's scope faded
  // with nothing sounding (as every scope is: loopscope.js sayHeard), and the side column hides and comes back from a
  // grip on its divider, as the bottom panel does from its own.
  {
    const { ctx, pg, errors } = await appPage(browser, { viewport: { width: 1440, height: 900 } });
    const look = () => pg.evaluate(() => {
      const rect = (el) => { const r = el?.getBoundingClientRect(); return r && r.width > 0 && r.height > 0 ? { left: r.left, right: r.right, top: r.top, bottom: r.bottom } : null; };
      return { chip: rect(document.querySelector("#buffer-tabs .metro-toggle")), metro: rect(document.getElementById("link-section")), metroIn: document.getElementById("link-section").parentElement.id, side: rect(document.getElementById("sidebar")),
        editor: rect(document.getElementById("editor-column")), grip: rect(document.getElementById("side-grip")), divider: rect(document.getElementById("panel-divider")), main: rect(document.getElementById("main")), scopeOpacity: getComputedStyle(document.querySelector(".sn-scope")).opacity,
        pressed: document.getElementById("side-grip")?.getAttribute("aria-expanded") ?? null };
    });
    const onDivider = (l) => !!l.grip && !!l.divider && (l.grip.left + l.grip.right) / 2 >= l.divider.left - 1 && (l.grip.left + l.grip.right) / 2 <= l.divider.right + 1 && l.grip.right <= l.main.right + 1;
    const first = await look();
    check("a wide page: the metronome is in the side column, with no toggle for it in the buffers' row, and the top bar's scope faded with nothing sounding",
      !first.chip && !!first.metro && first.metroIn === "sidebar" && first.scopeOpacity === "0", JSON.stringify({ chip: first.chip, metro: !!first.metro, metroIn: first.metroIn, scopeOpacity: first.scopeOpacity }));
    if (first.grip) await tap(pg, "#side-grip");
    await settled(pg);
    const shut = await look();
    await pg.reload();
    await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
    const kept = await look();
    await tap(pg, "#btn-prefs");
    await settled(pg);
    const prefs = await pg.evaluate(() => { const r = document.getElementById("prefs-pane").getBoundingClientRect(); return r.width > 200 && r.height > 200; });
    await tap(pg, "#btn-prefs");
    await settled(pg);
    if (kept.grip) { await pg.focus("#side-grip"); await pg.keyboard.press("Enter"); }
    await settled(pg);
    const back = await look();
    check("a wide page: a grip on the side column's divider hides the column, the code taking its room; it stays hidden across a reload, the preferences still open in its place, and the grip (clicked, or Enter on it) brings it back",
      onDivider(first) && !!first.side && first.pressed === "true" && !shut.side && !!shut.grip && Math.abs(shut.grip.right - shut.main.right) <= 1 && shut.pressed === "false" && shut.editor.right >= shut.main.right - 30 && !kept.side && !!kept.grip && prefs
        && !!back.side && Math.abs(back.side.left - first.side.left) <= 1 && back.pressed === "true",
      JSON.stringify({ first: { grip: first.grip, divider: first.divider, side: first.side?.left, pressed: first.pressed }, shut: { grip: shut.grip, divider: shut.divider, side: !!shut.side, editorRight: shut.editor?.right, main: shut.main?.right, pressed: shut.pressed }, kept: { side: !!kept.side }, prefs, back: { side: back.side?.left, pressed: back.pressed } }));
    // The caret's line's outline (editor.js caretLead) leaves a character's room after the caret at a line's end, where
    // the next one goes, on an empty line as after code (Sam, 13 Dec 2026: an empty line's box hugging the caret was
    // "a bit claustrophobic"); with the caret inside the code it ends where it did, 9px past the code (and its 4px edge)
    {
      const at = async (pos) => { await pg.evaluate((pos) => { const v = window.sonicPi.editor.view; v.focus(); v.dispatch({ selection: { anchor: pos } }); }, pos); await twoFrames(pg); };
      const gap = (pos, from) => pg.evaluate(([pos, from]) => {
        const v = window.sonicPi.editor.view, box = v.root.querySelector(".sp-caret-lead")?.getBoundingClientRect(), x = v.coordsAtPos(from, from > v.state.doc.lineAt(from).from ? -1 : 1);
        const ch = v.coordsAtPos(1, -1).left - v.coordsAtPos(0, 1).left;
        return box && x ? { right: +(box.right - x.left).toFixed(1), ch: +ch.toFixed(1) } : null;
      }, [pos, from]);
      const was = await pg.evaluate(() => window.sonicPi.editor.getCode());
      await pg.evaluate(() => window.sonicPi.editor.setCode("play 70\n\n"));
      await at(9); const empty = await gap(9, 9);
      await at(7); const end = await gap(7, 7);
      await at(4); const inside = await gap(4, 7);
      await pg.evaluate((c) => window.sonicPi.editor.setCode(c), was);
      const roomy = (g) => !!g && near(g.right, g.ch + 13, 1.5);
      check("the caret's line's outline leaves a character's room after the caret at a line's end, an empty line's too; inside the code it ends 9px past the code",
        roomy(empty) && roomy(end) && !!inside && near(inside.right, 13, 1.5), JSON.stringify({ empty, end, inside }));
    }
    // A list element's patch (editor.js lookLayer) that the caret is at the start or end of keeps its tint but not its
    // outline, which is on the caret's own edge and in its colour and hid the caret (Sam, 13 Dec 2026: "it's pretty
    // much impossible to find the cursor in this situation"); the others keep theirs. Two elements of a list lit as a
    // run's looks light them (main.js lookAt), with nothing running.
    {
      const was = await pg.evaluate(() => window.sonicPi.editor.getCode());
      await pg.evaluate(() => {
        const ed = window.sonicPi.editor;
        ed.setCode("play [60, 64].tick");
        ed.lookAt({ line: 1, col: 5, from: [1, 6], to: [1, 8] });
        ed.lookAt({ line: 1, col: 5, from: [1, 10], to: [1, 12] });
      });
      const outlines = async (pos) => {
        await pg.evaluate((pos) => { const v = window.sonicPi.editor.view; v.focus(); v.dispatch({ selection: { anchor: pos } }); }, pos);
        await twoFrames(pg);
        return pg.evaluate(() => Object.fromEntries([...window.sonicPi.editor.view.root.querySelectorAll(".sp-look")].map((el) => [el.textContent, getComputedStyle(el).boxShadow !== "none"])));
      };
      const before60 = await outlines(6), after64 = await outlines(12), away = await outlines(0);
      await pg.evaluate((c) => { const ed = window.sonicPi.editor; ed.clearLooks(); ed.setCode(c); }, was);
      check("a lit list element's box loses its outline while the caret is at its start or end, so the caret shows; the other elements keep theirs",
        before60["60"] === false && before60["64"] === true && after64["60"] === true && after64["64"] === false && away["60"] === true && away["64"] === true,
        JSON.stringify({ before60, after64, away }));
    }
    // made narrow and wide again, the metronome goes under the code and back to the side column
    await pg.setViewportSize({ width: 600, height: 700 });
    await settled(pg);
    const narrowed = await look();
    await pg.setViewportSize({ width: 1440, height: 900 });
    await settled(pg);
    const widened = await look();
    check("a window made narrow and wide again: the metronome leaves the side column for the tempo in the buffers' row, and is back in the column, above the preferences' place",
      !!narrowed.chip && !narrowed.metro && !!widened.metro && widened.metroIn === "sidebar" && !widened.chip && await pg.evaluate(() => document.getElementById("link-section").nextElementSibling?.id === "prefs-pane"),
      JSON.stringify({ narrowed: { chip: !!narrowed.chip, metro: !!narrowed.metro }, widened: { metro: !!widened.metro, metroIn: widened.metroIn, chip: !!widened.chip } }));
    // The scopes fade out a moment after there is no sound to show, and are back as soon as there is: the main scope
    // and each live loop's. A loop that runs and makes no sound is no sound.
    {
      const lookAtScopes = () => {
        const look = (c) => { if (!c) return null; for (const a of c.getAnimations()) a.finish(); return { sound: c.dataset.sound ?? null, opacity: +getComputedStyle(c).opacity }; };
        return { main: look(document.getElementById("scope-canvas")), loop: look(window.sonicPi.editor.view.root.querySelector(".sp-loop-scope")) };
      };
      const scopes = () => pg.evaluate(lookAtScopes);
      const run = async (code) => { await pg.evaluate((code) => window.sonicPi.editor.setCode(code), code); await tap(pg, "#btn-run"); };
      const hasLoopScope = () => pg.waitForFunction(() => !!window.sonicPi.editor.view.root.querySelector(".sp-loop-scope"), null, { timeout: HANG }).catch(timedOut);
      await run("live_loop :quiet do\n  sleep 1\nend");
      await hasLoopScope();
      // Two more turns of a loop that only sleeps, its scope painted, and a frame drawn after. It sends the engine
      // nothing to be heard, so a scope could only say "on" by taking a loop that runs for sound, which it would say at
      // its first paint (loopscope.js sayHeard, called as each paint begins). A turn is the cue the loop sends each time
      // round (the runtime's __live_loop_cue, /live_loop/quiet): a row in the cues pane, drawn whether or not the pane
      // is shown (main.js paintPanes).
      const from = await pg.evaluate(() => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-path")].filter((p) => p.textContent === "/live_loop/quiet").length);
      const turned = await pg.waitForFunction((from) => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-path")].filter((p) => p.textContent === "/live_loop/quiet").length >= from + 2
        && !!window.sonicPi.editor.view.root.querySelector(".sp-loop-scope[data-painted]"), from, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });   // not turning is no proof of silence
      await twoFrames(pg);
      const silent = await scopes();
      // A cue's address keeps to one line where the browser lays its characters out wider than its own ch: Safari on
      // Sam's iPad, about 15% (14 Dec 2026), wrapped every address before its last "/". Here the pane's letters are
      // spaced 2px apart, as wide as that: its columns are counted in characters as the pane measures them (main.js,
      // --cue-ch, measured again as the letters change width), so the address still fits. Its lines: the tops of its
      // text's line boxes.
      await pg.evaluate(() => { document.getElementById("cues").style.letterSpacing = "2px"; });
      await twoFrames(pg);
      const spaced = await pg.evaluate(() => {
        const rows = [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-row")].filter((r) => r.querySelector(".cue-path")?.textContent === "/live_loop/quiet");
        const lines = (el) => { const range = document.createRange(); range.selectNodeContents(el); return new Set([...range.getClientRects()].map((r) => Math.round(r.top))).size; };
        return { rows: rows.length, lines: rows.map((r) => lines(r.querySelector(".cue-path"))) };
      });
      await pg.evaluate(() => { document.getElementById("cues").style.letterSpacing = ""; });
      check("a cue's address keeps to one line where the browser lays its characters out wider than its ch (Safari on an iPad: 15% wider), its column counted in characters as the pane measures them",
        spaced.rows > 0 && spaced.lines.every((n) => n === 1), JSON.stringify(spaced));
      // Reduce animations puts away the live loops' scopes and the bar's, which moved on under it (Sam, 23 Dec 2026)
      const reduce = async () => {
        await tap(pg, "#btn-prefs"); await pg.locator("#pref-tab-animate").click();
        await pg.locator("#prefs-pane button.switch").filter({ hasText: "Reduce animations" }).click();
        await tap(pg, "#btn-prefs");
        return pg.evaluate(() => ({ on: document.body.classList.contains("reduce-motion"), loops: window.sonicPi.editor.view.root.querySelectorAll(".sp-loop-scope").length, bar: getComputedStyle(document.querySelector(".sn-scope")).visibility, paused: window.sonicPi.scope.paused }));
      };
      const reduced = [await reduce(), await reduce()];
      check("Reduce animations stills the main scope and puts away the live loops' scopes and the bar's, and they are back without it",
        JSON.stringify(reduced) === JSON.stringify([{ on: true, loops: 0, bar: "hidden", paused: true }, { on: false, loops: 1, bar: "visible", paused: false }]), JSON.stringify(reduced));
      // the scopes say "on" in the first frame they have sound to show (loopscope.js sayHeard), and are read in that same
      // look: read after it, a machine that stalled for SILENT_HOLD_MS could have them "off" again
      await run("live_loop :quiet do\n  play 60, release: 3\n  sleep 1\nend");
      const playing = await pg.waitForFunction(`(() => { const s = (${lookAtScopes})(); return s.main?.sound === "on" && s.loop?.sound === "on" && s; })()`, null, { timeout: HANG })
        .then((h) => h.jsonValue(), (e) => { timedOut(e); return scopes(); });
      // A live loop that plays the same each time round keeps one block in the log, which counts the times round
      // (main.js putBlock): its header says ×3 by the third, and no other block of the loop's says the same
      const quietHeads = () => [...document.getElementById("log").shadowRoot.querySelectorAll(".log-head")].filter((h) => h.textContent.includes("thread: :live_loop_quiet")).map((h) => h.textContent);
      await pg.waitForFunction(`(${quietHeads})().some((h) => Number(/×(\\d+)/.exec(h)?.[1] ?? 0) >= 3)`, null, { timeout: HANG }).catch(timedOut);
      const counted = await pg.evaluate(`(${quietHeads})()`);
      check("a live loop that plays the same each time round keeps one block in the log, its header counting the times round",
        counted.length === 1 && Number(/×(\d+)/.exec(counted[0])?.[1] ?? 0) >= 3, JSON.stringify(counted));
      // and the run's "=> Starting run N" is above its first lines, though the run's number comes back after the runtime
      // has started it, and what it played first can be in the log by then (main.js announceRun)
      const order = await pg.evaluate(() => {
        const said = [...document.getElementById("log").shadowRoot.querySelectorAll(".log-head, .log-info")].map((n) => n.textContent);
        const run = /^=> Starting run (\d+)$/.exec(said.findLast((t) => t.startsWith("=> Starting run")) ?? "")?.[1];
        return { run, info: said.indexOf(`=> Starting run ${run}`), head: said.findIndex((t) => t.startsWith(`{run: ${run},`)), said: said.slice(0, 3) };
      });
      check("a run's \"=> Starting run\" line is above its first lines in the log", order.run != null && order.info >= 0 && order.head > order.info, JSON.stringify(order));
      // and "off" once silent for a while after the stop, on a timer of the page's own (loopscope.js SILENT_HOLD_MS):
      // that it comes is checked here, not how long it takes
      await tap(pg, "#btn-stop");
      await pg.waitForFunction(() => document.getElementById("scope-canvas")?.dataset.sound === "off", null, { timeout: HANG }).catch(timedOut);
      const stopped = await scopes();
      const faded = (l) => !!l && l.sound === "off" && l.opacity === 0, shown = (l) => !!l && l.sound === "on" && l.opacity === 1;
      check("a wide page: the main scope and a live loop's scope fade out with no sound (a loop that only sleeps is none), are back while there is sound, and fade out again once it stops",
        turned && faded(silent.main) && faded(silent.loop) && shown(playing.main) && shown(playing.loop) && faded(stopped.main), JSON.stringify({ turned, silent, playing, stopped }));
    }
    check("a wide page: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
  // The colour over the page at the top of a phone's screen, behind its status bar. Safari 26 takes it from the page:
  // from the element at the middle of the page's top edge it walks out to the first fixed or sticky element as wide as
  // the page (90% or more) and takes the first background on the way that is as wide and over 10px tall (WebKit,
  // LocalFrameView fixedContainerEdges). The bar's is drawn only behind its letters, its frost being a layer of its own
  // (ui/second-bar.css); with none Safari kept the colour the page loaded with (iOS 27, 23 Dec 2026). Other browsers read <meta name="theme-color">. Both are to be the bars' own colour with nothing
  // under them (--bar-solid), in every scheme, on a site page and in the app; and theme-color is the scheme's before the
  // page's script runs (index.html's head, from the colours theme.js saved).
  {
    const ctx = await browser.newContext({ ...HTTPS, ...devices["iPhone 15"] });
    await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
    const pg = await ctx.newPage();
    pg.setDefaultTimeout(HANG);
    // the colours as the page computes them, so a meta's "#1e1e1e" and a style's "rgb(30, 30, 30)" compare
    const readTop = () => pg.evaluate(() => {
      // as whole numbers: a mix computes as color(srgb …), a meta's "#1e1e1e" as rgb(…)
      const norm = (c) => { const p = document.createElement("canvas").getContext("2d", { willReadFrequently: true }); p.fillStyle = c; p.fillRect(0, 0, 1, 1); return [...p.getImageData(0, 0, 1, 1).data].join(); };
      const w = innerWidth, clear = (c) => c === "rgba(0, 0, 0, 0)" || c === "transparent";
      let colour = null, edge = null;
      for (let e = document.elementFromPoint(w / 2, 2); e; e = e.parentElement) {
        const cs = getComputedStyle(e), r = e.getBoundingClientRect(), wide = r.width >= 0.9 * w && r.height > 10;
        if (wide && !colour && !clear(cs.backgroundColor)) colour = cs.backgroundColor;
        if (wide && !edge && (cs.position === "fixed" || cs.position === "sticky")) edge = e.id || e.tagName.toLowerCase();
        if (edge && colour) break;
      }
      return {
        edge, safari: edge && colour ? norm(colour) : null,
        meta: norm(document.querySelector('meta[name="theme-color"]').content),
        want: (() => { const p = document.createElement("i"); p.style.color = "var(--bar-solid)"; document.body.append(p); const v = norm(getComputedStyle(p).color); p.remove(); return v; })(),
      };
    });
    const wrong = [];
    for (const where of ["examples.html", "#app"]) {
      await pg.goto(BASE + where);
      await pg.waitForFunction(() => !!window.sonicPi?.theme);
      for (const id of await pg.evaluate(() => window.sonicPi.theme.schemes().map((s) => s.id))) {
        await pg.evaluate((scheme) => window.sonicPi.theme.set({ scheme }), id);
        const top = await readTop();
        if (top.safari !== top.want || top.meta !== top.want) wrong.push(`${where} ${id}: ${JSON.stringify(top)}`);
      }
    }
    check("a phone, every scheme, a site page and the app: the colour over the page's top (Safari's, from under the bar at the top edge; theme-color, other browsers') is the bars'",
      wrong.length === 0, wrong.slice(0, 3).join(" | "));
    // the next page, before its script: Light chosen, the page's own script kept from it (its head alone puts back what
    // theme.js saved)
    const want = await pg.evaluate(() => { window.sonicPi.theme.set({ scheme: "light" }); return document.querySelector('meta[name="theme-color"]').content; });
    await pg.route("**/app.js*", (route) => route.abort());
    await pg.goto(BASE + "examples.html");
    const early = await pg.evaluate(() => ({ script: !!window.sonicPi, meta: document.querySelector('meta[name="theme-color"]').content }));
    check("a page's head, before its script runs, puts back the scheme's theme-color with its colours (Light: no black bar over a white page)",
      !early.script && !!want && early.meta === want, JSON.stringify({ ...early, want }));
    await ctx.close();
  }
};
// ── The panes' controls, said once ──
// Three controls that used to share one look, each now its own: a switch chooses one of several views (a track cut
// across two corners, the chosen one a filled block cut the same way inside it, shared.css .seg — the docs' tabs,
// Log | Cues, Metrics | Messages, the Threads views, the Info pages, the preferences' choices, and the completion
// list's List | Docs); a toggle beside a switch is the same height and lit while on (Pause); a picker is a field (the
// docs' list of pages). And the Debug pane on a narrow page shows its numbers and its messages one at a time, so each
// has the whole pane.
const openPane = async (pg, name) => {
  if ((await pg.evaluate(() => document.body.dataset.drawer)) !== name) await pg.evaluate((n) => document.querySelector(`#drawer-rail [data-drawer="${n}"]`).click(), name);
  await settled(pg);
};
// every row of .seg buttons showing, the page's and its shadow roots': how its track and its buttons are drawn
const switchesShown = (pg) => pg.evaluate(() => {
  const found = [], clear = (c) => c === "rgba(0, 0, 0, 0)" || c === "transparent";
  const walk = (root) => { for (const el of root.querySelectorAll("*")) { if (el.matches(".seg")) found.push(el); if (el.shadowRoot) walk(el.shadowRoot); } };
  walk(document);
  return found.filter((seg) => seg.getBoundingClientRect().height > 0 && seg.querySelector("button")).map((seg) => {
    const cs = getComputedStyle(seg), r = seg.getBoundingClientRect(), buttons = [...seg.querySelectorAll(":scope > button")].filter((b) => b.getBoundingClientRect().width > 0);
    return { name: seg.className.replace(/\bseg\b/, "").trim() || seg.parentElement.id || seg.parentElement.className, track: !clear(cs.backgroundColor), cut: cs.clipPath.startsWith("polygon"), h: Math.round(r.height * 2) / 2,
      buttons: buttons.map((b) => { const bs = getComputedStyle(b), on = b.classList.contains("active"); return { on, filled: !clear(bs.backgroundColor), cut: bs.clipPath.startsWith("polygon"), border: parseFloat(bs.borderTopWidth), size: bs.fontSize, h: Math.round(b.getBoundingClientRect().height * 2) / 2 }; }) };
  });
});
const oneSwitch = (segs) => segs.length > 0 && segs.every((g) => g.track && g.cut && g.buttons.every((b) => b.cut && b.border === 0 && b.filled === b.on));
const paneChecks = async (browser) => {
  for (const [where, opts] of [["a phone", { ...devices["iPhone 15"] }], ["a wide page", { viewport: { width: 1440, height: 900 } }]]) {
    const { ctx, pg, errors } = await appPage(browser, opts);
    const narrow = where === "a phone";
    // the rows of tabs, pane by pane
    const seen = {};
    // where each pane's row of tabs sits, from the drawer's rail and the drawer's top: the same place in every pane, so
    // nothing moves as the panes change
    const at = {}, tabsAt = (cls) => pg.evaluate((cls) => {
      const find = (root) => { for (const el of root.querySelectorAll("*")) { if (el.matches(cls) && el.getBoundingClientRect().height > 0) return el; const inner = el.shadowRoot && find(el.shadowRoot); if (inner) return inner; } return null; };
      const seg = find(document)?.getBoundingClientRect(), rail = document.getElementById("drawer-rail").getBoundingClientRect();
      return seg ? { top: Math.round((seg.top - rail.top) * 2) / 2, left: Math.round((seg.left - rail.right) * 2) / 2 } : null;
    }, cls);
    const TABS = { docs: ".docs-tabs", insight: ".insight-views", debug: ".debug-tabs", output: ".strip-tabs" };
    for (const pane of ["docs", "insight", "debug", ...(narrow ? ["output"] : [])]) { await openPane(pg, pane); seen[pane] = await switchesShown(pg); at[pane] = await tabsAt(TABS[pane]); }
    if (narrow) check("a phone: every pane's row of tabs sits in the same place", Object.values(at).every((a) => a && a.top === at.docs.top && a.left === at.docs.left), JSON.stringify(at));
    await tap(pg, "#btn-info"); await settled(pg);
    seen.info = (await switchesShown(pg)).filter((g) => /info-tabs/.test(g.name));
    await pg.keyboard.press("Escape"); await settled(pg);
    if (!narrow) { await tap(pg, "#btn-prefs"); await prefTab(pg, "scope"); await settled(pg); seen.prefs = (await switchesShown(pg)).filter((g) => !/tabs|views|pause/.test(g.name)); await tap(pg, "#btn-prefs"); await settled(pg); }
    const tabs = [seen.docs.find((g) => /docs-tabs/.test(g.name)), seen.insight.find((g) => /insight-views/.test(g.name)), seen.info[0], ...(narrow ? [seen.output.find((g) => /strip-tabs/.test(g.name)), seen.debug.find((g) => /debug-tabs/.test(g.name))] : [seen.prefs?.[0]])];
    const sizes = [...new Set(tabs.filter(Boolean).flatMap((g) => g.buttons.map((b) => b.size)))], heights = [...new Set(tabs.filter(Boolean).filter((g) => !/prefs|seg-glyphs/.test(g.name)).flatMap((g) => g.buttons.map((b) => b.h)))];
    check(`${where}: every row of tabs is the one switch — a track, its buttons with no borders, the chosen one alone filled — and all of them one size`,
      tabs.every(Boolean) && oneSwitch(tabs) && tabs.every((g) => g.buttons.filter((b) => b.on).length === 1) && sizes.length === 1 && heights.length === 1,
      JSON.stringify({ sizes, heights, tabs: tabs.map((g) => g && { name: g.name, track: g.track, cut: g.cut, buttons: g.buttons.map((b) => `${b.on ? "*" : ""}${b.filled ? "f" : ""}${b.border}`).join(" ") }) }));
    // Pause: a toggle beside the Threads views, their height, lit only while it holds; Clear is not a switch at all, a
    // quiet icon (no outline, no fill, no words: its name in its tooltip)
    await openPane(pg, "insight");
    const pauseLook = () => pg.evaluate(() => {
      const root = document.getElementById("insight-pane").shadowRoot, pause = root.querySelector(".insight-pause"), views = root.querySelector(".insight-views"), clearBtn = root.querySelector(".insight-clear");
      for (const a of pause.getAnimations()) a.finish();   // its colour as it ends, not part way through changing
      const clear = (c) => c === "rgba(0, 0, 0, 0)" || c === "transparent", ps = getComputedStyle(pause), cs = getComputedStyle(clearBtn);
      return { h: pause.parentElement.getBoundingClientRect().height, views: views.getBoundingClientRect().height, filled: !clear(ps.backgroundColor) && ps.backgroundColor === getComputedStyle(views.querySelector("button.active")).backgroundColor, pressed: pause.getAttribute("aria-pressed"),
        clearInTrack: !!clearBtn.closest(".seg"), clearQuiet: clear(cs.borderTopColor) && clear(cs.backgroundColor) && !!clearBtn.querySelector("svg.tb-icon") && clearBtn.textContent.trim() === "" && clearBtn.title !== "" };   // the icon there, not measured: the pane opens on the tree, where Clear is hidden
    });
    const off = await pauseLook();
    await pg.evaluate(() => document.getElementById("insight-pane").shadowRoot.querySelector(".insight-pause").click());
    const on = await pauseLook();
    await pg.evaluate(() => document.getElementById("insight-pane").shadowRoot.querySelector(".insight-pause").click());
    check(`${where}: Pause is a toggle the height of the Threads views beside it, lit only while it holds; Clear is a quiet icon, not part of a switch`,
      Math.abs(off.h - off.views) <= 1 && !off.filled && off.pressed === "false" && on.filled && on.pressed === "true" && !off.clearInTrack && off.clearQuiet, JSON.stringify({ off, on }));
    if (narrow) {
      // the docs' picker is a field the pane's width, not another tab: on a function's page, as a synth's has its card's title
      await openPane(pg, "docs");
      await pg.waitForFunction(() => window.sonicPi.docs(), null, { timeout: HANG });
      await pg.evaluate(() => window.sonicPi.docs().show("lang", "play"));
      await settled(pg);
      const picker = await pg.evaluate(() => {
        const pane = document.getElementById("docs-pane"), fold = [...pane.querySelectorAll(".ic-fold")].find((f) => f.getBoundingClientRect().width > 0), tab = pane.querySelector(".docs-tabs button");
        if (!fold) return null;
        const cs = getComputedStyle(fold), r = fold.getBoundingClientRect(), bar = fold.parentElement.getBoundingClientRect(), icon = fold.querySelector("svg, .tb-icon")?.getBoundingClientRect();
        return { border: parseFloat(cs.borderTopWidth), radius: parseFloat(cs.borderTopLeftRadius), w: r.width, bar: bar.width, pad: parseFloat(getComputedStyle(fold.parentElement).paddingLeft) * 2, chevronAtEnd: !!icon && r.right - icon.right < 16, cut: cs.clipPath.startsWith("polygon"), tabCut: getComputedStyle(tab).clipPath.startsWith("polygon") };
      });
      check(`${where}: the docs' picker is a field — bordered, square-cornered, the pane's width, its chevron at its end — and not another tab`,
        !!picker && picker.border >= 1 && picker.radius <= 5 && picker.tabCut && !picker.cut && picker.w >= picker.bar - picker.pad - 2 && picker.chevronAtEnd, JSON.stringify(picker));
    }
    // Debug: on a narrow page the numbers and the messages one at a time, each with the pane; both at once on a wide one
    await openPane(pg, "debug");
    const debugLook = () => pg.evaluate(() => {
      const pane = document.getElementById("debug-pane"), shown = (el) => { const r = el?.getBoundingClientRect(); return r && r.width > 0 && r.height > 0 ? { top: r.top, bottom: r.bottom, h: r.height } : null; };
      const metrics = pane.querySelector("clockwork-metrics"), cards = [...metrics.children].filter((c) => c.getBoundingClientRect().width > 0);
      return { tabs: shown(pane.querySelector(".debug-tabs")), names: [...pane.querySelectorAll(".debug-tabs button")].map((b) => `${b.textContent}${b.classList.contains("active") ? "*" : ""}`), numbers: shown(metrics), metrics: shown(metrics), messages: shown(pane.querySelector(".debug-logs")), pane: shown(pane),
        columns: new Set(cards.map((c) => Math.round(c.getBoundingClientRect().left))).size, cards: cards.length };
    });
    await pg.evaluate(() => window.sonicPi.editor.setCode("sleep 0.1"));
    await tap(pg, "#btn-run");
    // the metrics show once supersonic.js and its metrics module have loaded, before any engine runs (main.js showDebug)
    await pg.waitForFunction(() => !document.querySelector("#debug-pane clockwork-metrics").hidden, null, { timeout: HANG }).catch(timedOut);
    await settled(pg);
    const numbers = await debugLook();
    if (narrow) {
      await tap(pg, '#debug-pane .debug-tabs [data-debug="messages"]'); await settled(pg);
      const messages = await debugLook();
      await tap(pg, '#debug-pane .debug-tabs [data-debug="metrics"]'); await settled(pg);
      const back = await debugLook();
      check(`${where}: the Debug pane shows its metrics and its messages one at a time, picked by a Metrics | Messages switch, each with the whole pane; the metrics' cards are two to a row`,
        !!numbers.tabs && numbers.names.join(" ") === "Metrics* Messages" && !!numbers.metrics && !numbers.messages && numbers.columns === 2 && numbers.cards >= 4
          && messages.names.join(" ") === "Metrics Messages*" && !messages.numbers && !!messages.messages && messages.messages.h >= messages.pane.h - messages.tabs.h - 40 && !!back.numbers && !back.messages,
        JSON.stringify({ numbers, messages, back: { numbers: !!back.numbers, messages: !!back.messages } }));
    } else {
      check(`${where}: the Debug pane shows its metrics and its messages together, with no switch between them`, !numbers.tabs && !!numbers.metrics && !!numbers.messages, JSON.stringify(numbers));   // the metrics, not the note shown before they come
    }
    if (narrow) {
      // the meter's button stays after JAM, and neither moves, as JAM is pressed through its row and its grid (#3632)
      const place = () => pg.evaluate(() => [".jam-toggle", ".metro-toggle"].map((s) => { const r = document.querySelector(`#buffer-tabs ${s}`).getBoundingClientRect(); return [Math.round(r.left), Math.round(r.right)]; }));
      const off = await place(), on = [];
      for (let i = 0; i < 2; i++) { await tap(pg, "#buffer-tabs .jam-toggle"); await settled(pg); on.push(await place()); }
      await tap(pg, "#buffer-tabs .jam-toggle"); await settled(pg);   // jam off again
      check(`${where}: JAM and the meter's button after it keep their places when jam is on`, off[0][1] <= off[1][0] && on.every((at) => at.flat().every((x, i) => Math.abs(x - off.flat()[i]) <= 1)), JSON.stringify({ off, on }));
    } else {
      // Help's shortcut does what the divider's chevron says it does: full size goes back beside the code, then away (#3633)
      if (!await pg.evaluate(() => !!document.body.dataset.drawer)) { await tap(pg, "#btn-help"); await settled(pg); }
      const state = () => pg.evaluate(() => (document.body.classList.contains("panel-full") ? "full" : document.body.dataset.drawer ? "beside" : "away"));
      await tap(pg, "#divider-full"); await settled(pg);
      const seen = [await state()], tip = await pg.getAttribute("#divider-grip", "title");
      for (let i = 0; i < 3; i++) { await pg.keyboard.press("F1"); await settled(pg); seen.push(await state()); }
      check(`${where}: Help's shortcut takes a full size panel back beside the code, as the divider's chevron says, then away, then beside the code`, seen.join() === "full,beside,away,beside", JSON.stringify({ seen, tip }));
    }
    check(`${where}, the panes' controls: no uncaught errors on the page`, errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
};
// ── The docs pane on a narrow page: each thing said once, in the room there is ──
// The picker is the page's title (the name is not a heading again under it, though a screen reader still has the
// heading); a function's summary leads and its usage is left out when it is only the name again; a sample's row is
// its name, whole; the opts are a line each until tapped. The picker's list opens as a solid sheet over the screen.
// And Insert: a tap in the code brings the keyboard up in the pane's place, and ⌄ gives the pane back with the place
// the code will go still marked; what is inserted goes on a line of its own, never splitting one, is scrolled to and
// flashes. (Insert dragged to somewhere else: insertDragChecks.)
const docsChecks = async (browser) => {
  const { ctx, pg, errors } = await appPage(browser, { ...devices["iPhone 15"] });
  await openPane(pg, "docs");
  await pg.waitForFunction(() => window.sonicPi.docs(), null, { timeout: HANG });
  const show = async (section, key) => { await pg.evaluate(([section, key]) => window.sonicPi.docs().show(section, key), [section, key]); await settled(pg); };
  const langLook = () => pg.evaluate(() => {
    const pane = document.getElementById("docs-pane"), art = pane.querySelector("article.sp-doc"), vis = (el) => { const r = el?.getBoundingClientRect(); return !!r && r.width > 2 && r.height > 2; };
    const fold = [...pane.querySelectorAll(".ic-fold")].find(vis), h1 = art.querySelector("h1"), summary = art.querySelector(".doc-summary"), meta = art.querySelector(".doc-meta"), usage = art.querySelector(".doc-usage");
    const first = [...art.children].find(vis), sr = summary.getBoundingClientRect(), mr = meta?.getBoundingClientRect();
    return { picker: fold?.querySelector("span").textContent, heading: h1?.textContent ?? null, headingShown: vis(h1), first: first?.className, italic: getComputedStyle(summary).fontStyle, metaOnLine: !!mr && mr.top >= sr.top - 2 && mr.top < sr.top + 12 && mr.right <= sr.right + 1, usage: usage ? usage.textContent.trim() : null };
  });
  await show("lang", "all_sample_names");
  const bare = await langLook();
  await show("lang", "play");
  const withUsage = await langLook();
  check("a phone, a function's docs: its name is said once, by the picker (the heading still there for a screen reader); its summary leads, in italics, with Introduced in at the end of its line; a usage that is only the name again is left out, and any other is shown",
    bare.picker === "all_sample_names" && bare.heading === "all_sample_names" && !bare.headingShown && bare.first === "doc-summary" && bare.italic === "italic" && bare.metaOnLine && bare.usage === null
      && withUsage.picker === "play" && !!withUsage.usage && withUsage.usage !== "play", JSON.stringify({ bare, withUsage }));
  // samples: a row is the sample's name, whole, the part every name shares dimmed; Insert a round plus at its end
  await pg.evaluate(() => [...document.querySelectorAll("#docs-pane .docs-tabs button")].find((b) => /samples/i.test(b.textContent)).click());
  await pg.waitForSelector("#docs-pane .sample-row", { timeout: HANG }).catch(timedOut);
  await settled(pg);
  const rows = await pg.evaluate(() => {
    const rows = [...document.querySelectorAll("#docs-pane .sample-row")];
    const ins = rows[0].querySelector(".sample-insert"), ir = ins?.getBoundingClientRect(), mark = ins?.querySelector("svg")?.getBoundingClientRect();
    return { n: rows.length, names: rows.slice(0, 4).map((r) => r.querySelector("pre").textContent), cut: rows.filter((r) => { const pre = r.querySelector("pre"); return pre.scrollWidth > pre.clientWidth + 1; }).length, dims: [...new Set(rows.map((r) => r.querySelector(".sample-dim")?.textContent ?? ""))],
      insert: ins && { label: ins.getAttribute("aria-label"), w: ir.width, h: ir.height, radius: parseFloat(getComputedStyle(ins).borderTopLeftRadius), off: mark ? [Math.abs((mark.left + mark.right) / 2 - (ir.left + ir.right) / 2), Math.abs((mark.top + mark.bottom) / 2 - (ir.top + ir.bottom) / 2)] : null } };
  });
  check("a phone, a sample group's docs: each row is the sample's name, none cut off, the part every name shares dimmed; Insert is a round button, its plus at its centre",
    rows.n > 3 && rows.names.every((n) => /^:\w+$/.test(n)) && rows.cut === 0 && rows.dims.length === 1 && rows.dims[0].length >= 3 && rows.names.every((n) => n.startsWith(rows.dims[0]))
      && !!rows.insert && rows.insert.label === "Insert" && near(rows.insert.w, rows.insert.h, 0.5) && rows.insert.radius >= rows.insert.w / 2 - 0.5 && !!rows.insert.off && rows.insert.off.every((d) => d <= 0.5), JSON.stringify(rows));
  // Insert, a panel open on a touch screen: a tap in the code brings the code keyboard up in the panel's place, the
  // caret where the tap was; ⌄ puts it away and the panel is back, the place marked whether or not the code has the
  // focus; what is inserted is a line of its own under the caret's
  await pg.evaluate(() => window.sonicPi.editor.setCode("# one\n# two\n# three\n# four\n# a line of several words\n# six\n"));
  await settled(pg);
  const lineBox = await pg.evaluate(() => { const v = window.sonicPi.editor.view, l = v.state.doc.line(5), a = v.coordsAtPos(l.from + 12); return { x: a.left, y: (a.top + a.bottom) / 2 }; });
  await pg.touchscreen.tap(lineBox.x, lineBox.y);
  const typing = await pg.waitForFunction(() => document.body.classList.contains("kbd-open"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  await settled(pg);
  const keyed = await pg.evaluate(() => { const v = window.sonicPi.editor.view, head = v.state.selection.main.head, line = v.state.doc.lineAt(head), hide = document.querySelector('#code-keyboard .hg-button[data-skbtn="{hide}"]')?.getBoundingClientRect();
    return { line: line.number, mid: head > line.from && head < line.to, pane: document.body.dataset.drawer, panel: getComputedStyle(document.getElementById("drawer")).display !== "none", hide: hide && hide.width > 0 ? { x: hide.left + hide.width / 2, y: hide.top + hide.height / 2 } : null }; });
  if (keyed.hide) await pg.touchscreen.tap(keyed.hide.x, keyed.hide.y);
  await settled(pg);
  const tapped = await pg.evaluate(() => { const v = window.sonicPi.editor.view, head = v.state.selection.main.head, line = v.state.doc.lineAt(head); v.contentDOM.blur(); const caret = v.dom.querySelector(".cm-cursor-primary"), cs = caret && getComputedStyle(caret);
    return { line: line.number, keyboard: document.body.classList.contains("kbd-open"), pane: document.body.dataset.drawer, panel: getComputedStyle(document.getElementById("drawer")).display !== "none", caret: !!caret && cs.display !== "none" && cs.visibility !== "hidden" && caret.getBoundingClientRect().height > 4 }; });
  const name = rows.names[0];
  await pg.evaluate(() => document.querySelector("#docs-pane .sample-row .sample-insert").click());
  await twoFrames(pg);
  const put = await pg.evaluate(() => { const v = window.sonicPi.editor.view, lines = v.state.doc.toString().split("\n"), head = v.state.selection.main.head, at = v.coordsAtPos(head), room = v.scrollDOM.getBoundingClientRect();
    return { lines: lines.slice(3, 7), caretLine: v.state.doc.lineAt(head).number, inView: !!at && at.top >= room.top - 1 && at.bottom <= room.bottom + 1, flashed: !!v.dom.querySelector(".sp-flash-wash"), pane: document.body.dataset.drawer }; });
  check("a phone, a panel open: a tap in the code brings the code keyboard up in the panel's place, the caret where it was tapped; ⌄ puts it away and the panel is back, the place still marked when the code has not the focus; Insert puts the code on a line of its own under that line, in view and flashing",
    typing && keyed.line === 5 && keyed.mid && keyed.pane === "docs" && !keyed.panel && !!keyed.hide && !tapped.keyboard && tapped.panel && tapped.pane === "docs" && tapped.line === 5 && tapped.caret
      && put.lines.join("|") === `# four|# a line of several words|sample ${name}|# six` && put.caretLine === 6 && put.inView && put.flashed && put.pane === "docs", JSON.stringify({ typing, keyed, tapped, put }));
  // and with the panel shut a tap in the code brings the keyboard up as it always did
  await pg.evaluate(() => document.querySelector('#drawer-rail [data-drawer="docs"]').click());
  await settled(pg);
  const again = await pg.evaluate(() => { const v = window.sonicPi.editor.view, a = v.coordsAtPos(v.state.doc.line(2).from + 3); return { x: a.left, y: (a.top + a.bottom) / 2 }; });
  await pg.touchscreen.tap(again.x, again.y);
  const up = await pg.waitForFunction(() => document.body.classList.contains("kbd-open"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  check("a phone, no panel open: a tap in the code brings the code keyboard up", up);
  await pg.evaluate(() => window.sonicPi.keyboard.close());
  // opts: a line each until tapped; the synth's name is not said again in its card's head
  await openPane(pg, "docs");
  await pg.evaluate(() => [...document.querySelectorAll("#docs-pane .docs-tabs button")].find((b) => /synths/i.test(b.textContent)).click());
  await pg.waitForSelector("#docs-pane .opt-card", { timeout: HANG }).catch(timedOut);
  await settled(pg);
  const optLook = () => pg.evaluate(() => { const cards = [...document.querySelectorAll("#docs-pane .opt-card")], title = document.querySelector("#docs-pane .qs-card-title")?.getBoundingClientRect();
    return { n: cards.length, tallest: Math.max(...cards.map((c) => c.getBoundingClientRect().height)), first: cards[0].getBoundingClientRect().height, sameRow: (() => { const n = cards[0].querySelector(".opt-name").getBoundingClientRect(), d = cards[0].querySelector(".opt-default").getBoundingClientRect(); return Math.abs(n.top - d.top) < 8; })(), cardTitle: !!title && title.width > 2 && title.height > 2 }; });
  const shut = await optLook();
  await pg.evaluate(() => { const cards = [...document.querySelectorAll("#docs-pane .opt-card")]; cards.reduce((a, b) => (b.querySelector("p").scrollHeight > a.querySelector("p").scrollHeight ? b : a)).dataset.long = "1"; });
  const longH = () => pg.evaluate(() => document.querySelector("#docs-pane .opt-card[data-long]").getBoundingClientRect().height);
  const before = await longH();
  await pg.evaluate(() => document.querySelector("#docs-pane .opt-card[data-long] p").click());
  await twoFrames(pg);
  const opened = await longH();
  await pg.evaluate(() => document.querySelector("#docs-pane .opt-card[data-long] p").click());
  await twoFrames(pg);
  const closed = await longH();
  check("a phone, a synth's docs: each opt is a line (name, default and range) and two lines of its words until tapped, which opens it, and again shuts it; the card's head does not say the synth's name again",
    shut.n > 3 && shut.tallest <= 84 && shut.sameRow && !shut.cardTitle && opened > before + 10 && near(closed, before, 1), JSON.stringify({ shut, before, opened, closed }));
  // a function's opts: each with its default under the usage line, a link to the opt's row further down
  await pg.evaluate(() => window.sonicPi.docs().show("lang", "live_loop"));
  const fnOpts = await pg.evaluate(() => {
    const said = [...document.querySelectorAll("#docs-pane .opt-index li")].map((li) => li.textContent.trim()), rows = [...document.querySelectorAll("#docs-pane .opt-card")].map((r) => r.id.slice(4) + ":");
    document.querySelector('#docs-pane .opt-index a[href="#opt-out"]')?.click();
    const row = document.getElementById("opt-out");
    return { said, rows, tip: document.querySelector('#docs-pane .opt-index a[href="#opt-delay"]')?.dataset.tip, went: !!row && document.activeElement === row && row.classList.contains("tip-landed") };
  });
  check("a function's docs list its opts with their defaults, each a link to what it does, with a sentence of it as its tip", fnOpts.said.includes("auto_cue: true") && fnOpts.said.includes("delay: 0") && fnOpts.said.includes("sync:")
    && fnOpts.said.map((t) => t.split(" ")[0]).join() === fnOpts.rows.join() && fnOpts.tip === "Initial delay in beats before the live_loop starts." && fnOpts.went, JSON.stringify(fnOpts));
  await pg.evaluate(() => window.sonicPi.docs().show("synths", "beep"));
  await settled(pg);
  // the picker's list (on a synth's page the picker is its card's title, docs.js renderInstrument): a solid sheet over the screen, with a way to shut it; a page picked from it shows and shuts it
  const sheetLook = () => pg.evaluate(() => { const side = [...document.querySelectorAll("#docs-pane .ic-side")].find((s) => s.classList.contains("open")), r = side?.getBoundingClientRect(), bg = side && getComputedStyle(side).backgroundColor, x = side?.querySelector(".ic-sheet-close");
    const picker = [...document.querySelectorAll("#docs-pane :is(.ic-fold, .pg-pick)")].find((f) => f.getBoundingClientRect().width > 0);
    return { open: !!side, box: r && { top: r.top, left: r.left, right: r.right, bottom: r.bottom }, solid: !!bg && !/rgba\(.*, ?0(\.\d+)?\)$/.test(bg) && bg !== "transparent", close: x && { label: x.getAttribute("aria-label"), shown: x.getBoundingClientRect().width >= 28 }, vw: innerWidth, vh: innerHeight, picker: picker?.querySelector("span").textContent }; });
  const pickerTap = () => pg.evaluate(() => [...document.querySelectorAll("#docs-pane :is(.ic-fold, .pg-pick)")].find((f) => f.getBoundingClientRect().width > 0).click());
  const at0 = await sheetLook();
  await pickerTap(); await settled(pg);
  const sheet = await sheetLook();
  const picked = await pg.evaluate(() => { const items = [...document.querySelectorAll("#docs-pane .ic-side.open .docs-item")].filter((i) => i.getBoundingClientRect().height > 0); const it = items[3]; it.click(); return it.textContent.trim(); });
  await settled(pg);
  const after = await sheetLook();
  await pickerTap(); await settled(pg);
  await pg.evaluate(() => document.querySelector("#docs-pane .ic-side.open .ic-sheet-close")?.click());
  await settled(pg);
  const dismissed = await sheetLook();
  check("a phone, the docs' picker: its list opens as a solid sheet over the screen with a button to shut it; a page picked from it is shown and the sheet goes; the button shuts it and changes nothing",
    !at0.open && sheet.open && sheet.solid && sheet.box.top <= 12 && sheet.box.left <= 12 && sheet.box.right >= sheet.vw - 12 && sheet.box.bottom >= sheet.vh - 12 && !!sheet.close?.label && sheet.close.shown
      && !after.open && after.picker === picked && !dismissed.open && dismissed.picker === picked, JSON.stringify({ sheet, picked, after: { open: after.open, picker: after.picker }, dismissed: { open: dismissed.open, picker: dismissed.picker } }));
  check("a phone, the docs pane: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};
// ── Insert, dragged into the code (drop-preview.js dragInsert) ──
// Pressed and moved, an Insert carries its code to where it is let go: over the panel the code goes beside the
// pointer, over the code a slot shows where it will land, and it lands there, once; let go anywhere else, or Escape,
// and nothing goes in; a press that does not move is a tap, and inserts under the caret's line. Held at the code's
// edge it scrolls the code, but not when it has only just come in over that edge. With a mouse in both engines; with
// a finger in Chromium alone (Playwright moves a touch only through Chromium's DevTools): there the press is held
// still before the code is picked up, the slot is aimed above the finger, and a swipe that starts on Insert scrolls
// the list it is in.
const insertDragChecks = async (browser) => {
  const CODE = "# one\n# two\n# three\n# four\n# five\n# six\n";
  const { ctx, pg, errors } = await appPage(browser, { ...devices["iPhone 15"] });
  await openPane(pg, "docs");
  await pg.waitForFunction(() => window.sonicPi.docs(), null, { timeout: HANG });
  await pg.evaluate(() => [...document.querySelectorAll("#docs-pane .docs-tabs button")].find((b) => /samples/i.test(b.textContent)).click());
  await pg.waitForSelector("#docs-pane .sample-row", { timeout: HANG }).catch(timedOut);
  // the code as it starts each case, the caret in the middle of line 4 and the code not focused
  const setCode = (code) => pg.evaluate((code) => { const ed = window.sonicPi.editor, v = ed.view; ed.setCode(code); v.dispatch({ selection: { anchor: v.state.doc.line(4).from + 2 } }); v.contentDOM.blur(); v.scrollDOM.scrollTop = 0; }, code);
  const lines = () => pg.evaluate(() => window.sonicPi.editor.view.state.doc.toString().split("\n"));
  await setCode(CODE);
  await settled(pg);
  const ins = await pg.evaluate(() => { const b = document.querySelector("#docs-pane .sample-row .sample-insert"), r = b.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2, code: `sample ${b.closest(".sample-row").querySelector("pre").textContent}` }; });
  // the page between lines 2 and 3 of the code; the code's box; and the line a finger 40 px under that gap is on
  const gap = await pg.evaluate(() => { const v = window.sonicPi.editor.view, a = v.coordsAtPos(v.state.doc.line(2).from), b = v.coordsAtPos(v.state.doc.line(3).from), r = v.scrollDOM.getBoundingClientRect(), y = (a.bottom + b.top) / 2;
    return { x: a.left + 60, y, top: r.top, bottom: r.bottom, fingerLine: v.state.doc.lineAt(v.posAtCoords({ x: a.left + 60, y: y + 40 })).number }; });
  // the slot (the line it stands under and what it says: not its box, which glides from gap to gap), the code carried
  // beside the pointer, and the button held
  const look = () => pg.evaluate(() => {
    const v = window.sonicPi.editor.view, s = v.dom.querySelector(".sp-drop-slot"), g = document.querySelector(".sp-carried");
    return { slot: s ? { under: s.previousElementSibling?.textContent ?? null, says: s.textContent } : null, carried: g && !g.hidden ? g.textContent : null, lifted: !!document.querySelector(".sp-lifted"), left: !!g };
  });
  // the code as it should be after a drop: the line the slot stood under, then what was carried, and that once in all
  const landedUnder = (after, under, code) => !!under && after[after.indexOf(under) + 1] === code && after.filter((l) => l === code).length === 1;

  // ── a mouse ──
  await pg.mouse.move(ins.x, ins.y);
  await pg.mouse.down();
  await pg.mouse.move(ins.x - 30, ins.y - 20, { steps: 3 });
  await twoFrames(pg);
  const overPanel = await look();
  await pg.mouse.move(gap.x, gap.y, { steps: 10 });
  await twoFrames(pg);
  const overCode = await look();
  await pg.mouse.up();
  await twoFrames(pg);
  const dropped = await lines(), afterDrop = await look();
  check("a phone, Insert dragged with a mouse: over the panel its code goes beside the pointer, over the code a slot shows where it will land, and let go it lands there, once, the panel still open",
    overPanel.lifted && overPanel.carried === ins.code && !overPanel.slot && !!overCode.slot && overCode.slot.says === ins.code && overCode.carried === null
      && landedUnder(dropped, overCode.slot.under, ins.code) && !afterDrop.lifted && !afterDrop.slot && !afterDrop.left && (await pg.evaluate(() => document.body.dataset.drawer)) === "docs",
    JSON.stringify({ overPanel, overCode, dropped, afterDrop }));
  // let go over the panel, and Escape over the code: nothing, and the click that ends the drag is no Insert either
  await setCode(CODE); await twoFrames(pg);
  await pg.mouse.move(ins.x, ins.y); await pg.mouse.down();
  await pg.mouse.move(ins.x - 60, ins.y - 30, { steps: 4 }); await pg.mouse.up(); await twoFrames(pg);
  const besidePanel = await lines();
  await pg.mouse.move(ins.x, ins.y); await pg.mouse.down();
  await pg.mouse.move(gap.x, gap.y, { steps: 10 }); await twoFrames(pg);
  const beforeEscape = await look();
  await pg.keyboard.press("Escape"); await twoFrames(pg);
  const escaped = await look();
  await pg.mouse.up(); await twoFrames(pg);
  const afterEscape = await lines();
  check("a phone, Insert dragged with a mouse and let go over the panel, or Escape pressed over the code: nothing goes in, the slot goes and the panel stays open",
    besidePanel.join("\n") === CODE && !!beforeEscape.slot && !escaped.slot && !escaped.lifted && !escaped.left && afterEscape.join("\n") === CODE && (await pg.evaluate(() => document.body.dataset.drawer)) === "docs",
    JSON.stringify({ besidePanel, beforeEscape, escaped, afterEscape }));
  // a click: under the caret's line, once
  await pg.mouse.click(ins.x, ins.y); await twoFrames(pg);
  const clicked = await lines();
  check("a phone, Insert clicked: the code goes under the caret's line, once", clicked[4] === ins.code && clicked.filter((l) => l === ins.code).length === 1, JSON.stringify(clicked));
  // the code's edges: coming in over the bottom edge does not scroll it; brought back to the edge from inside, it does
  await setCode(Array.from({ length: 60 }, (_, i) => `# ${i + 1}`).join("\n") + "\n"); await settled(pg);
  const scrolled = () => pg.evaluate(() => window.sonicPi.editor.view.scrollDOM.scrollTop);
  await pg.mouse.move(ins.x, ins.y); await pg.mouse.down();
  await pg.mouse.move(gap.x, gap.bottom - 8, { steps: 6 });
  for (let i = 0; i < 6; i++) await twoFrames(pg);
  const cameIn = await scrolled();
  await pg.mouse.move(gap.x, (gap.top + gap.bottom) / 2, { steps: 4 });
  await pg.mouse.move(gap.x, gap.bottom - 8, { steps: 4 });
  const edged = await pg.waitForFunction(() => window.sonicPi.editor.view.scrollDOM.scrollTop > 40, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  await pg.keyboard.press("Escape"); await pg.mouse.up(); await twoFrames(pg);
  check("a phone, Insert dragged with a mouse to the code's bottom edge: coming in over it the code stays still; brought back to it from inside, the code scrolls",
    cameIn === 0 && edged, JSON.stringify({ cameIn, edged, now: await scrolled() }));

  // ── a finger (Chromium) ──
  if (engine === "chromium") {
    await setCode(CODE); await settled(pg);
    const cdp = await ctx.newCDPSession(pg);
    const touch = (type, x, y) => cdp.send("Input.dispatchTouchEvent", { type, touchPoints: type === "touchEnd" ? [] : [{ x, y }] });
    const listScroll = () => pg.evaluate(() => { let el = document.querySelector("#docs-pane .sample-row"); while (el && !(el.scrollHeight > el.clientHeight + 2 && /(auto|scroll)/.test(getComputedStyle(el).overflowY))) el = el.parentElement; return el?.scrollTop ?? null; });
    // From here this page runs on Playwright's fake clock, so the hold before a touch picks the code up (300 ms) is
    // exactly that on any machine. No waitForFunction or settled from here: they wait on frames, which it holds too.
    const t0 = Date.now();
    await pg.clock.install({ time: t0 });
    await pg.clock.pauseAt(t0 + 1000);
    const frames = () => pg.clock.runFor(50);
    // held still: not picked up at 250 ms, picked up by 350; carried over the panel, then over the code; let go
    const listBefore = await listScroll();
    await touch("touchStart", ins.x, ins.y);
    await pg.clock.runFor(250);
    const early = await look();
    await pg.clock.runFor(100);
    const held = await look();
    await touch("touchMove", ins.x - 30, ins.y - 40); await frames();
    const fingerOverPanel = await look();
    const fingerY = gap.y + 40;
    for (let i = 1; i <= 6; i++) await touch("touchMove", ins.x + ((gap.x - ins.x) * i) / 6, ins.y - 40 + ((fingerY - ins.y + 40) * i) / 6);
    await frames();
    const fingerOverCode = await look();
    await touch("touchEnd"); await frames();
    const fingerDropped = await lines(), listAfter = await listScroll();
    const keyboard = await pg.evaluate(() => document.body.classList.contains("kbd-open"));
    const slotUnder = fingerOverCode.slot ? CODE.split("\n").indexOf(fingerOverCode.slot.under) + 1 : 0;   // the number of the line the slot stands under
    check("a phone, Insert held still a moment with a finger, then carried: over the panel its code goes beside the finger, over the code the slot shows above the finger (two lines and more over the line the finger is on), and let go it lands there, once; the list does not scroll under it and no keyboard comes up",
      !early.lifted && held.lifted && fingerOverPanel.carried === ins.code && !!fingerOverCode.slot && fingerOverCode.carried === null && slotUnder >= 1 && slotUnder <= gap.fingerLine - 2
        && landedUnder(fingerDropped, fingerOverCode.slot.under, ins.code) && listAfter === listBefore && !keyboard,
      JSON.stringify({ early: early.lifted, held: held.lifted, fingerOverPanel, fingerOverCode, slotUnder, fingerLine: gap.fingerLine, fingerDropped, listBefore, listAfter, keyboard }));
    // held and let go where it was: nothing, and the tap that ends it is no Insert
    await setCode(CODE); await frames();
    await touch("touchStart", ins.x, ins.y); await pg.clock.runFor(350);
    await touch("touchEnd"); await frames();
    const heldOnly = await lines();
    // a tap: under the caret's line, once
    await setCode(CODE); await frames();
    await touch("touchStart", ins.x, ins.y); await touch("touchEnd"); await frames();
    const fingerTapped = await lines();
    check("a phone, Insert held and let go where it was puts nothing in; tapped, it puts the code under the caret's line, once",
      heldOnly.join("\n") === CODE && fingerTapped[4] === ins.code && fingerTapped.filter((l) => l === ins.code).length === 1, JSON.stringify({ heldOnly, fingerTapped }));
    // a swipe that starts on Insert, before the hold is up: the list scrolls, and nothing is picked up or put in
    await setCode(CODE); await frames();
    const swipeFrom = await listScroll();
    await touch("touchStart", ins.x, ins.y);
    for (let i = 1; i <= 8; i++) await touch("touchMove", ins.x, ins.y - i * 20);
    const swiping = await look();
    await touch("touchEnd");
    await pg.clock.runFor(400);
    // the scroll is the compositor's, which the page's clock does not hold: asked from here until it has moved (no page
    // given to until: its frames are held by the page's clock too)
    const swipeTo = (await until(async () => { const s = await listScroll(); return s > swipeFrom ? s : 0; })) || await listScroll();
    const swiped = await lines();
    check("a phone, a swipe that starts on Insert scrolls the list, and picks nothing up or puts anything in",
      !swiping.lifted && !swiping.left && swipeTo > swipeFrom && swiped.join("\n") === CODE, JSON.stringify({ swiping, swipeFrom, swipeTo, swiped }));
  }
  check("a phone, Insert dragged: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};
// ── An instrument's card on a narrow page: its controls given the room the card has ──
// Nothing hangs out of the card or is cut short: every dial's name is whole, its number is under its ring (no ring
// holds "10000", and a thumb on the ring hides what is in it), an FX's In row runs across the card with its switch
// inside it, and its own dials and Out share a row that fills the card. In its place the card is Basic; its bar's
// Maximise (every card has it: ui/card.js) makes it the screen, with All its dials, and Minimise puts it back.
// The page's server not reached as the editor first shows, and reached again after. A page of the site is over the
// editor as the page loads, so the editor's runtime and its completion's data have not been fetched (main.js
// wakeEditor); every request is then refused, as by a stopped server (the context's route), and the site page is
// closed. Nothing here waits an amount of time: the waits are for the status line's error, for the refused request for
// the completion's data and, once the route is removed, for the list and for the program's line in the log.
// A route set or removed reaches Chromium's page a moment after Playwright says it has (in CI the page's first requests
// got through one just set), so the page itself is asked until it is so: `file` refused, or reached.
const serverIs = (pg, refused, file = "live-core.js") => until(() => pg.evaluate(([refused, file]) => fetch(file, { cache: "no-store" }).then(() => !refused, () => refused), [refused, file]), pg);
const lostServerChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage();
  const errors = [], refused = [];
  pg.on("pageerror", (e) => errors.push(e.message));
  ctx.on("requestfailed", (r) => refused.push(r.url().replace(BASE, "")));
  await pg.goto(BASE + "examples.html");
  await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
  await ctx.route("**/*", (route) => route.abort("connectionrefused"));
  await serverIs(pg, true);
  await pg.keyboard.press("Escape");   // the site page closed: the editor shows, and its runtime and its data are fetched
  await pg.waitForFunction(() => /could not load/.test(document.getElementById("status-engine").textContent), null, { timeout: HANG }).catch(timedOut);
  await until(async () => refused.includes("data/completion.json"), pg);
  const lost = await pg.evaluate(() => ({ status: document.getElementById("status-engine").textContent, data: window.sonicPi.api.loaded }));
  check("the server not reached as the editor first shows: the status line gives the runtime's load error, and the completion has no data",
    /could not load/.test(lost.status) && lost.data === false && ["sonic_pi.js", "live-worker.js", "data/completion.json"].every((f) => refused.includes(f)), `${lost.status}; data ${lost.data}; refused ${refused.join(" ")}`);
  await ctx.unroute("**/*");
  await serverIs(pg, false);
  // `sample ` typed, where a list opens: the data is fetched again, and the list opens once it has loaded
  await pg.evaluate(() => { const ed = window.sonicPi.editor; ed.setCode(""); ed.view.focus(); });
  await pg.keyboard.type("sample ");
  const listed = await pg.waitForFunction(() => {
    const ed = window.sonicPi.editor, tip = ed.view.root.querySelector(".cm-tooltip-autocomplete");
    return ed.completionStatus() === "active" && !!tip && !tip.classList.contains("cm-tooltip-autocomplete-disabled") && !!tip.querySelector("li[aria-selected]");
  }, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  const first = await pg.evaluate(() => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete li[aria-selected]")?.textContent.trim() ?? null);
  check("the server reached again: typing `sample ` fetches the completion's data, and the list opens", listed && /^:\w+/.test(first ?? ""), `listed ${listed}, first ${first}`);
  // a Run: the runtime is loaded from the start (its module imported under another address, main.js
  // needEngineModule), and the program plays
  await pg.keyboard.press("Escape");
  await pg.evaluate(() => window.sonicPi.editor.setCode('puts "back"'));
  await pg.click("#btn-run");
  const printed = await pg.waitForFunction(() => [...document.getElementById("log").shadowRoot.querySelectorAll(".log-line")].some((l) => l.textContent.trim().replace(/^"(.*)"$/s, "$1") === "back"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  const back = await pg.evaluate(() => ({ status: document.getElementById("status-engine").textContent, error: !document.getElementById("error-pane").hidden, worker: !!window.sonicPi.session?.bridge }));
  check("…and a Run loads the runtime and plays", printed && back.status === "running" && !back.error, `printed ${printed}; ${JSON.stringify(back)}`);
  check("the page throws no errors through the loss of its server and its return", errors.length === 0, errors.join("; "));
  await ctx.close();
};
// The server lost part way: sonic_pi.js arrives, and what it imports does not. A browser keeps a module's failed fetch
// for the life of the page, so a Run that asked for those again at the same addresses failed until a reload.
const partLoadedChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage(), errors = [], arrived = [];
  // WebKit reports on the page, in these words, that the runtime's worker did not load: live-core.js is the worker's too
  pg.on("pageerror", (e) => { if (e.message !== "Importing a module script failed.") errors.push(e.message); });
  ctx.on("requestfinished", (r) => arrived.push(r.url().replace(BASE, "")));
  await pg.goto(BASE + "examples.html");
  await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
  const parts = /\/(supersonic|gui-stream|live-core)\.js(\?|$)/;
  await ctx.route(parts, (route) => route.abort("connectionrefused"));
  await serverIs(pg, true);
  await pg.keyboard.press("Escape");
  const lost = await pg.waitForFunction(() => /could not load/.test(document.getElementById("status-engine").textContent), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  const part = arrived.includes("sonic_pi.js");
  await ctx.unroute(parts);
  await serverIs(pg, false);
  await pg.evaluate(() => window.sonicPi.editor.setCode('puts "back"'));
  await pg.click("#btn-run");
  const printed = await pg.waitForFunction(() => [...document.getElementById("log").shadowRoot.querySelectorAll(".log-line")].some((l) => l.textContent.trim().replace(/^"(.*)"$/s, "$1") === "back"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  const status = await pg.evaluate(() => document.getElementById("status-engine").textContent);
  check("the server lost with the runtime part loaded, and reached again: a Run loads the rest and plays", lost && part && printed && status === "running" && !errors.length, JSON.stringify({ lost, part, printed, status, errors }));
  await ctx.close();
};
// A context's pages as a plugin's are, with no instance behind them: `place` is where the last window was left, handed
// over before the page as lib.rs does (its head reads it), and what the page says to its plugin goes in window.__posts.
const asPlugin = (ctx, place) => ctx.addInitScript((place) => {
  window.__posts = [];
  window.__sonicPiPluginPlace = place;
  window.__sonicPiPlugin = { version: "0.0.0", format: "VST", place, listen() { return () => {}; }, post(m) { window.__posts.push(m); } };
  try { localStorage.setItem("sp-help-seen", "true"); } catch {}
}, place);
// The code's text, in a plugin's window that reopens on a page of the site while lines flash. Until that page is there
// the window is covered (style.css html.returning). Hidden with `visibility` instead, as it was at first, WebKit did
// not draw the code's text again once it was shown: line numbers and flashes, and no code (in Live, 11 December 2026).
// It took lines flashing while it was hidden, and then at least one always lit, as a playing piece's are: with every
// line out at once the text came back. So the tutorial's page is held back here until lines flash behind the cover,
// each before the last one is out, and then the window goes to the code.
// The text is looked for in the browser's recording of what it shows (page.screencast). A screenshot is painted afresh,
// and has the text in it even when the window does not.
const reopenChecks = async (browser) => {
  const size = { width: 1000, height: 600 };
  const ctx = await browser.newContext({ ...HTTPS, viewport: size });
  ctx.setDefaultTimeout(HANG);
  await asPlugin(ctx, "tutorial.html");
  let asked = false, letGo;
  const go = new Promise((r) => { letGo = r; });
  await ctx.route((url) => url.pathname.endsWith("/tutorial.html"), async (route) => { asked = true; await go; await route.continue(); });
  const pg = await ctx.newPage();
  await pg.goto(BASE + "code.html", { waitUntil: "commit" });
  await pg.waitForFunction(() => !!window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
  await until(async () => asked, pg);
  // code longer than the editor is tall (it scrolls), and from here on lines 2 to 5 lit in turn, the next as the last
  // one lit is half way out (Flash fade at its longest, so a slow machine's late frame does not let them all go out)
  await pg.evaluate((fade) => {
    const ed = window.sonicPi.editor;
    ed.setFlashFade(fade);
    ed.setCode(Array.from({ length: 60 }, (_, i) => `play ${i + 40}, release: 0.25, amp: 0.5`).join("\n"));
    const fades = () => [...document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-flash-wash")].flatMap((el) => el.getAnimations()).map((a) => a.effect.getComputedTiming()).filter((t) => t.progress != null);
    window.__flashing = () => fades().length;
    let n = 0;
    const again = () => { if (!fades().some((t) => t.localTime < t.duration / 2)) ed.flashLine(2 + (n++ % 4)); requestAnimationFrame(again); };
    again();
  }, FLASH_FADE.most);
  await pg.waitForFunction(() => window.__flashing() > 1, null, { timeout: HANG }).catch(timedOut);
  await twoFrames(pg);
  const covered = await pg.evaluate(() => {
    const at = [0.02, 0.25, 0.5, 0.75, 0.98], seen = new Set();
    for (const x of at) for (const y of at) { const el = document.elementFromPoint(x * innerWidth, y * innerHeight); if (el !== document.documentElement) seen.add(el?.id || el?.tagName); }
    return { returning: document.documentElement.classList.contains("returning"), editor: getComputedStyle(document.getElementById("editor-mount")).visibility, seen: [...seen] };
  });
  check("in the plugin, a window on its way to a page of the site is covered, and the editor under the cover is not hidden",
    asked && covered.returning && covered.editor === "visible" && covered.seen.length === 0, JSON.stringify(covered));
  letGo();
  await pg.waitForFunction(() => !document.documentElement.classList.contains("returning") && document.body.classList.contains("info-open"), null, { timeout: HANG }).catch(timedOut);
  await pg.click("#site-nav .sn-code");
  await pg.waitForFunction(() => !document.body.classList.contains("info-open"), null, { timeout: HANG }).catch(timedOut);
  await twoFrames(pg);
  // lines 6 to 10: neither the caret's nor the one that flashes, so only their numbers and their text are drawn there
  const boxes = await pg.evaluate(() => {
    const v = window.sonicPi.editor.view, box = (n) => v.coordsAtPos(v.state.doc.line(n).from), top = box(6).top, bottom = box(10).bottom, x = box(6).left;
    const nums = v.dom.querySelector(".cm-lineNumbers").getBoundingClientRect();
    return { text: { x, top, right: x + 150, bottom }, numbers: { x: nums.left, top, right: nums.right, bottom } };
  });
  // how far apart the lightest and the darkest pixel in each box are, of 255, in the latest frame recorded. The frames
  // are JPEGs, read in a page of their own.
  let frame = null;
  await pg.screencast.start({ size, onFrame: ({ data }) => { frame = data; } });
  const rctx = await browser.newContext(), reader = await rctx.newPage();
  const look = () => frame && reader.evaluate(async ({ jpeg, width, boxes }) => {
    const im = await createImageBitmap(new Blob([Uint8Array.from(atob(jpeg), (c) => c.charCodeAt(0))], { type: "image/jpeg" }));
    const c = new OffscreenCanvas(im.width, im.height).getContext("2d"), s = im.width / width;
    c.drawImage(im, 0, 0);
    return Object.fromEntries(Object.entries(boxes).map(([k, b]) => {
      const px = c.getImageData(b.x * s, b.top * s, (b.right - b.x) * s, (b.bottom - b.top) * s).data;
      let lo = 255, hi = 0;
      for (let i = 0; i < px.length; i += 4) { const l = 0.3 * px[i] + 0.6 * px[i + 1] + 0.1 * px[i + 2]; if (l < lo) lo = l; if (l > hi) hi = l; }
      return [k, Math.round(hi - lo)];
    }));
  }, { jpeg: frame.toString("base64"), width: size.width, boxes });
  let seen = null;
  const drawn = await until(async () => { seen = await look(); return !!seen && seen.numbers > 25 && seen.text > 60; }, pg);
  check("…and once it is at the code, the code's text is on the screen", drawn, `contrast: ${JSON.stringify(seen)}`);
  await pg.screencast.stop();
  await rctx.close();
  await ctx.close();
};
// A lit shape the editor no longer draws has had every animation it was given cancelled, and one still drawn has one
// going on each of its parts, those before it cancelled. WebKit keeps an animation until it is cancelled, ended or
// not, filling or not, its element gone or not, and walks every one it keeps each time it works out the page's
// styles: a plugin's page open ten hours in Live drew at 10 to 15 frames a second, 1.9 GB, most of each frame in that
// (14 December 2026). A live loop's header and end held lit, and a long note in it held lit too, each hit at every
// round (no line next to the note lit: its outline, and so its shape, stays as it is); two lines below it lit at
// moments of their own, each out again before it is next lit: its
// shape goes from the page when it goes out, and a new one is drawn when it is lit again. Flash glow on code on (a
// line's shape has a glow, a loop's does not), and Run's colour on every edge once. Counted,
// not timed, on Playwright's fake clock in a context of its own (its clock holds every page in a context). A page's
// animations run on the browser's own clock, not on Playwright's, so each moment's are ended by the check as the
// moment passes: none ends by itself, and one the flash left to end by itself would have been cancelled at its
// next hit as still under way.
// In the plugin, About has a History tab with the plugin's changelog (app/plugin/CHANGELOG.md, build-info.mjs), as the
// desktop app's About has its History. A link in its list of versions scrolls to that version and leaves About open
// (main.js's info-page click handler finds the changelog's <a name> anchors). The web app has no History tab.
const historyChecks = async (browser) => {
  for (const plugin of [true, false]) {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1440, height: 900 } });
    ctx.setDefaultTimeout(HANG);
    if (plugin) await asPlugin(ctx, "");
    const pg = await ctx.newPage();
    const errors = [];
    pg.on("pageerror", (e) => errors.push(e.message));
    await pg.goto(BASE + "code.html");
    await pg.click("#btn-info");
    await pg.waitForSelector("#about-overlay:not([hidden]) #info-page");
    const tab = await pg.$('#about-overlay [data-info="history"]');
    if (!plugin) {
      check("on the web, About has no History tab", !tab, JSON.stringify({ tab: !!tab }));
      await ctx.close();
      continue;
    }
    if (tab) await tab.click();
    const loaded = tab && await pg.waitForFunction(() => /Version 6\.0\.0/.test(document.getElementById("info-page").textContent), null, { timeout: HANG }).then(() => true, () => false);
    let jumped = null;
    if (loaded) {
      await pg.click('#info-page a[href="#v6.0.0"]');
      // scrollIntoView is synchronous: the target is in place by the time the click's handler returns
      jumped = await pg.evaluate(() => {
        const page = document.getElementById("info-page"), at = page.querySelector('a[name="v6.0.0"]');
        const top = at ? at.getBoundingClientRect().top - page.getBoundingClientRect().top : null;
        return { open: !document.getElementById("about-overlay").hidden, scrolled: page.scrollTop, top };
      });
    }
    const ok = !!tab && loaded && jumped?.open && jumped.scrolled > 0 && jumped.top !== null && Math.abs(jumped.top) < 40;
    check("in the plugin, About's History tab shows the plugin's changelog, and a version in its list scrolls to that version with About still open",
      ok, JSON.stringify({ tab: !!tab, loaded, jumped }));
    check("no uncaught errors in About's History", errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
};

// Going from page to page by the bar, the headline stays where it is on Learn, Tutorial and Support: the same left edge,
// height and size of letters on each (site.css .wrapper:has(h1)), in a tall window too. Home and Plugin open in ways of
// their own. And the tops of all three of the home page's cards are on a laptop's first screen: each one's name, price and where it runs.
const headlineChecks = async (browser) => {
  for (const [width, height] of [[1920, 1300], [1440, 900], [834, 1112], [390, 844]]) {
    const pg = await browser.newPage({ ...HTTPS, viewport: { width, height } });
    pg.setDefaultTimeout(HANG);
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector(".way-cards.wc-drawn", { timeout: HANG }).catch(timedOut);
    // where the headline starts, as drawn, so a zoomed page counts too (the tutorial's): the left of the chapter icon
    // before a tutorial chapter's title (build-site.mjs tutorialBody), or else of the first letter; the top and height
    // of the first letter
    const headline = () => pg.evaluate(() => {
      const h = document.querySelector(".site-body:not([hidden]) .ic-main h1"), words = h && document.createTreeWalker(h, NodeFilter.SHOW_TEXT).nextNode();
      if (!words) return null;
      const letter = document.createRange();
      letter.setStart(words, 0);
      letter.setEnd(words, 1);
      const { left, top, height } = letter.getBoundingClientRect(), icon = h.querySelector(":scope > .tut-title-icon");
      return [icon ? icon.getBoundingClientRect().left : left, top, height].map((v) => Math.round(v * 10) / 10);
    });
    // the room the page keeps for the bar above it (--strip-h, main.js placeInfo) against the bar's own height
    const barRoom = () => pg.evaluate(() => {
      const strip = document.getElementById("site-strip"), shown = getComputedStyle(strip).display !== "none";
      return [parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--strip-h")) || 0, shown ? strip.getBoundingClientRect().height : 0].map((v) => Math.round(v * 10) / 10);
    });
    const at = { home: await headline() }, room = { home: await barRoom() };
    if (width === 1440) {
      const room = await pg.evaluate(() => ({ cards: Math.max(...[...document.querySelectorAll(".way-card .wc-lead")].map((c) => c.getBoundingClientRect().bottom)), foot: document.getElementById("info-body").getBoundingClientRect().bottom }));
      check("home page at 1440 by 900: all three cards' names, prices and where they run are on the first screen", room.cards > 0 && room.cards <= room.foot, JSON.stringify(room));
    }
    for (const tab of ["learn", "tutorial", "support", "plugin"]) {
      await tap(pg, tab === "tutorial" ? ".learn-tut-card" : `#site-nav .ic-tab[data-tab="${tab}"]`);   // the tutorial from Learn, as on a phone, whose bar has no word for it
      await pg.waitForFunction((t) => location.pathname.endsWith(`${t}.html`) && document.querySelector(".site-body:not([hidden]) .ic-page")?.dataset.tab === t, tab, { timeout: HANG }).catch(timedOut);
      await settled(pg);
      at[tab] = await headline();
      room[tab] = await barRoom();
    }
    check(`at ${width}px the headline is in one place, and one size, on Learn, Tutorial and Support, and there is one on Home and Plugin`,
      Object.values(at).every(Boolean) && [at.tutorial, at.support].every((one) => one.every((v, i) => Math.abs(v - at.learn[i]) < 1)), JSON.stringify(at));
    // The bar is one line on every page, so one height. It had a second line on some, 8px taller, and a timer that
    // measured it now and then did so before that line was in: Learn's headline sat 8px high until the timer's next
    // turn (WebKit, 21 Dec 2026). The timer is gone.
    check(`at ${width}px the room kept for the bar above the page is the bar's height, one height on Home, Learn, Tutorial, Support and Plugin`,
      Object.values(room).every(([kept, bar]) => bar > 0 && Math.abs(kept - bar) < 0.5 && Math.abs(bar - room.home[1]) < 0.5), JSON.stringify(room));
    if (width === 390) {
      // and the room follows the bar as it grows (a reader's bigger text) and shrinks back: nothing but the bar's ResizeObserver
      // measures it now (main.js), so each is looked at two frames after the change
      const taller = async (px) => { await pg.evaluate((px) => { document.querySelector("#site-strip .pb-row").style.paddingBottom = `${px}px`; }, px); await twoFrames(pg); return barRoom(); };
      const one = await taller(0), two = await taller(8), back = await taller(0);
      check("at 390px the room kept for the bar follows it as it grows and shrinks back",
        two[1] > one[1] + 4 && back[1] === one[1] && [one, two, back].every(([kept, bar]) => Math.abs(kept - bar) < 0.5), JSON.stringify({ one, two, back }));
    }
    await pg.close();
  }
};

// The home page's three cards (way-cards.js), laid out by the room they have (site.css @container hero): on a laptop
// and a tablet on its side, all three side by side, the Plugin in the middle; on a narrower tablet and a phone, one under
// another: Web, the Plugin, the App. Each button, name and price inside its card, the Plugin's formats inside its
// card, its code inside its window and big enough to read (at 834 to 1000px the button ran off the card and the code
// shrank to nothing), and each button's words readable on its colour, and each price on its card, in every scheme a
// visit can open in (High Contrast's Download was black on dark olive, and Light's orange Free was faint on cream)
const homeChecks = async (browser) => {
  for (const [width, rows] of [[1440, "web plugin app"], [1024, "web plugin app"], [834, "web, plugin, app"], [390, "web, plugin, app"]]) {
    const pg = await browser.newPage({ ...HTTPS, viewport: { width, height: 900 } });
    pg.setDefaultTimeout(HANG);
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector(".way-cards.wc-drawn", { timeout: HANG }).catch(timedOut);
    const cards = await pg.evaluate(() => [...document.querySelectorAll(".way-card")].map((card) => {
      const at = (el) => el.getBoundingClientRect(), box = at(card), pane = card.querySelector(".wc-pane"), p = pane && at(pane);
      const inside = (el) => { const r = at(el); return r.height > 10 && r.top > box.top && r.bottom < box.bottom && r.left > box.left && r.right < box.right; };
      const name = document.createRange();
      name.selectNodeContents(card.querySelector(".wc-name"));   // its words, which can run past its box
      return { way: card.dataset.way, top: Math.round(at(card.querySelector(".wc-name")).top), left: Math.round(box.left), whole: [...card.querySelectorAll(".wc-go, .wc-name, .wc-cost, .plugin-formats li")].every(inside) && at(name).right <= at(card.querySelector(".wc-cost")).left,
        formats: card.querySelectorAll(".plugin-formats li").length,
        ...(pane && { px: parseFloat(getComputedStyle(pane.querySelector(".wc-code")).fontSize), cut: [...pane.querySelectorAll(".wc-line")].filter((l) => { const r = at(l); return r.right > p.right + 1 || r.bottom > p.bottom + 1; }).length }) };
    }));
    const tops = [...new Set(cards.map((c) => c.top))].sort((a, b) => a - b), plugin = cards.find((c) => c.way === "plugin");
    const laid = tops.map((t) => cards.filter((c) => c.top === t).sort((a, b) => a.left - b.left).map((c) => c.way).join(" ")).join(", ");
    check(`home page at ${width}px: the cards are in rows of ${rows}, each one's name, price and button inside it, and the Plugin's two formats, and its code whole and readable`,
      laid === rows && cards.every((c) => c.whole) && plugin?.formats === 2 && plugin.px >= 6 && plugin.cut === 0, `${laid}: ${JSON.stringify(cards)}`);
    await pg.close();
  }
  // the top bar on a phone: one row, the theme's palette at its end whole, and nothing over its neighbour. In this
  // machine's own font, and with its words set to the widths a Mac's font gives them, then a tenth and a fifth wider, as
  // other phones' fonts draw them. Those are the same on every machine: a share of its own font's width was not (CI's is
  // already a tenth wider than a Mac's). It fits by measuring itself (main.js fitBar)
  const MAC_EMS = { Examples: 4.72, Learn: 2.8, Code: 2.5, Support: 3.97, Plugin: 3.08 };
  for (const width of [320, 360, 375, 390, 393, 402, 440]) {
    const pg = await browser.newPage({ ...HTTPS, viewport: { width, height: 800 } });
    pg.setDefaultTimeout(HANG);
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector("#site-nav .sn-theme", { timeout: HANG }).catch(timedOut);
    for (const wider of [null, 0, 0.1, 0.2]) {
      const fits = await pg.evaluate(async ([wider, ems]) => {
        const words = [...document.querySelectorAll("#site-nav .ic-tab:not(.ic-tab-home)")].filter((t) => t.offsetParent);
        for (const w of words) w.style.letterSpacing = "";
        // the difference shared over its letters, in em: it scales with whatever size the bar gives the words
        if (wider !== null) for (const w of words) {
          const word = w.textContent.trim(), own = w.getBoundingClientRect().width / parseFloat(getComputedStyle(w).fontSize);
          w.style.letterSpacing = `${(ems[word] * (1 + wider) - own) / word.length}em`;
        }
        for (let i = 0; i < 4; i++) await new Promise((done) => requestAnimationFrame(done));   // the bar hears of it, and measures
        const at = [...document.querySelectorAll("#site-nav :is(.sn-stop, .ic-tab, .sn-code, .sn-theme)")].map((e) => [e, e.getBoundingClientRect()]).filter(([, b]) => b.width).sort(([, a], [, b]) => a.left - b.left);
        const boxes = at.map(([, b]) => b);
        return { words: at.filter(([e]) => words.includes(e)).length, home: at.some(([e]) => e.matches(".ic-tab-home")), count: at.length, first: boxes[0].left, last: boxes.at(-1).right,
          closest: Math.min(...boxes.slice(1).map((b, i) => b.left - boxes[i].right)), size: getComputedStyle(words[0]).fontSize, tight: document.getElementById("site-nav").dataset.tight ?? "" };
      }, [wider, MAC_EMS]);
      check(`home page at ${width}px, its words ${wider === null ? "in this machine's font" : wider ? `${wider * 100}% wider than a Mac's` : "as wide as a Mac's"}: the top bar fits, its first and last buttons as far from its ends and none over another`,
        fits.words === 5 && fits.count === (fits.home ? 9 : 8) && fits.first >= 0 && Math.abs(fits.first - (width - fits.last)) < 1 && fits.closest >= 0, JSON.stringify(fits));
    }
    await pg.close();
  }
  for (const [scheme, options] of [["Dark", { colorScheme: "dark" }], ["Light", { colorScheme: "light" }], ["High Contrast", { colorScheme: "light", contrast: "more" }]]) {
    const pg = await browser.newPage({ ...HTTPS, ...options });
    pg.setDefaultTimeout(HANG);
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector(".way-cards.wc-drawn", { timeout: HANG }).catch(timedOut);
    const words = await pg.evaluate(() => {
      const ink = document.createElement("canvas").getContext("2d", { willReadFrequently: true });
      const rgb = (c) => { ink.clearRect(0, 0, 1, 1); ink.fillStyle = c; ink.fillRect(0, 0, 1, 1); const [r, g, b] = ink.getImageData(0, 0, 1, 1).data; return { r, g, b }; };   // a color-mix() is given as color(srgb …)
      const style = (card, sel) => getComputedStyle(card.querySelector(sel));
      const ground = (face) => { const over = getComputedStyle(face, "::after"); return (over.content === "none" ? getComputedStyle(face) : over).backgroundColor; };   // the Plugin's is over its foil
      return [...document.querySelectorAll(".way-card")].flatMap((card) => [
        [card.querySelector(".wc-go").textContent, rgb(style(card, ".wc-go").color), rgb(style(card, ".wc-go").backgroundColor)],
        [`${card.dataset.way}'s price`, rgb(style(card, ".wc-cost").color), rgb(ground(card.querySelector(".wc-face")))]]);
    });
    const ratios = words.map(([what, on, ground]) => [what, +contrastRatio(on, ground).toFixed(1)]);
    check(`home page in ${scheme}: each card's button and price read at 3:1 or more`, ratios.length === 6 && ratios.every(([, r]) => r >= 3), JSON.stringify(ratios));
    await pg.close();
  }
};

// The scope over the home page's three cards (hero-scope.js): at the top of the page pink over blue, flat at both sides and
// clear of the cards; scrolling moves its bars, the same way each time; a card pointed at, or reached by the keyboard,
// turns it that card's colour and the mouse moving over it moves its bars; it is drawn in a new theme's
// colours; and with Reduce motion the scrolling leaves it alone. The cards' buttons are level and on the first screen,
// and change under the mouse
const heroScopeChecks = async (browser) => {
  const open = async ({ scheme, ...options } = {}) => {
    const pg = await browser.newPage({ ...HTTPS, viewport: { width: 1440, height: 900 }, colorScheme: "light", reducedMotion: "no-preference", ...options }), errors = [];
    if (scheme) await pg.addInitScript(([key, value]) => localStorage.setItem(key, value), ["sp-theme", JSON.stringify({ scheme })]);
    pg.setDefaultTimeout(HANG);
    pg.on("pageerror", (e) => errors.push(e.message));
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector(".way-cards.wc-drawn", { timeout: HANG }).catch(timedOut);
    await pg.evaluate(() => {
      // what is drawn: each half's solid colours, named by the card they are, the bars' heights across it, and where it ends
      window.scopeNow = () => {
        const canvas = document.querySelector(".ws-canvas"), g = canvas.getContext("2d"), { width: w, height: h } = canvas, { data } = g.getImageData(0, 0, w, h), mid = Math.round(h / 2);
        const ink = new OffscreenCanvas(1, 1).getContext("2d", { willReadFrequently: true });
        const ways = [...document.querySelectorAll(".way-card")].map((c) => { ink.fillStyle = getComputedStyle(c).getPropertyValue("--c"); ink.fillRect(0, 0, 1, 1); return [[...ink.getImageData(0, 0, 1, 1).data].slice(0, 3), c.dataset.way]; });   // within a shade: a peak under a fading step is mixed with its own colour
        const half = (from, to) => { const seen = new Set(); for (let i = from * w * 4; i < to * w * 4; i += 4) if (data[i + 3] === 255) seen.add(ways.find(([rgb]) => rgb.every((v, c) => Math.abs(v - data[i + c]) < 4))?.[1] ?? "other"); return [...seen].sort().join(" "); };
        const heights = Array.from({ length: w }, (_, x) => { let n = 0; for (let y = mid - 1; y >= 0; y--) if (data[(y * w + x) * 4 + 3] === 255) n++; return n; });
        return { up: half(0, mid - 4), down: half(mid + 4, h), sides: Math.max(...heights.slice(0, Math.floor(w * 0.02)), ...heights.slice(-Math.floor(w * 0.02))) / h, tallest: Math.max(...heights) / h, heights: heights.join(),
          clear: Math.min(...[...document.querySelectorAll(".way-card")].map((c) => c.getBoundingClientRect().top)) - canvas.getBoundingClientRect().bottom };
      };
      window.scrollHome = (to) => { for (const s of document.querySelectorAll(".ic-main, .ic-body")) s.scrollTop = to; };
    });
    await twoFrames(pg);
    return { pg, errors };
  };
  const now = (pg) => pg.evaluate(() => window.scopeNow()), said = ({ heights, ...rest }) => JSON.stringify(rest);
  const scroll = async (pg, to) => { await pg.evaluate((y) => window.scrollHome(y), to); await twoFrames(pg); return now(pg); };
  const turns = (pg, up, down) => pg.waitForFunction(([u, d]) => { const s = window.scopeNow(); return s.up === u && s.down === d; }, [up, down], { timeout: HANG }).then(() => true, () => false);
  // still for 12 frames together, and what is drawn then
  const stops = (pg) => pg.evaluate(async () => { let was = null, same = 0; while (same < 12) { await new Promise((r) => requestAnimationFrame(r)); const { heights } = window.scopeNow(); same = heights === was ? same + 1 : 0; was = heights; } return was; });
  const boxes = (pg) => pg.evaluate(() => { for (const e of document.querySelectorAll(".way-scope .way-card > *")) for (const a of e.getAnimations()) a.finish(); return [...document.querySelectorAll(".way-scope .wc-face, .way-scope .wc-edge")].map((e) => { const r = e.getBoundingClientRect(); return [r.left, r.top]; }).join(" "); });
  const rests = (pg, at) => pg.waitForFunction((w) => window.scopeNow().heights === w, at, { timeout: HANG }).then(() => true, () => false);
  {
    const { pg, errors } = await open();
    const top = await now(pg);
    check("the home page's scope is pink over blue at the top of the page, flat at both sides and clear of the cards", top.up === "web" && top.down === "plugin" && top.sides < 0.03 && top.tallest > 0.2 && top.clear >= -1, said(top));
    const down = await scroll(pg, 120), back = await scroll(pg, 0);
    check("scrolling moves the bars of the home page's scope, and scrolling back puts them back", down.heights !== top.heights && back.heights === top.heights, `${down.heights !== top.heights} ${back.heights === top.heights}`);
    const placed = await boxes(pg);
    for (const way of ["app", "web", "plugin"]) {
      await pg.locator(`.way-card[data-way="${way}"] .wc-name`).hover();
      check(`pointing at the ${way} card turns the home page's scope its colour`, await turns(pg, way, way), said(await now(pg)));
      check(`and with the mouse still on the ${way} card, the scope's bars are where the scrolling has them`, await rests(pg, top.heights) && await stops(pg) === top.heights);
      const { x, y } = await pg.locator(`.way-card[data-way="${way}"] .wc-name`).boundingBox();
      await pg.mouse.move(x + 60, y + 60, { steps: 6 });
      const there = await stops(pg);
      await pg.mouse.move(x + 60, y + 150, { steps: 6 });
      const further = await stops(pg);
      check(`and moving the mouse over the ${way} card moves them, and they stop when it does`, there !== top.heights && further !== there);
      check(`and the cards stay where they are, the ${way} card pointed at`, await boxes(pg) === placed, `${placed} | ${await boxes(pg)}`);
    }
    await pg.mouse.move(2, 2);
    check("with no card pointed at, the home page's scope is pink over blue again, its bars back where they were", await turns(pg, "web", "plugin") && await rests(pg, top.heights), said(await now(pg)));
    await pg.keyboard.press("Tab");
    await pg.locator('.way-card[data-way="app"]').focus();
    check("a card reached by the keyboard turns the home page's scope its colour", await turns(pg, "app", "app"), said(await now(pg)));
    await pg.evaluate(() => document.activeElement.blur());
    const inkOf = () => pg.evaluate(() => getComputedStyle(document.querySelector('.way-card[data-way="plugin"]')).getPropertyValue("--c")), inkWas = await inkOf();
    await pg.emulateMedia({ colorScheme: "dark" });
    await pg.waitForFunction((was) => getComputedStyle(document.querySelector('.way-card[data-way="plugin"]')).getPropertyValue("--c") !== was, inkWas, { timeout: HANG }).catch(timedOut);
    check("the home page's scope is drawn again in a new theme's colours", await turns(pg, "web", "plugin") && await inkOf() !== inkWas, said(await now(pg)));
    const button = pg.locator('.way-card[data-way="web"] .wc-go');
    const colours = () => button.evaluate((b) => { for (const a of b.getAnimations()) a.finish(); const s = getComputedStyle(b); return `${s.backgroundColor} ${s.color}`; });
    await pg.mouse.move(2, 2);
    const rest = await colours();
    await button.hover();
    const pointed = await colours();
    check("a home page card's button turns white with black words under the mouse in a dark theme", rest !== pointed && pointed === "rgb(255, 255, 255) rgb(0, 0, 0)", JSON.stringify({ rest, pointed }));
    check("no uncaught errors from the home page's scope", errors.length === 0, errors.slice(0, 3).join(" | "));
    await pg.close();
  }
  const themes = new Set();
  for (const scheme of ["light", "dark", "high_contrast", "mild_dark", "phosphor", "signal"]) {
    // some have two colours, not three: the Plugin's card is still like neither of the others, and the scope has the Web's and its
    const { pg } = await open({ scheme });
    const settled = await turns(pg, "web", "plugin"), at = await now(pg), cards = await pg.evaluate(() => [...document.querySelectorAll(".way-card")].map((c) => getComputedStyle(c.querySelector(".wc-edge path")).stroke));
    themes.add(cards.join());
    check(`in the theme ${scheme} the Plugin's card is a colour of its own, and the scope is the Web's over the Plugin's`, cards.length === 3 && cards[1] !== cards[0] && cards[1] !== cards[2] && settled, said(at) + cards);
    await pg.close();
  }
  check("those were six themes, each with its own cards", themes.size === 6, [...themes].join(" | "));
  for (const colorScheme of ["light", "dark"]) {
    const { pg } = await open({ colorScheme });
    const words = await pg.evaluate(() => [...document.querySelectorAll(".way-card .wc-go")].map((b) => getComputedStyle(b).color));
    check(`the three cards' buttons have words of one colour, ${colorScheme}`, words.length === 3 && new Set(words).size === 1, JSON.stringify(words));
    await pg.close();
  }
  for (const [width, height] of [[1440, 900], [1024, 900]]) {
    const { pg } = await open({ viewport: { width, height } });
    const at = await pg.evaluate(() => ({ go: [...document.querySelectorAll(".way-card .wc-go")].map((b) => b.getBoundingClientRect()).map((r) => [r.top, r.bottom]), foot: document.getElementById("info-body").getBoundingClientRect().bottom }));
    check(`home page at ${width} by ${height}: the three cards' buttons are level${width === 1440 ? ", and on the first screen" : ""}`, at.go.length === 3 && at.go.every(([t]) => Math.abs(t - at.go[0][0]) < 0.5) && (width !== 1440 || at.go.every(([, b]) => b <= at.foot)), JSON.stringify(at));
    await pg.close();
  }
  {
    const { pg } = await open({ viewport: { width: 390, height: 844 }, hasTouch: true });
    const top = await now(pg);
    check("on a phone the home page's scope is pink over blue at the top of the page", top.up === "web" && top.down === "plugin" && top.tallest > 0.2, said(top));
    await pg.evaluate(() => { const r = document.querySelector('.way-card[data-way="web"]').getBoundingClientRect(); window.scrollHome(r.top + r.height / 2 - innerHeight / 2); });
    await stops(pg);
    const down = await now(pg);
    check("on a phone the home page's scope keeps its two colours as the page is scrolled to a card, its bars moving", down.up === "web" && down.down === "plugin" && down.heights !== top.heights, said(down));
    await pg.close();
  }
  {
    const { pg } = await open({ reducedMotion: "reduce" });
    const top = await now(pg), down = await scroll(pg, 120);
    check("with Reduce motion, scrolling leaves the home page's scope as it is", top.tallest > 0.2 && down.heights === top.heights, said(top));
    await pg.locator('.way-card[data-way="app"] .wc-name').hover();
    const lit = await turns(pg, "app", "app"), box = await pg.locator('.way-card[data-way="app"] .wc-name').boundingBox();
    await pg.mouse.move(box.x + 60, box.y + 150, { steps: 6 });
    await stops(pg);
    const pointed = await now(pg);
    check("with Reduce motion, a card pointed at changes the scope's colour and not its bars", lit && pointed.heights === top.heights, said(pointed));
    await pg.close();
  }
};

// A page is seen before app.js has come: nothing on it moves when it does. The bar's room is kept from the start
// (style.css --strip-h), its headline is in the first visit's own light or dark, and the home page's scope and its cards' edges are drawn by a script in the page
// (first-paint.js). app.js is held back, the page looked at, and looked at again once it has run
// The fonts: each is the page's once. The stylesheet the shadow roots adopt (shadow.js) is made from the page's, and with the
// fonts in it every one was registered again half a second into a page (29 December 2026). And what the page asks for ahead of
// its stylesheet (index.html, build-site.mjs) it uses, fetched once.
const fontChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  for (const file of ["index.html", "code.html", "learn.html"]) {
    const pg = await ctx.newPage();
    await pg.goto(BASE + file);
    await pg.waitForFunction(() => window.sonicPi?.keys && [...document.querySelectorAll("*")].some((e) => e.shadowRoot?.adoptedStyleSheets.length) && [...document.fonts].every((f) => f.status !== "loading"), null, { timeout: HANG }).catch(timedOut);
    const fonts = await pg.evaluate(() => {
      const faces = [...document.fonts].map((f) => [f.family, f.weight, f.style, f.unicodeRange].join(" ")), ahead = [...document.querySelectorAll('link[rel="preload"][as="font"]')].map((l) => l.href);
      const root = [...document.querySelectorAll("*")].find((e) => e.shadowRoot?.adoptedStyleSheets.length)?.shadowRoot;
      // a line in the face, as wide in a shadow root as on the page, and not as wide as with no such face
      const wide = (into, family) => { const s = document.createElement("span"); s.style.cssText = `position:absolute;visibility:hidden;white-space:pre;font:400 100px ${family}`; s.textContent = "live_loop :beans do, With Every Letter"; into.append(s); const w = s.getBoundingClientRect().width; s.remove(); return +w.toFixed(1); };
      return { faces: faces.length, once: new Set(faces).size, inside: root ? ['"Hack"', '"IBM Plex Sans"'].map((f) => [wide(document.body, f), wide(root, f), wide(root, '"No such face"')]) : null,
        ahead: ahead.map((href) => [href.split("/").pop(), performance.getEntriesByType("resource").filter((r) => r.name === href).length]) };
    });
    check(`${file}: each font is registered once, and the shadow roots' words are drawn in them`, fonts.faces >= 14 && fonts.once === fonts.faces && !!fonts.inside && fonts.inside.every(([page, root, none]) => page === root && root !== none), JSON.stringify(fonts));
    check(`${file}: the fonts it opens in are asked for ahead of its stylesheet, once each`, fonts.ahead.length >= 2 && fonts.ahead.every(([, n]) => n === 1), JSON.stringify(fonts.ahead));
    await pg.close();
  }
  await ctx.close();
};
const firstPaintChecks = async (browser) => {
  for (const file of ["index.html", "learn.html", "plugin.html"]) for (const [width, height, colorScheme] of [[1720, 1000, "dark"], [1440, 900, "light"], [390, 844, "light"]]) {
    const pg = await browser.newPage({ ...HTTPS, viewport: { width, height }, colorScheme, reducedMotion: "no-preference" }), errors = [];
    pg.setDefaultTimeout(HANG);
    pg.on("pageerror", (e) => errors.push(e.message));
    let letIn;
    const held = new Promise((done) => { letIn = done; });
    await pg.route((url) => url.pathname.endsWith("/app.js"), async (route) => { await held; await route.continue(); });
    await pg.goto(BASE + file, { waitUntil: "commit" });
    await pg.waitForFunction(() => document.readyState !== "loading", null, { timeout: HANG }).catch(timedOut);
    const look = async () => {
      await twoFrames(pg);
      // its fonts in. Not document.fonts.ready: WebKit keeps that until the page has loaded, app.js too
      await pg.waitForFunction(() => [...document.fonts].every((f) => f.status !== "loading"), null, { timeout: HANG }).catch(timedOut);
      await twoFrames(pg);
      return pg.evaluate(() => {
        const at = (e) => { const { left, top, width, height } = e.getBoundingClientRect(); return [left, top, width, height].map((v) => Math.round(v)).join(" "); };
        // the scope's pixels, and the share of them that are not as they were at the last look: WebKit, given the same shapes
        // again, now and then rounds a value of one another way, so not none
        const scope = document.querySelector(".ws-canvas"), was = window.scopeWas, now = scope && new Uint32Array(scope.getContext("2d").getImageData(0, 0, scope.width, scope.height).data.buffer);
        window.scopeWas = now;
        const all = (sel) => [...document.querySelectorAll(sel)].map(at);
        return { ran: document.body.classList.contains("under-status"), headline: all(".ic-main h1"), colours: [...document.querySelectorAll(".ic-main h1, .ic-main h1 ~ p")].map((e) => getComputedStyle(e).color), bar: all("#site-strip, #site-strip .pb-now"), cards: all(".way-scope .way-card"), edges: document.querySelectorAll(".way-scope .way-card > .wc-edge path").length, drawn: !!now && now.filter((v) => v).length / now.length,
          moved: was && now ? (was.length === now.length ? now.filter((v, i) => v !== was[i]).length / now.length : 1) : null };
      });
    };
    const before = await look();
    letIn();
    await pg.waitForFunction(() => document.body.classList.contains("under-status"), null, { timeout: HANG }).catch(timedOut);
    if (file === "index.html") await pg.waitForSelector(".way-cards.wc-drawn", { timeout: HANG }).catch(timedOut);
    const after = await look();
    const home = file !== "index.html" || (before.drawn > 0.05 && after.moved !== null && after.moved < 0.001 && before.cards.length === 3 && before.edges === 3 && after.edges === 3);
    check(`${file} at ${width}px: what is on it before the app's script has come is where it is, and as it is, once it has run`,
      !before.ran && after.ran && before.headline.length === 1 && home && ["headline", "colours", "bar", "cards"].every((k) => JSON.stringify(before[k]) === JSON.stringify(after[k])) && errors.length === 0, JSON.stringify({ before, after, errors }));
    await pg.close();
  }
};

// The app in a person's language (app/src/i18n.js): English until one is chosen in the preferences, which may be
// their browser's own; English asks for no language's file. The website's pages are in English whatever the app is, and
// say so. A tab's name in the preferences stays clear of the next one's
const languageChecks = async (browser) => {
  for (const [locale, chosen, want] of [["de-DE", null, "en"], ["de-DE", "system", "de"], ["de-DE", "ja", "ja"], ["xx-XX", "system", "en"]]) for (const width of want === "de" ? [1440, 390] : [1440]) {
    const ctx = await browser.newContext({ ...HTTPS, locale, viewport: { width, height: 900 }, reducedMotion: "reduce" }), pg = await ctx.newPage(), errors = [], asked = [];
    ctx.setDefaultTimeout(HANG);
    if (chosen) await ctx.addInitScript((c) => localStorage.setItem("sp-language", JSON.stringify(c)), chosen);
    pg.on("pageerror", (e) => errors.push(e.message));
    pg.on("request", (r) => { const m = /data\/lang\/([\w-]+)\.json/.exec(r.url()); if (m) asked.push(m[1]); });
    await pg.goto(BASE + "code.html"); await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG }).catch(timedOut);
    const texts = want === "en" ? { Preferences: "Preferences" } : await (await ctx.request.get(`${BASE}data/lang/${want}.json`)).json();
    await openPrefs(pg);
    const got = await pg.evaluate(() => {
      const tabs = [...document.querySelectorAll("#prefs-pane .pref-tabs button")], span = (e) => { const r = document.createRange(); r.selectNodeContents(e); return r.getBoundingClientRect(); };
      return { lang: document.documentElement.lang, picked: document.querySelector("#pref-body .sc-select")?.value, pane: document.getElementById("prefs-pane").getAttribute("aria-label"),
        over: tabs.filter((t, i) => tabs[i + 1] && tabs[i + 1].offsetTop === t.offsetTop && span(t).right > span(tabs[i + 1]).left + 0.5).map((t) => t.textContent) };
    });
    check(`a browser in ${locale}${chosen ? `, ${chosen} chosen` : ""}, ${width}px wide: the page is in ${want}, and only that language is fetched`,
      got.lang === want && got.picked === (chosen ?? "en") && got.pane === texts.Preferences && !got.over.length && !errors.length && JSON.stringify(asked) === JSON.stringify(want === "en" ? [] : [want]), JSON.stringify({ ...got, asked, errors }));
    if (want === "ja") {
      await pg.goto(BASE + "learn.html"); await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG }).catch(timedOut);
      const said = await pg.evaluate(() => ({ app: document.documentElement.lang, page: document.querySelector(".site-body h1")?.closest("[lang]").lang, tabs: document.querySelector("#site-nav .ic-tab")?.closest("[lang]").lang }));
      check("a page of the website with the app in Japanese: its words say they are English", JSON.stringify(said) === JSON.stringify({ app: "ja", page: "en", tabs: "en" }), JSON.stringify(said));
    }
    await ctx.close();
  }
};

// The preferences (main.js buildPrefs): seven tabs, each laid out on one right edge with nothing cut off; a switch's own
// settings show while it is on; the scope, the log and the cues stay in view under them; the tab is kept
const prefsChecks = async (browser) => {
  for (const width of [1440, 1100, 390]) {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width, height: 900 }, reducedMotion: "reduce" }), pg = await ctx.newPage(), errors = [];
    ctx.setDefaultTimeout(HANG);
    await ctx.addInitScript(() => localStorage.setItem("sp-prefs-full", "false"));   // on a phone beside the code, to see it change; full size, as they open there, is in brandChecks
    pg.on("pageerror", (e) => errors.push(e.message));
    const open = async () => { await pg.goto(BASE + "code.html"); await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG }).catch(timedOut); await pg.addStyleTag({ content: "#help-hint { display: none !important }" }); return openPrefs(pg); };   // the hint: a first visit's, over the pane (hintChecks)
    const shut = await open(), bad = [];
    for (const id of ["code", "run", "animate", "scope", "log", "controllers", "keys"]) {
      await prefTab(pg, id);
      bad.push(...await pg.evaluate((id) => {
        const pane = document.getElementById("prefs-pane"), shown = (e) => e.getClientRects().length > 0, out = [];
        const words = (e) => { const r = document.createRange(); r.selectNodeContents(e); return r.getBoundingClientRect(); };
        if (document.activeElement?.id !== `pref-tab-${id}` || document.activeElement.getAttribute("aria-selected") !== "true") out.push(`${id}: its tab not chosen and focused`);
        const inner = pane.querySelector(".pref-scroll");
        if (inner.scrollWidth > inner.clientWidth || pane.scrollWidth > pane.clientWidth) out.push(`${id}: goes off the side`);
        for (const b of pane.querySelectorAll(".pref-tabs button")) { const w = words(b), r = b.getBoundingClientRect(); if (w.left < r.left || w.right > r.right) out.push(`${id}: the tab ${b.textContent} cut off`); }
        const edge = pane.querySelector(".pref-body").getBoundingClientRect().right;
        for (const row of [...pane.querySelectorAll(".pref-row")].filter(shown)) {
          const control = row.querySelector(".track") ?? row.lastElementChild, off = control.getBoundingClientRect().right - edge;
          if (Math.abs(off) > 1) out.push(`${id}: ${row.textContent.trim()} ends ${off}px from the edge`);
        }
        if (![...pane.querySelectorAll(".pref-group")].filter(shown).length) out.push(`${id}: nothing in it`);
        // the X, at the top right, however far down the tab is scrolled
        inner.scrollTop = inner.scrollHeight;
        if (inner.getBoundingClientRect().top < pane.querySelector(".pref-head").getBoundingClientRect().bottom - 1) out.push(`${id}: the settings scroll under the tabs`);   // they bounce on a phone, and the tabs would with them
        const x = pane.querySelector('button[aria-label="Close"]')?.getBoundingClientRect(), top = pane.getBoundingClientRect().top;
        if (!x || !document.elementFromPoint(x.left + x.width / 2, x.top + x.height / 2)?.closest('button[aria-label="Close"]') || x.top - top > 20 || Math.abs(x.right - edge) > 1) out.push(`${id}: no X at its top right`);
        inner.scrollTop = 0;
        return out;
      }, id));
    }
    check(`Preferences at ${width}px: each tab named in full, chosen and focused by a click, every control ending on one edge, nothing off the side, the X to close them always in view`, !shut && !bad.length, JSON.stringify({ shut, bad }));
    const closed = await tap(pg, '#prefs-pane button[aria-label="Close"]') && await pg.evaluate(() => [document.body.classList.contains("prefs-open"), document.activeElement?.id]);
    check(`Preferences at ${width}px: the X closes them, and the focus goes to the button that opens them`, JSON.stringify(closed) === JSON.stringify([false, "btn-prefs"]), JSON.stringify(closed));
    if (closed) await openPrefs(pg);

    // the code's size changed, with code shorter than the editor: its content's height stays the editor's, so nothing but
    // the size says the lines have changed. Every line's number beside it still
    await prefTab(pg, "code");
    await pg.evaluate(() => window.sonicPi.editor.setCode("live_loop :a do\n  play 60\n  sleep 1\nend\n"));
    const numbersAt = async (px) => {
      await pg.locator('#prefs-pane input[aria-label="Code size"]').evaluate((i, v) => { i.value = v; i.dispatchEvent(new Event("input", { bubbles: true })); }, String(px));
      await settled(pg);
      return pg.evaluate(() => {
        const r = document.querySelector("#editor-mount").shadowRoot, tops = (sel) => [...r.querySelectorAll(sel)].filter((e) => getComputedStyle(e).visibility !== "hidden").map((e) => e.getBoundingClientRect().top);
        const lines = tops(".cm-line"), numbers = tops(".cm-lineNumbers .cm-gutterElement"), view = window.sonicPi.editor.view;
        return { off: lines.length === numbers.length ? Math.max(...lines.map((t, i) => Math.abs(t - numbers[i]))) : `${lines.length} lines, ${numbers.length} numbers`, high: lines[1] - lines[0], short: lines.at(-1) < view.scrollDOM.getBoundingClientRect().bottom - 60 };
      });
    };
    const small = await numbersAt(10), large = await numbersAt(26);
    check(`Preferences at ${width}px: the code's size changed, smaller or larger, each line's number stays beside it`, [small, large].every((z) => z.short && z.off < 1) && small.high < large.high, JSON.stringify({ small, large }));
    await pg.click('#prefs-pane button[aria-label="Reset code size"]').catch(timedOut);

    await prefTab(pg, "animate");
    const group = prefIn(pg, "Clockwork Animation"), heading = group.locator("h3 button.switch"), list = group.locator("button.switch", { hasText: "List elements" }), invert = group.locator("button.switch", { hasText: "Invert" });
    const seen = async () => [await list.isVisible(), await invert.isVisible()];
    const parts = [await seen()];
    await list.click().catch(timedOut); parts.push(await seen());
    await heading.click().catch(timedOut); parts.push(await seen());
    await heading.click().catch(timedOut); await list.click().catch(timedOut); parts.push(await seen());
    check(`Preferences at ${width}px: a switch's own settings show while it is on, and a heading's switch hides its whole group`, JSON.stringify(parts) === JSON.stringify([[true, true], [true, false], [false, false], [true, true]]), JSON.stringify(parts));

    await pg.locator("#pref-tab-animate").press("ArrowRight").catch(timedOut);
    // more below: the last settings fade out at the pane's very foot, under a chevron that scrolls on, until the end
    await prefTab(pg, "animate"); await settled(pg);
    const foot = () => pg.evaluate(() => { const p = document.querySelector("#prefs-pane .pref-scroll"), m = p.querySelector(".pref-more"); return { shown: getComputedStyle(m).visibility === "visible", left: Math.round(p.scrollHeight - p.clientHeight - p.scrollTop), gap: Math.round(p.getBoundingClientRect().top + p.clientTop + p.clientHeight - m.getBoundingClientRect().bottom) }; });
    const first = await foot();
    await pg.click(".pref-more button").catch(timedOut); await settled(pg);
    const next = await foot();
    await pg.evaluate(() => { const p = document.querySelector("#prefs-pane .pref-scroll"); p.scrollTop = p.scrollHeight; }); await settled(pg);
    const last = await foot();
    check(`Preferences at ${width}px: with more below, the settings fade out at the pane's foot, the chevron there scrolls on, and both go at the end`,
      first.shown && first.left > 8 && first.gap === 0 && next.left < first.left && !last.shown && last.left <= 1, JSON.stringify({ first, next, last }));
    // the scope, the log and the cues under every tab, in the same places; a phone's tabs cover them (its scope is in its top bar)
    // 1100px: its tabs are in two rows, and the window is made taller, for the shortest tabs not to scroll
    if (width === 1100) await pg.setViewportSize({ width, height: 1000 });
    const under = {}, tabsAt = {}, scrolls = {};
    for (const id of ["scope", "log", "code", "run", "animate", "controllers", "keys"]) {
      await prefTab(pg, id); await settled(pg);
      tabsAt[id] = await pg.evaluate(() => [...[...document.querySelectorAll(".pref-tabs button")].map((b) => b.getBoundingClientRect().left), document.querySelector(".pref-body").getBoundingClientRect().right].map((x) => Math.round(x * 10) / 10).join());
      scrolls[id] = await pg.evaluate(() => { const p = document.querySelector("#prefs-pane .pref-scroll"); return p.scrollHeight > p.clientHeight; });
      under[id] = await pg.evaluate(() => ["scope-section", "log-section", "cue-section"].map((id) => {
        const r = document.getElementById(id).getBoundingClientRect(), hit = r.height > 0 && document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2);
        return hit && document.getElementById(id).contains(hit) ? [Math.round(r.top), Math.round(r.height)] : null;
      }));
    }
    check(`Preferences at ${width}px: the tabs and the settings' edge stay where they are from a tab that scrolls to one that does not`,
      new Set(Object.values(tabsAt)).size === 1 && new Set(Object.values(scrolls)).size === 2, JSON.stringify({ tabsAt, scrolls }));
    if (width === 1100) await pg.setViewportSize({ width, height: 900 });
    const places = new Set(Object.values(under).map((u) => JSON.stringify(u)));
    check(`Preferences at ${width}px: ${width > 760 ? "the scope, the log and the cues stay in view under every tab, and none moves" : "every tab covers the column"}`,
      places.size === 1 && under.scope.every((p) => (width > 760 ? p && p[1] >= 60 : p === null)), JSON.stringify(under));
    await prefTab(pg, "scope");
    await pg.locator("#pref-tab-scope").press("ArrowRight").catch(timedOut);
    check(`Preferences at ${width}px: the right arrow goes on from Scope to Log`, await pg.evaluate(() => document.activeElement?.id) === "pref-tab-log");
    if (width > 760) {
      const pane = prefIn(pg, "Cues").locator("button.switch"), cues = async () => [await pg.evaluate(() => document.getElementById("cue-section").offsetHeight >= 60), await pane.getAttribute("aria-checked")], seen = [await cues()];
      await pane.click().catch(timedOut); seen.push(await cues());
      await pg.keyboard.press("ControlOrMeta+Shift+C"); await settled(pg); seen.push(await cues());
      check(`Preferences at ${width}px: the cues pane comes and goes with its switch, and the switch with the pane's shortcut`, JSON.stringify(seen) === JSON.stringify([[true, "true"], [false, "false"], [true, "true"]]), JSON.stringify(seen));
    }
    await prefTab(pg, "scope");
    if (width > 760) {
      const tall = () => pg.evaluate(() => document.getElementById("scope-container").offsetHeight), heights = {};
      for (const kind of ["Line", "Bars"]) {
        await prefIn(pg, "Main scope").locator(".seg button").nth(kind === "Line" ? 4 : 0).click().catch(timedOut);
        heights[kind] = [await tall(), await prefIn(pg, "Main scope").locator("input[type=range]").count()];
      }
      check(`Preferences at ${width}px: the scope stays in view as Line is chosen, its other settings away while it is`, heights.Line[0] >= 60 && heights.Line[1] === 0 && heights.Bars[0] >= 60 && heights.Bars[1] === 3, JSON.stringify(heights));
      // the window resized while another tab covers the scope: the scope has its height when the preferences go
      await prefTab(pg, "code");
      await pg.setViewportSize({ width, height: 860 }); await settled(pg);
      await tap(pg, "#btn-prefs"); await settled(pg);
      const after = await tall();
      check(`Preferences at ${width}px: the window resized under them leaves the scope its height`, after >= 60, String(after));
      await tap(pg, "#btn-prefs"); await prefTab(pg, "scope");
    }
    await pg.setViewportSize({ width, height: 420 }); await settled(pg);
    const short = await pg.evaluate(() => { const p = document.getElementById("prefs-pane"), s = document.getElementById("sidebar"); return { pane: p.offsetHeight, column: s.clientHeight }; });
    check(`Preferences at ${width}px, in a window 420px high: a tab has the whole column`, short.column > 0 && short.pane >= short.column - 1, JSON.stringify(short));
    await pg.setViewportSize({ width, height: 900 }); await settled(pg);
    const again = await open();
    check(`Preferences at ${width}px: they open again on the tab they were left on`, !again && await pg.evaluate(() => document.querySelector(".pref-tabs [aria-selected=true]")?.id) === "pref-tab-scope", JSON.stringify(again));
    check(`no uncaught errors from the preferences at ${width}px`, errors.length === 0, errors.join(" | "));
    await ctx.close();
  }
};
// The time warp and Drive are in a row of their own. Beside the code a chevron brings it and puts it away, kept over a
// reload; a phone's meter button shows both rows and there is no chevron.
// The metronome's preference hides them all (Sam, 23 Dec 2026)
const warpRowChecks = async (browser) => {
  for (const [where, options] of [["beside the code", { viewport: { width: 1280, height: 900 } }], ["on a phone", { viewport: { width: 393, height: 760 }, isMobile: true, hasTouch: true }]]) {
    const ctx = await browser.newContext({ ...HTTPS, ...options }), pg = await ctx.newPage();
    ctx.setDefaultTimeout(HANG);
    await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
    const open = async () => { await pg.goto(BASE + "code.html"); await pg.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut); if (options.isMobile) await pg.tap(".metro-toggle"); };
    const seen = () => pg.evaluate(() => ["#lk-more", "#lk-tap", "#lk-bpm", "#lk-volume", "#lk-warp", "#lk-drive"].map((q) => (document.querySelector(q).getClientRects().length ? 1 : 0)).join(""));
    const flip = async () => { await pg.click("#btn-prefs"); await pg.locator("#prefs-pane .pref-row").filter({ hasText: "Metronome controls" }).first().click(); await pg.click("#btn-prefs"); };
    await open();
    const at = { first: await seen() };
    if (!options.isMobile) {
      await pg.click("#lk-more"); at.shown = await seen();
      await open(); at.reloaded = await seen();
    }
    await flip(); at.none = await seen();
    await flip(); at.back = await seen();
    if (!options.isMobile) { await pg.click("#lk-more"); at.away = await seen(); }
    check(options.isMobile ? "the meter's button on a phone shows the time warp and Drive with the tempo, with no arrow, and the metronome's preference hides them all"
      : "beside the code an arrow brings the time warp and Drive and puts them away, as it was left after a reload; the metronome's preference hides them all",
      JSON.stringify(at) === JSON.stringify(options.isMobile ? { first: "011111", none: "000000", back: "011111" }
        : { first: "111100", shown: "111111", reloaded: "111111", none: "000000", back: "111111", away: "111100" }), JSON.stringify(at));
    await ctx.close();
  }
};
// The Learn page (site/pages/learn.html): the tutorial card is first and largest, shows a screenshot and opens
// tutorial.html; the other four cards link to their sections; each chapter tile shows a line of code from its chapter.
// Checked at laptop, upright tablet and phone widths for cut-off names or code and for horizontal overflow.
const learnChecks = async (browser) => {
  for (const [width, rows, across] of [[1440, 2, 3], [834, 2, 3], [390, 3, 1]]) {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width, height: 900 }, reducedMotion: "reduce" }), pg = await ctx.newPage(), errors = [];
    ctx.setDefaultTimeout(HANG);
    pg.on("pageerror", (e) => errors.push(e.message));
    await pg.goto(BASE + "learn.html");
    await pg.waitForSelector(".learn-ways.wc-drawn", { timeout: HANG }).catch(timedOut);
    const laid = await pg.evaluate(async () => {
      const at = (el) => el.getBoundingClientRect(), area = (el) => at(el).width * at(el).height, words = (el) => { const r = document.createRange(); r.selectNodeContents(el); return r.getBoundingClientRect(); };
      const ways = [...document.querySelectorAll(".learn-ways .way-card")], chapters = [...document.querySelectorAll(".tut-chapter")], main = document.getElementById("learn-content");
      const cut = [...document.querySelectorAll("#learn-content .way-card, .tut-chapter")].flatMap((card) => [...card.querySelectorAll(".wc-name, .wc-go, .tut-card-blurb, .tut-name, .tut-line")].filter((el) => { const w = words(el), c = at(card); return w.right > c.right - 4 || w.bottom > c.bottom || el.scrollWidth > el.clientWidth + 1; }).map((el) => el.textContent));
      const pic = ways[0]?.querySelector("img");
      await pic?.decode().catch(() => {});
      return { ways: ways.length, first: ways[0]?.getAttribute("href"), largest: ways.slice(1).every((w) => area(ways[0]) > 2 * area(w)), pic: pic?.naturalWidth ?? 0, rows: new Set(ways.map((w) => Math.round(at(w).top))).size, across: new Set(chapters.map((c) => Math.round(at(c).left))).size, cut, sideways: main.scrollWidth - main.clientWidth };
    });
    check(`Learn at ${width}px: the tutorial card is first and largest with its screenshot loaded, the cards in ${rows} rows, the chapter tiles ${across} across, no cut-off names or code, no horizontal overflow`,
      laid.ways === 5 && laid.first === "tutorial.html" && laid.largest && laid.pic > 0 && laid.rows === rows && laid.across === across && !laid.cut.length && laid.sideways <= 0, JSON.stringify(laid));
    if (width === 1440) {
      // each card's press lands its section's title at the top of what shows, and the address says so
      // info.js toSection() keeps data-aiming on the scroller while it may still scroll the page: the next scroll and click wait for it to go
      const went = [];
      for (const id of await pg.evaluate(() => [...document.querySelectorAll(".learn-ways .way-card[href^='#']")].map((a) => a.hash.slice(1)))) {
        await pg.evaluate(() => { document.getElementById("learn-content").scrollTop = 0; });
        await pg.click(`.learn-ways .way-card[href="#${id}"]`).catch(timedOut);
        went.push([id, await pg.waitForFunction((i) => { const t = document.querySelector(`#${i} .sec-title`)?.getBoundingClientRect(); return location.hash === `#${i}` && t && t.top > 60 && t.bottom < innerHeight / 2 && !document.querySelector("[data-aiming]"); }, id, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; })]);
      }
      check("each of Learn's four cards goes to its section: the book, the course, the classroom and the community", went.map(([id, ok]) => ok && id).join() === "book,course,teachers,community", JSON.stringify(went));
      const chapters = await pg.evaluate(async () => {
        const all = (await (await fetch("data/tutorial/en/index.json")).json()).chapters.filter((c) => /^\d+-/.test(c.key)).length;
        const lost = await Promise.all([...document.querySelectorAll(".tut-chapter")].map(async (a) => {
          const r = await fetch(a.href), page = new DOMParser().parseFromString(await r.text(), "text/html"), line = a.querySelector(".tut-line").textContent;
          return r.ok && line && page.querySelector(".tut-page").textContent.includes(line) ? null : `${a.getAttribute("href")}: ${line}`;
        }));
        return { all, shown: lost.length, lost: lost.filter(Boolean) };
      });
      check("Learn has every chapter of the tutorial, each with a line that is on the page it opens", chapters.all > 10 && chapters.shown === chapters.all && !chapters.lost.length, JSON.stringify(chapters));
    }
    if (width !== 834) {
      // clicking the tutorial card loads tutorial.html into the site card (info.js)
      await pg.evaluate(() => { document.getElementById("learn-content").scrollTop = 0; });
      await pg.click(".learn-ways .way-card[href='tutorial.html']").catch(timedOut);
      const opened = await pg.waitForFunction(() => location.pathname.endsWith("/tutorial.html") && !!document.querySelector(".tut-page .tut-part .sec-title"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
      check(`Learn at ${width}px: clicking the tutorial card opens tutorial.html`, opened, await pg.evaluate(() => location.pathname));
    }
    check(`no uncaught errors from Learn at ${width}px`, errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
};

// The home page's diagram of what Sonic Pi connects to, and the table beside it (home.html .studio, way-cards.js
// mountStudio): each version shows what it has and nothing else, with every box the same size in the same place; a
// version's column shows it while a mouse is on it, and chooses it when pressed, as its name in the diagram does
const studioChecks = async (browser) => {
  const HAS = { plugin: "audio daw gamepad link midi sync", web: "audio browser gamepad midi", app: "audio gamepad link midi osc" };
  for (const [width, touch] of [[1440, false], [390, true]]) {
    const pg = await browser.newPage({ ...HTTPS, viewport: { width, height: 900 }, hasTouch: touch });
    pg.setDefaultTimeout(HANG);
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector(".studio .wc-edge path", { state: "attached", timeout: HANG }).catch(timedOut);   // mounted
    const seen = () => pg.evaluate(() => {
      const from = document.querySelector(".studio").getBoundingClientRect(), parts = [...document.querySelectorAll(".studio > *")];
      return {
        way: document.querySelector(".studio :checked").value,
        shown: parts.filter((e) => e.matches(".studio-box, .studio-frame") && getComputedStyle(e).visibility === "visible").map((e) => e.dataset.io).sort().join(" "),
        places: JSON.stringify(parts.map((e) => { const b = e.getBoundingClientRect(); return [b.x - from.x, b.y - from.y, b.width, b.height].map((n) => Math.round(n * 10) / 10); })),
        list: [...document.querySelectorAll(".studio input")].map((e) => e.value).join(" "),
        heads: [...document.querySelectorAll("#connectivity thead [data-way]")].map((e) => e.dataset.way).join(" "),
      };
    });
    const press = (loc) => (touch ? loc.tap() : loc.click());
    const first = await seen(), views = {};
    for (const way of Object.keys(HAS)) {
      await press(pg.locator(`.studio label:has([value="${way}"])`));
      views[way] = await seen();
    }
    check(`home page at ${width}px: the diagram opens on the Plugin, and each version shows what it connects to and nothing else`,
      first.way === "plugin" && Object.entries(HAS).every(([way, has]) => views[way].way === way && views[way].shown === has), JSON.stringify(Object.values(views).map((v) => [v.way, v.shown])));
    check(`home page at ${width}px: no box in the diagram moves or changes size from one version to another`,
      new Set(Object.values(views).map((v) => v.places)).size === 1, Object.values(views).map((v) => v.places).join(" / "));
    check(`home page at ${width}px: the table's columns are in the order of the diagram's list`, first.list !== "" && first.heads === first.list, `${first.heads} / ${first.list}`);
    const cell = (way) => pg.locator("#connectivity tbody tr").nth(2).locator("> *").nth(first.heads.split(" ").indexOf(way) + 1);
    const got = [];
    const did = async (what, want) => { const { way } = await seen(); got.push(`${what}: ${way}${way === want ? "" : `, not ${want}`}`); return way === want; };
    let right = true;
    for (const way of Object.keys(HAS)) { await press(cell(way)); right = (await did(`pressed ${way}`, way)) && right; }   // the App last, and so chosen
    if (!touch) {
      await cell("web").hover();
      right = (await did("on Web", "web")) && right;
      await pg.locator("#connectivity h2").hover();
      right = (await did("off it", "app")) && right;
    }
    check(`home page at ${width}px: a column in the table chooses its version when ${touch ? "tapped" : "clicked, and shows it only while the mouse is on it"}`, right, got.join(", "));
    await pg.close();
  }
};

// The home page's demo on a phone (Code. Music. Live.): the app in a frame, as on a wide screen and as the plugin page
// has it, playing Blockgame with no sound once it is scrolled to, the whole of it in its box. Until then it is not there
// and nothing of it is fetched: a visit that stays up top does not pay for it.
const homeDemoChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, ...devices["iPhone 15"] }), pg = await ctx.newPage(), errors = [];
  ctx.setDefaultTimeout(HANG);
  pg.on("pageerror", (e) => errors.push(e.message));
  await pg.goto(BASE + "index.html");
  // the page's parts are mounted in one pass (info.js adopt), the hero's example card after the demo
  await pg.waitForSelector("#sp-hero-card .qs-card", { timeout: HANG }).catch(timedOut);
  await twoFrames(pg);   // what is on show has been told so (its IntersectionObserver)
  const top = await pg.evaluate(() => ({ below: document.querySelector("#see-it-running .showcase").getBoundingClientRect().top > innerHeight, frame: !!document.querySelector("#see-it-running .showcase iframe"), fetched: performance.getEntriesByType("resource").some((e) => /\/code\.html(\?|#|$)/.test(e.name)) }));
  check("on a phone the home page's demo is neither there nor fetched before it is scrolled to", top.below && !top.frame && !top.fetched, JSON.stringify(top));
  await pg.waitForFunction(() => { const box = document.querySelector("#see-it-running .showcase"); box.scrollIntoView({ block: "center" }); return box.querySelector("iframe")?.contentWindow?.document.getElementById("status-engine")?.textContent.trim().startsWith("running"); }, null, { timeout: HANG }).catch(timedOut);
  const demo = await pg.evaluate(() => {
    const box = document.querySelector("#see-it-running .showcase"), f = box.querySelector("iframe"), w = f?.contentWindow, b = box.getBoundingClientRect(), r = f?.getBoundingClientRect(), edge = parseFloat(getComputedStyle(box).borderLeftWidth);
    const foot = r && r.top + (w.document.body.getBoundingClientRect().height * r.height) / f.offsetHeight;   // the app's own: its frame goes on below it, out of sight (site.css .showcase iframe)
    let code = null;
    for (const el of w?.document.getElementById("main")?.querySelectorAll("*") ?? []) { const cm = el.shadowRoot?.querySelector(".cm-content"); if (cm?.offsetParent) { code = cm.textContent.slice(0, 18); break; } }
    return { width: Math.round(b.width), off: r ? [r.left - b.left - edge, b.right - edge - r.right, r.top - b.top - edge, b.bottom - edge - foot].map((d) => +d.toFixed(1)) : null, code, silent: !!w && !w.spAudioContext, pictures: document.querySelectorAll("#see-it-running img").length, statements: document.querySelectorAll("#for-whom .facet-list li").length };
  });
  check("on a phone the home page's demo, scrolled to, is the app itself, playing Blockgame with no press and no sound, the whole of it in its box, with no picture in its place",
    demo.width > 300 && !!demo.off && demo.off.every((d) => Math.abs(d) <= 2) && demo.code === "# Coded by DJ_Dave" && demo.silent && demo.pictures === 0 && demo.statements === 4, JSON.stringify(demo));
  // The demo on a phone is the app as a phone has it, near its own size. It was a desktop's window at a quarter of its
  // size, its code 3px high (Sam's iPhone, 17 December 2026)
  const read = await pg.evaluate(() => {
    const f = document.querySelector("#see-it-running .showcase iframe"), w = f.contentWindow, scale = f.getBoundingClientRect().width / f.offsetWidth;
    for (const el of w.document.getElementById("main").querySelectorAll("*")) {
      const cm = el.shadowRoot?.querySelector(".cm-content");
      if (cm?.offsetParent) return { text: +(parseFloat(w.getComputedStyle(cm).fontSize) * scale).toFixed(1), lines: Math.floor(el.shadowRoot.querySelector(".cm-scroller").clientHeight / el.shadowRoot.querySelector(".cm-line").offsetHeight) };
    }
    return null;
  });
  check("on a phone the demo's code is big enough to read, with eight lines of it or more on show", !!read && read.text >= 8 && read.lines >= 8, JSON.stringify(read));
  // A page pinched bigger is the reader's to move about: the app puts the page back at its top as a keyboard comes up,
  // and took a pinch for one. (Playwright's WebKit has no pinch to make.)
  if (browser.browserType().name() === "chromium") {
    const hand = await browser.newContext({ ...HTTPS, viewport: { width: 390, height: 664 }, isMobile: true, hasTouch: true }), held = await hand.newPage();
    // an iPhone's innerHeight is the part of the page on the screen, so it shrinks as the page is pinched bigger
    await held.addInitScript(() => Object.defineProperty(window, "innerHeight", { configurable: true, get: () => Math.round(visualViewport.height) }));
    await held.goto(BASE + "plugin.html");
    await held.waitForFunction(() => document.body.style.getPropertyValue("--app-height"), null, { timeout: HANG });
    const cdp = await hand.newCDPSession(held);
    await held.evaluate(() => { window.putBack = 0; const was = window.scrollTo; window.scrollTo = function (...a) { window.putBack++; return was.apply(this, a); }; });
    // a trackpad's pinch: a touch one made this way does nothing in Chromium on Linux, which CI runs, on any page. What
    // the app hears of either is the same, the visual viewport's resize (visible.js)
    await cdp.send("Input.synthesizePinchGesture", { x: 180, y: 300, scaleFactor: 2.5, gestureSourceType: "mouse" });
    const zoomed = await held.evaluate(() => ({ scale: visualViewport.scale, top: visualViewport.offsetTop, putBack: window.putBack, app: document.body.style.getPropertyValue("--app-height"), page: Math.round(visualViewport.height * visualViewport.scale) }));
    check("a page pinched bigger on a phone stays where the fingers leave it", zoomed.scale > 1.5 && zoomed.top > 0 && zoomed.putBack === 0 && zoomed.app === `${zoomed.page}px`, JSON.stringify(zoomed));
    await hand.close();
  }
  check("no uncaught errors from the home page's demo on a phone", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};

// A phone's page is as tall as what shows of it (visible.js): above the system's keyboard while that is up, and the
// whole screen otherwise. Safari can go on counting a keyboard that has gone, through a reload too: the app stopped a
// keyboard's height short of the screen's foot, on Sam's iPhone (16 December 2026). Here the page is told that much
// is covered (window.__covered) from before it opens.
const pageHeightChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, ...devices["iPhone 15"], reducedMotion: "reduce" });   // a card goes full size at once
  ctx.setDefaultTimeout(HANG);
  const COVERED = 300;
  await ctx.addInitScript((covered) => {
    try { localStorage.setItem("sp-help-seen", "true"); } catch {}
    window.__covered = covered;
    const { get } = Object.getOwnPropertyDescriptor(VisualViewport.prototype, "height");
    Object.defineProperty(VisualViewport.prototype, "height", { configurable: true, get() { return get.call(this) - window.__covered; } });
  }, COVERED);
  const pg = await ctx.newPage(), errors = [];
  pg.on("pageerror", (e) => errors.push(e.message));
  await pg.goto(BASE + "code.html");
  await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG }).catch(timedOut);
  // the page told of its height again, as the browser tells it, and how far short of the screen's foot it then stops
  const look = () => pg.evaluate(() => {
    visualViewport.dispatchEvent(new Event("resize"));
    const strip = document.getElementById("statusbar").getBoundingClientRect(), sheet = document.querySelector("#docs-pane .ic-side.ic-sheet"), max = document.querySelector(".qs-max-screen");
    const short = (el) => (el ? Math.round(innerHeight - el.getBoundingClientRect().bottom) : null);
    return { short: innerHeight - document.body.offsetHeight, strip: strip.height > 0, typing: document.body.classList.contains("keyboard-open"), sheet: short(sheet), card: short(max), top: max && Math.round(max.getBoundingClientRect().top) };
  });
  const gone = await look();
  check("a phone's page, opened with a keyboard that has gone still counted: it fills the screen, the strip at its foot there", gone.short === 0 && gone.strip && !gone.typing, JSON.stringify(gone));
  // the player's choice of the system's keyboard for code (Preferences): up for the code, it has its room
  const system = await pg.evaluate(() => { const k = window.sonicPi.keyboard; k.setVirtual(false); window.sonicPi.editor.focus(); return k.virtual; });
  const up = await look();
  check("a phone's page while the system's keyboard is up for the code stops at the keyboard's top, the strip put away", system === false && up.short === COVERED && !up.strip && up.typing, JSON.stringify(up));
  await pg.evaluate(() => window.sonicPi.keyboard.setVirtual(true));
  const back = await look();
  check("…and has the whole screen again once the code is typed with the app's own keyboard", back.short === 0 && back.strip && !back.typing, JSON.stringify(back));
  // what opens over the whole of a phone's screen goes by the same height: the docs' contents, and a card made full size
  await openPane(pg, "docs");
  await pg.waitForFunction(() => !!document.querySelector("#docs-pane .ic-fold"), null, { timeout: HANG }).catch(timedOut);   // drawn once the docs are fetched
  await pg.evaluate(() => document.querySelector("#docs-pane .ic-fold").click());
  await pg.waitForFunction(() => !!document.querySelector("#docs-pane .ic-side.ic-sheet"), null, { timeout: HANG }).catch(timedOut);
  const list = await look();
  await pg.evaluate(() => document.querySelector("#docs-pane .ic-side input").focus());
  const filtered = await look();
  check("a phone's list of the docs fills the screen with a gone keyboard still counted, and stops at the keyboard's top while its filter is typed in",
    list.sheet !== null && list.sheet >= 0 && list.sheet < 20 && filtered.sheet === list.sheet + COVERED && filtered.short === COVERED, JSON.stringify({ list, filtered }));
  await pg.evaluate(() => document.querySelector("#docs-pane .ic-sheet-close").click());
  await pg.evaluate(() => document.querySelector("#docs-pane .qs-card-maximize").click());
  await pg.waitForFunction(() => !!document.querySelector(".qs-max-screen"), null, { timeout: HANG }).catch(timedOut);
  const card = await look();
  check("a phone's card made full size fills the screen, from its top to its foot (a synth's stopped short of it, the toolbar dimmed above), with a gone keyboard still counted", card.top === 0 && card.card !== null && card.card >= 0 && card.card < 20, JSON.stringify(card));
  check("no uncaught errors from a phone's page told of a keyboard", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};

// The Plugin's card (holo-bar.js, way-cards.js). With a mouse: its code runs under it, and its hologram, which is its bar and
// its border, turns as the mouse crosses it or drags it and lies flat again after, the card staying where it is and the page
// still the home page; and its ring's lights are on their numbers at another size. With none, on a phone held upright: the
// page's scrolling plays the code, the same each time it is at the same place, and turns the hologram; on its side the code
// runs by itself. A card keeps its words' colours in :hover (a phone leaves a touched card in it, and they went the links'
// pink). A browser with no WebGL has the bar as it is printed, and its link. Where the machine's own browser has none, only
// that is checked.
const windowChecks = async (browser) => {
  const CARD = '.way-card[data-way="plugin"]';
  const open = async (options, noGl = false) => {
    const ctx = await browser.newContext({ ...HTTPS, colorScheme: "dark", reducedMotion: "no-preference", ...options }), pg = await ctx.newPage(), errors = [];
    ctx.setDefaultTimeout(HANG);
    pg.on("pageerror", (e) => errors.push(e.message));
    if (noGl) await pg.addInitScript(() => {
      const real = HTMLCanvasElement.prototype.getContext;
      HTMLCanvasElement.prototype.getContext = function (kind, ...rest) { if (/webgl/.test(kind)) { window.glAsked = true; return null; } return real.call(this, kind, ...rest); };
    });
    await pg.goto(BASE + "index.html");
    await pg.waitForSelector(".way-cards.wc-drawn", { timeout: HANG }).catch(timedOut);
    await pg.evaluate(() => {
      window.codeNow = () => {
        const card = document.querySelector('.way-card[data-way="plugin"]'), canvas = card.querySelector(".wc-scope"), data = canvas.width && canvas.height ? canvas.getContext("2d").getImageData(0, 0, canvas.width, canvas.height).data : [];
        let scope = 0;
        for (const v of data) scope = (scope * 31 + v) | 0;
        return { on: canvas.classList.contains("on"), lights: [...card.querySelectorAll(".sp-look")].map((l) => getComputedStyle(l).opacity).join(" "), dashes: [...card.querySelectorAll(".sp-flash-wash")].map((e) => e.sp_at).join(" "), scope };
      };
    });
    await pg.evaluate(() => document.querySelector(".wc-code").scrollIntoView({ block: "center" }));
    return { ctx, pg, errors };
  };
  const comes = (pg, f, arg) => pg.waitForFunction(f, arg, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  const middle = async (pg) => { const r = await pg.locator(".wc-code").boundingBox(); return [r.x + r.width / 2, r.y + r.height / 2]; };
  const place = (pg) => pg.evaluate((c) => { const r = document.querySelector(c).getBoundingClientRect(); return [r.left, r.top, r.width, r.height].join(" "); }, CARD);
  // the bar as it is on the screen, and how unlike `was` it is: [the most any part of it differs, the mean], of 255
  const barNow = async (pg) => { const r = await pg.locator(".wc-bar").boundingBox(); return (await pg.screenshot({ clip: { x: r.x + 4, y: r.y + 4, width: r.width - 24, height: r.height - 8 } })).toString("base64"); };
  const unlike = (pg, was, is) => pg.evaluate(async (two) => {
    const [a, b] = await Promise.all(two.map(async (s) => {
      const bitmap = await createImageBitmap(new Blob([Uint8Array.from(atob(s), (c) => c.charCodeAt(0))])), g = new OffscreenCanvas(bitmap.width, bitmap.height).getContext("2d");
      g.drawImage(bitmap, 0, 0);
      return g.getImageData(0, 0, bitmap.width, bitmap.height).data;
    }));
    let most = 0, sum = 0;
    for (let i = 0; i < a.length; i++) { const d = Math.abs(a[i] - b[i]); most = Math.max(most, d); sum += d; }
    return [most, +(sum / a.length).toFixed(1)];
  }, [was, is]);
  // waits for the bar to be as it was in `was`, or plainly not: the engine puts a new grain in every picture (about 20 at most, 4
  // in the mean); a button with nothing raised round it is 160 out at its edges, and the foil turned 40 in the mean
  const barComes = async (pg, was, same) => {
    let by;
    for (const end = Date.now() + HANG; Date.now() < end;) { by = await unlike(pg, was, await barNow(pg)); if (same ? by[0] < 60 && by[1] < 8 : by[1] > 16) return { ok: true, by }; }
    return { ok: false, by };
  };
  const desk = { viewport: { width: 1440, height: 900 } }, phone = { viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true };

  {
    const { ctx, pg, errors } = await open(desk);
    const gl = await pg.evaluate(() => !!document.createElement("canvas").getContext("webgl2"));
    say("info", "this browser draws WebGL", String(gl));
    await pg.mouse.move(2, 2);
    const drawn = gl && await comes(pg, () => { const f = document.querySelector(".wc-foil.on"); return !!f && getComputedStyle(f).opacity === "1"; });
    const flat = drawn && await barNow(pg);   // as it is first drawn, before the mouse has been over it
    const still = await comes(pg, () => !document.querySelector(".wc-scope.on"));
    await pg.mouse.move(...await middle(pg));
    const runs = await comes(pg, () => !!document.querySelector(".wc-scope.on"));
    await pg.mouse.move(2, 2);
    const stops = await comes(pg, () => !document.querySelector(".wc-scope.on"));
    check("the home page's plugin card runs its code while the mouse is over it", still && runs && stops, JSON.stringify({ still, runs, stops }));
    if (gl) {
      const under = await pg.evaluate(() => { const [f, c] = [".wc-foil", ".way-card[data-way=\"plugin\"] .wc-face"].map((s) => document.querySelector(s).getBoundingClientRect()); return [f.left - c.left, f.top - c.top, f.right - c.right, f.bottom - c.bottom]; });
      check("the home page's plugin card has its hologram under all of it, for its bar and its border", drawn && under.every((d) => Math.abs(d) < 0.5), JSON.stringify(under));
      if (drawn) {
        const [x, y] = await middle(pg), where = await place(pg);
        await pg.mouse.move(x + 120, y);
        const tipped = await barComes(pg, flat, false), tip = await barNow(pg);
        await pg.mouse.down();
        await pg.mouse.move(x - 120, y, { steps: 6 });
        const dragged = await barComes(pg, tip, false), whereThen = await place(pg);
        await pg.mouse.up();
        await pg.mouse.move(2, 2);
        const after = await barComes(pg, flat, true), page = await pg.evaluate(() => location.pathname);
        check("the home page's plugin hologram turns under the mouse, and again as it is dragged, and then is as it was first drawn, the card where it was and the page still the home page",
          tipped.ok && dragged.ok && after.ok && whereThen === where && /\/(index\.html)?$/.test(page), JSON.stringify({ tipped, dragged, after, where, whereThen, page }));
      }
    }
    if (drawn) {
      await pg.mouse.move(2, 2);
      await barComes(pg, flat, true);
      await pg.evaluate(() => document.querySelector('.way-card[data-way="plugin"]').scrollIntoView({ block: "start" }));
      const top = await pg.evaluate(() => document.querySelector(".wc-bar").getBoundingClientRect().top);
      await pg.evaluate((by) => { for (const s of document.querySelectorAll(".ic-main, .ic-body")) if (s.scrollTop) s.scrollTop -= by; }, 300);
      const low = await barNow(pg);
      await pg.evaluate((by) => { for (const s of document.querySelectorAll(".ic-main, .ic-body")) if (s.scrollTop) s.scrollTop += by; }, 180);
      const turned = await barComes(pg, low, false);
      check("with a mouse, scrolling turns the home page's plugin hologram too", turned.ok, JSON.stringify({ top, turned }));
    }
    const wide = () => document.querySelector('.way-card[data-way="plugin"]').offsetWidth, was = await pg.evaluate(wide);
    await pg.setViewportSize({ width: 1100, height: 860 });   // the three still side by side, so the card is narrower
    const narrower = await comes(pg, (w) => document.querySelector('.way-card[data-way="plugin"]').offsetWidth < w - 20, was);
    await twoFrames(pg);
    const off = await pg.evaluate(() => {
      const mid = (e) => { const r = e.getBoundingClientRect(); return r.left + r.width / 2; }, lights = [...document.querySelectorAll(".wc-code .sp-look")];
      return [...document.querySelectorAll(".wc-code [data-step]")].map((s, i) => lights[i] ? +((mid(lights[i]) - mid(s)) / s.getBoundingClientRect().width).toFixed(2) : null);
    });
    check("the home page's plugin card, resized: each of its ring's lights is on its own number", narrower && off.length === 8 && off.every((o) => o !== null && Math.abs(o) < 0.1), JSON.stringify(off));
    check("no uncaught errors from the home page's plugin card", errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
  {
    const { ctx, pg, errors } = await open(phone);
    const runs = await comes(pg, () => !!document.querySelector(".wc-scope.on"));
    // the card's top put `y` px down the screen, and its code then
    const at = async (y) => { await pg.evaluate((y) => { const top = document.querySelector('.way-card[data-way="plugin"]').getBoundingClientRect().top; for (const s of document.querySelectorAll(".ic-main, .ic-body")) if (s.scrollHeight > s.clientHeight && getComputedStyle(s).overflowY !== "visible") s.scrollTop += top - y; }, y); await twoFrames(pg); return JSON.stringify(await pg.evaluate(() => window.codeNow())); };
    const first = await at(300), on = await at(240), further = await at(130), back = await at(300);
    await twoFrames(pg);
    const left = JSON.stringify(await pg.evaluate(() => window.codeNow()));
    check("on a phone held upright, scrolling plays the home page's plugin code, back again as it is scrolled back, and still when it is still",
      new Set([first, on, further]).size === 3 && back === first && left === first, JSON.stringify({ first, on, further, back, left }));
    if (await pg.evaluate(() => !!document.createElement("canvas").getContext("webgl2"))) {
      await comes(pg, () => { const f = document.querySelector(".wc-foil.on"); return !!f && getComputedStyle(f).opacity === "1"; });
      await at(420);
      const low = await barNow(pg);
      await at(130);
      const turned = await barComes(pg, low, false);
      check("on a phone, scrolling turns the home page's plugin hologram", turned.ok, JSON.stringify(turned));
    }
    await at(-700);   // off the top of the screen, past the bars too
    const stops = await comes(pg, () => !document.querySelector(".wc-scope.on"));
    check("on a phone the home page's plugin card shows its code running while it is on screen", runs && stops, JSON.stringify({ runs, stops }));
    const words = [];
    for (const way of ["web", "plugin", "app"]) {
      const card = pg.locator(`.way-card[data-way="${way}"]`);
      const colours = () => card.evaluate((c) => { for (const a of c.getAnimations({ subtree: true })) if (a instanceof CSSTransition) a.finish(); return [...c.querySelectorAll(".wc-name, .wc-lead")].map((e) => getComputedStyle(e).color).join(" "); });
      await card.evaluate((c) => c.scrollIntoView({ block: "center" }));
      const before = await colours(), r = await card.locator(".wc-name").boundingBox();
      // a pointer held over it, for the :hover a touch leaves: the same rule colours both, and Chromium in CI had now and
      // then dropped a tap's before it was read (its cause not found)
      await pg.mouse.move(r.x + r.width / 2, r.y + r.height / 2);
      const hover = await comes(pg, (w) => document.querySelector(`.way-card[data-way="${w}"]`).matches(":hover"), way);
      words.push({ way, hover, before, after: await colours() });
    }
    check("on a phone each of the home page's cards, in the hover a touch leaves, keeps its words' colours", words.every((w) => w.hover && w.after === w.before), JSON.stringify(words));
    check("no uncaught errors from the home page's cards on a phone", errors.length === 0, errors.slice(0, 3).join(" | "));
    await ctx.close();
  }
  {
    const { ctx, pg, errors } = await open({ ...phone, viewport: { width: 844, height: 390 } });
    const runs = await comes(pg, () => !!document.querySelector(".wc-scope.on")), was = await pg.evaluate(() => window.codeNow().dashes);
    check("on a phone on its side the home page's plugin code runs by itself", runs && await comes(pg, (w) => window.codeNow().dashes !== w, was) && errors.length === 0, errors.join(" | "));
    await ctx.close();
  }
  {
    const { ctx, pg } = await open({ ...phone, reducedMotion: "reduce" });
    const was = await pg.evaluate(() => window.codeNow());
    await pg.evaluate(() => { for (const s of document.querySelectorAll(".ic-main, .ic-body")) s.scrollTop += 60; });
    await twoFrames(pg);
    const is = await pg.evaluate(() => window.codeNow());
    check("on a phone with Reduce motion, scrolling leaves the home page's plugin code still", !was.on && JSON.stringify(is) === JSON.stringify(was), JSON.stringify({ was, is }));
    await ctx.close();
  }
  {
    const { ctx, pg, errors } = await open(desk, true);
    const asked = await comes(pg, () => window.glAsked);
    const bar = await pg.evaluate(() => ({ on: !!document.querySelector(".wc-foil.on"), buttons: getComputedStyle(document.querySelector(".wc-bar i")).opacity }));
    await pg.mouse.click(...await middle(pg));
    const opened = await comes(pg, () => /plugin\.html$/.test(location.pathname));
    check("in a browser with no WebGL the home page's plugin window has its printed buttons, and opens the plugin's page",
      asked && !bar.on && bar.buttons === "1" && opened && errors.length === 0, JSON.stringify({ asked, ...bar, opened, errors }));
    await ctx.close();
  }
};

// Record runs the code when nothing is playing, so a take starts with the music; with a run live, or with its
// preference off, it records what is there (main.js toggleRecording, native's MainWindow::recordingStarted). It logs
// its run in the step that lights the button: once the button is lit, the line is there or never will be.
const recordChecks = async (browser) => {
  const RAN = "recording started with nothing playing: running the code";
  const take = async ({ prefOff = false, playing = false } = {}) => {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1400, height: 900 } });
    ctx.setDefaultTimeout(HANG);
    await ctx.addInitScript((off) => { try { localStorage.setItem("sp-help-seen", "true"); if (off) localStorage.setItem("sp-record-runs-code", "false"); } catch {} }, prefOff);
    const pg = await ctx.newPage();
    const errors = [];
    pg.on("pageerror", (e) => errors.push(e.message));
    try {
      await pg.goto(BASE + "#app");
      await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
      if (playing) {
        await pg.evaluate(() => window.sonicPi.editor.setCode("live_loop :held do\n  play 60, release: 0.1\n  sleep 1\nend"));
        await pg.click("#btn-run");
        await pg.waitForFunction(() => window.sonicPi.liveJobs > 0, null, { timeout: HANG });
      } else {
        await pg.evaluate(() => window.sonicPi.editor.setCode("play 60, release: 0.1"));
      }
      await pg.click("#btn-record");
      const lit = await pg.waitForFunction(() => document.getElementById("btn-record").classList.contains("on"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
      const ran = await pg.evaluate((line) => window.sonicPi.logs.recent("GUI", 500).some((l) => l.includes(line)), RAN);
      const started = ran && await pg.waitForFunction(() => window.sonicPi.logs.recent("Runtime", 500).some((l) => /\brun \d+ started from buffer/.test(l)), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
      return { lit, ran, started, errors };
    } finally { await ctx.close(); }
  };
  const fresh = await take();
  check("Record, with nothing playing, runs the code", fresh.lit && fresh.ran && fresh.started && !fresh.errors.length, JSON.stringify(fresh));
  const off = await take({ prefOff: true });
  check("Record, with its preference off, only records", off.lit && !off.ran && !off.errors.length, JSON.stringify(off));
  const live = await take({ playing: true });
  check("Record, with a loop playing, records it as it is", live.lit && !live.ran && !live.errors.length, JSON.stringify(live));
};
// ── The DOM element count stays flat as the logs fill ──
// The four logs in the Logs pane and the two in the Debug pane each keep their last 5000 lines in memory and render
// only the rows near the scroll position (line-window.js). Before 2026-12-18 the Debug pane rendered all 5000 rows of
// each log: with a two-loop program playing and the pane open, the page dropped from 60 fps to 4 within a minute.
// This check plays nothing and reads no clock. It calls logs.add() 6000 times per log, opens both panes, calls
// logs.add() 6000 more times per log, then three times opens both panes and drags the panel divider. It counts DOM
// elements (including those in shadow roots) and document.getAnimations() before and after the second 6000.
// ── A full sample memory: a sample that does not fit is refused, and the player is told once a Run ──
// SuperSonic holds loaded samples in a pool with a ceiling (96 MB on a phone, main.js). The check fills it through
// the engine with buffers the runtime knows nothing of, then plays a sample: the load is refused, and the error
// pane says so in the player's terms. A second Run asks for the load again and says so again. Nothing is timed:
// each step waits for a run to start or for the error pane.
const sampleRefusedChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, ...devices["iPhone 15"] });
  ctx.setDefaultTimeout(HANG);
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage();
  const errors = [];
  pg.on("pageerror", (e) => errors.push(e.message));
  // the page's loader warns in the console each time a load of bd_haus fails (sonic_pi.js Bridge#loadBuffer), which
  // is each time the error is said
  let failed = 0;
  pg.on("console", (m) => { if (m.type() === "warning" && m.text().startsWith("sample bd_haus")) failed++; });
  // Runs `code` and waits for the run to have started.
  const run = async (code) => {
    const runs = await pg.evaluate(() => window.sonicPi.logs.recent("Runtime", 2000).filter((l) => /\brun \d+ started/.test(l)).length);
    await pg.evaluate((code) => window.sonicPi.editor.setCode(code), code);
    await pg.click("#btn-run");
    await pg.waitForFunction((runs) => window.sonicPi.logs.recent("Runtime", 2000).filter((l) => /\brun \d+ started/.test(l)).length > runs, runs, { timeout: HANG }).catch(timedOut);
  };
  const over = () => pg.waitForFunction(() => window.sonicPi.liveJobs === 0, null, { timeout: HANG }).catch(timedOut);
  // Plays bd_haus and returns the error pane's text once the pane shows.
  const play = async () => {
    await run("sample :bd_haus");
    await pg.waitForSelector("#error-pane:not([hidden])", { timeout: HANG }).catch(timedOut);
    const said = await pg.locator("#error-pane").textContent();
    await over();
    return said;
  };
  try {
    await pg.goto(BASE + "#app");
    await pg.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
    // a first run starts the engine: it loads a sample other than the one played below, and plays nothing
    await run("load_sample :loop_amen");
    await pg.evaluate(() => window.sonicPi.session.bridge.sampleReady("loop_amen"));
    await over();
    // The pool, taken in pieces of 16 MB down to 16 KB, each size until the engine refuses one: what is left free
    // is then less than bd_haus needs. A mono 16-bit WAV at the engine's own rate, so each takes four bytes a frame.
    const filled = await pg.evaluate(async () => {
      const engine = window.sonicPi.engine, rate = engine.audioContext.sampleRate;
      const wav = (frames) => {
        const b = new ArrayBuffer(44 + frames * 2), v = new DataView(b), text = (at, t) => { for (let i = 0; i < t.length; i++) v.setUint8(at + i, t.charCodeAt(i)); };
        text(0, "RIFF"); v.setUint32(4, 36 + frames * 2, true); text(8, "WAVEfmt "); v.setUint32(16, 16, true); v.setUint16(20, 1, true); v.setUint16(22, 1, true);
        v.setUint32(24, rate, true); v.setUint32(28, rate * 2, true); v.setUint16(32, 2, true); v.setUint16(34, 16, true); text(36, "data"); v.setUint32(40, frames * 2, true);
        return b;
      };
      let bufnum = 600, bytes = 0, code = "";
      for (let frames = 1 << 22; frames >= 1 << 12; frames >>= 2) {
        for (;;) {
          try { await engine.loadSample(bufnum, wav(frames)); bufnum++; bytes += frames * 4; }
          catch (e) { code = String(e?.code ?? e?.message ?? e); break; }
        }
      }
      return { bytes, code };
    });
    check("the sample memory on a phone fills, and SuperSonic refuses the next load as full", filled.bytes > 32 * 1024 * 1024 && filled.bytes < 96 * 1024 * 1024 && filled.code === "full", JSON.stringify(filled));
    const SAID = "The sample :bd_haus could not be loaded: the sample memory is full.";
    const first = await play();
    check("a sample the full memory refuses is said in the error pane", first.includes(SAID), first.slice(0, 300));
    await pg.keyboard.press("Escape");   // the pane away, so that the next one is the next Run's
    await pg.evaluate(() => { document.getElementById("error-pane").hidden = true; });
    const second = await play();
    check("the next Run asks for the sample again, and says so again", second.includes(SAID), second.slice(0, 300));
    check("each Run's load of the sample failed once", failed === 2, `${failed} failures in two Runs`);
    check("no page error while the sample memory was full", errors.length === 0, errors.join(" | "));
  } finally { await ctx.close(); }
};

const growthChecks = async (browser) => {
  const { ctx, pg, errors } = await appPage(browser, { viewport: { width: 1440, height: 900 } });
  const LINES = 6000;   // add() calls per log per round: more than the 5000 lines a log keeps
  const IN_PAGE = 400;  // most rows one log may have in the DOM. Set here, not read from logs.js
  const census = () => pg.evaluate(() => {
    const count = (root) => { let n = 0; for (const el of root.querySelectorAll("*")) { n++; if (el.shadowRoot) n += count(el.shadowRoot); } return n; };
    const inPage = (sel) => [...document.querySelector(sel).shadowRoot.querySelectorAll(".logs-body")].map((b) => b.querySelectorAll(".logs-line").length);
    return { elements: count(document), animations: document.getAnimations().length, inPage: [...inPage("#logs-pane"), ...inPage("#debug-pane .debug-logs")],
      logs: [...Object.values(window.sonicPi.logs.counts()), ...Object.values(window.sonicPi.oscLogs.counts())] };
  });
  // every tenth add() passes two lines of text, as an OSC bundle of two messages does
  const addLines = (n, round) => pg.evaluate(([n, round]) => {
    for (const logs of [window.sonicPi.logs, window.sonicPi.oscLogs]) for (const name of Object.keys(logs.counts())) for (let i = 0; i < n; i++) logs.add(name, i % 10 ? `${round} line ${i}` : `${round} line ${i}\n  and its second`);
  }, [n, round]);
  // open each pane and wait until its logs have drawn every added line (counts().waiting is 0)
  const showBoth = async () => {
    for (const [pane, logs] of [["debug", "oscLogs"], ["logs", "logs"]]) {
      await openPane(pg, pane);
      await pg.waitForFunction((logs) => Object.values(window.sonicPi[logs].counts()).every((c) => c.waiting === 0), logs, { timeout: HANG }).catch(timedOut);
      await settled(pg);
    }
  };
  await addLines(LINES, "first");
  await showBoth();
  const full = await census();
  check(`after ${LINES} add() calls each, all six logs keep 5000 lines and have at most ${IN_PAGE} rows in the DOM`,
    full.logs.length === 6 && full.logs.every((c, i) => c.lines === 5000 && c.inPage > 0 && c.inPage <= IN_PAGE && full.inPage[i] === c.inPage), JSON.stringify(full));
  await addLines(LINES, "second");
  for (let i = 0; i < 3; i++) {
    await showBoth();
    // drag the panel divider up 120px and back down
    const d = await pg.locator("#drawer-divider").boundingBox(), x = d.x + d.width / 3, y = d.y + d.height / 2;
    await pg.mouse.move(x, y);
    await pg.mouse.down();
    for (const dy of [-40, -80, -120, -80, -40, 0]) await pg.mouse.move(x, y + dy);
    await pg.mouse.up();
    await pg.mouse.move(700, 200);   // move off the divider so its tooltip hides
    await settled(pg);
  }
  const after = await census();
  // allow 20 extra elements for a tooltip or a status message
  check(`after ${LINES} more add() calls each, opening both panes and dragging the divider three times: the DOM element count and the animation count have not grown`,
    after.logs.every((c, i) => c.lines === 5000 && c.added > full.logs[i].added && c.waiting === 0 && after.inPage[i] > 0 && after.inPage[i] <= IN_PAGE) && after.elements <= full.elements + 20 && after.animations <= full.animations,
    JSON.stringify({ elements: [full.elements, after.elements], animations: [full.animations, after.animations], inPage: after.inPage, added: after.logs.map((c) => c.added) }));
  check("log growth check: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};
// The log and the cues have one form, on a phone as beside the code: one program run on each, and every line of the two
// panes read as it is shown (a phone had a short form of its own, without the cues' values)
const logFormChecks = async (browser) => {
  const read = async (options) => {
    const ctx = await browser.newContext({ ...HTTPS, ...options });
    ctx.setDefaultTimeout(HANG);
    await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
    const pg = await ctx.newPage();
    await pg.goto(BASE + "code.html");
    await pg.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
    await pg.evaluate(() => window.sonicPi.editor.setCode(`puts "one"\nputs "two"\ncue :tick, n: 3`));
    await pg.click("#btn-run");
    await pg.waitForFunction(() => document.getElementById("cues").shadowRoot.querySelector(".cue-row") && document.getElementById("log").shadowRoot.querySelector(".log-info")
      && document.getElementById("log").shadowRoot.querySelectorAll(".log-line").length >= 2, null, { timeout: HANG }).catch(timedOut);
    if (options.isMobile) { await pg.tap("#btn-help"); await pg.locator('#drawer-rail [data-drawer="output"]').tap(); }
    const shown = (id) => pg.evaluate((id) => [...document.getElementById(id).shadowRoot.querySelectorAll(".log-info, .log-head, .log-line, .cue-path, .cue-data")].filter((e) => e.getClientRects().length)
      .map((e) => `${getComputedStyle(e, "::before").content.replace(/^(none|normal)$/, "")}${e.textContent}`), id);
    const log = await shown("log");
    if (options.isMobile) await pg.locator('#strip-head [data-strip="cues"]').tap();
    const cues = await shown("cues");
    await ctx.close();
    return { log, cues };
  };
  const [wide, phone] = await Promise.all([read({ viewport: { width: 1280, height: 900 } }), read({ viewport: { width: 393, height: 760 }, isMobile: true, hasTouch: true })]);
  check("the log and the cues have one form, on a phone as beside the code: each block's header and branches, each cue with its value",
    phone.log.some((l) => l.includes("├─")) && phone.log.some((l) => l.includes("└─")) && phone.cues.includes("{n: 3}") && JSON.stringify(phone) === JSON.stringify(wide), JSON.stringify({ phone, wide }));
};

// ── A log scrolled back and scrolled back to its end ──
// The Debug pane's To SuperSonic log (logs.js, line-window.js). Nothing plays: oscLogs.add() adds the lines, and the
// page runs on Playwright's clock, so the second after a wheel that user-scroll.js counts as the player scrolling is
// clock time. A scroll is a wheel event dispatched on the log, then scrollTop set, so no browser scroll animation is
// involved. Each read waits two real frames first (requestAnimationFrame as it was before the clock was installed),
// so the browser has laid out the log and sent any scroll event of its own, such as a scroll anchoring adjustment.
// Before 2026-12-18, scroll anchoring moved the log up by the lines that came in while it was scrolled back, straight
// after the scroll to its end, and the log stopped following (CI, WebKit).
const logScrollChecks = async (browser) => {
  const { ctx, pg, errors } = await appPage(browser, { viewport: { width: 1400, height: 900 } });
  await pg.waitForFunction(() => /ready|Error/.test(document.getElementById("status-engine")?.textContent ?? ""), null, { timeout: HANG }).catch(timedOut);
  await openPane(pg, "debug");
  await pg.evaluate(() => {
    const box = document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelector(".logs-body"), frame = window.requestAnimationFrame.bind(window);
    let n = 0;
    const ours = /"sonic-pi-beep", (\d+), 0, 1$/;
    window.__log = {
      frames: () => new Promise((done) => frame(() => frame(done))),
      add: (count) => { for (let i = 0; i < count; i++) window.sonicPi.oscLogs.add("To SuperSonic", `/s_new "sonic-pi-beep", ${++n}, 0, 1`); return n; },
      // a wheel event in the log (user-scroll.js), then the scroll; resolves after the log's scroll handler has run
      scrollTo: (end, by = 0) => new Promise((done) => {
        box.addEventListener("scroll", () => done(), { once: true });
        box.dispatchEvent(new WheelEvent("wheel", { deltaY: end ? 1000 : by, bubbles: true }));
        box.scrollTop = end ? box.scrollHeight : box.scrollTop + by;
      }),
      state: () => {
        const newest = [...box.querySelectorAll(".logs-line")].reverse().map((l) => ours.exec(l.textContent)).find(Boolean);
        return { top: Math.round(box.scrollTop), client: box.clientHeight, height: box.scrollHeight, atEnd: box.scrollTop + box.clientHeight >= box.scrollHeight - 4,
          waiting: window.sonicPi.oscLogs.counts()["To SuperSonic"].waiting, newest: newest ? Number(newest[1]) : null };
      },
    };
  });
  // From here the page runs on the fake clock: no waitForFunction on it (it waits on frames, which the clock holds)
  const t0 = Date.now();
  await pg.clock.install({ time: t0 });
  await pg.clock.pauseAt(t0 + 1000);
  const read = async () => { await pg.evaluate(() => window.__log.frames()); return pg.evaluate(() => window.__log.state()); };
  const addAndDraw = async (count) => { const n = await pg.evaluate((c) => window.__log.add(c), count); await pg.clock.runFor(50); return n; };   // logs.js draws on the next frame
  const filled = await addAndDraw(600);   // twice the lines logs.js IN_PAGE keeps in the DOM
  const full = await read();
  await pg.evaluate(() => window.__log.scrollTo(false, -300));
  const back = await read();
  await pg.clock.runFor(1100);   // past user-scroll.js USER_SCROLL_MS: logs.js holds new lines for that second after a wheel
  const held = await addAndDraw(30);
  const kept = await read();
  check("a log scrolled back stays where it was as 30 lines are added",
    full.atEnd && full.newest === filled && !back.atEnd && !kept.atEnd && kept.top === back.top && kept.waiting === 0 && kept.newest < held,
    JSON.stringify({ full, back, kept }));
  await pg.evaluate(() => window.__log.scrollTo(true));
  const end = await read();
  await pg.clock.runFor(1100);
  const more = await addAndDraw(5);
  const following = await read();
  check("scrolled back to its end, the log shows the lines added meanwhile and follows the next 5",
    end.atEnd && end.newest === held && following.atEnd && following.newest === more, JSON.stringify({ end, following }));
  // The cue pane (main.js addCue, line-window.js), on the same clock. sonicPi.addCue() adds the cues: "/cue/fill" with
  // its number as the data, which cueWindow reads. scrollTo() works as __log.scrollTo does, on #cues.
  await pg.evaluate(() => {
    const box = document.querySelector("#cues");
    let n = 0;
    window.__cues = {
      add: (count) => { for (let i = 0; i < count; i++) window.sonicPi.addCue("/cue/fill", `[${++n}]`); return n; },
      // count the rows put into the pane from here on, and the rows put in again (taken out and put back)
      watch: () => {
        const root = box.shadowRoot, seen = new WeakSet(root.querySelectorAll(".shadow-pane > *")), r = (window.__cueRows = { added: 0, again: 0 });
        new MutationObserver((list) => { for (const m of list) for (const x of m.addedNodes) if (x.nodeType === 1) { if (seen.has(x)) r.again++; else { seen.add(x); r.added++; } } })
          .observe(root, { childList: true, subtree: true });
      },
      scrollTo: (top, wheel) => new Promise((done) => {
        box.addEventListener("scroll", () => done(), { once: true });
        if (wheel) box.dispatchEvent(new WheelEvent("wheel", { deltaY: top === "end" ? 1000 : -1000, bubbles: true }));
        box.scrollTop = top === "end" ? box.scrollHeight : top;
      }),
      offEnd: () => Math.round(box.scrollHeight - box.scrollTop - box.clientHeight),
    };
  });
  const cues = async (count) => { const n = await pg.evaluate((c) => window.__cues.add(c), count); await pg.clock.runFor(50); return n; };   // main.js paintPanes draws on the next frame
  const frames = () => pg.evaluate(() => window.__log.frames());
  await cues(400);
  await pg.evaluate(() => window.__cues.watch());
  for (let i = 0; i < 10; i++) { await pg.evaluate(() => window.__cues.add(5)); await pg.clock.runFor(16); }   // 50 more, 5 a frame
  await frames();
  const filling = { ...(await pg.evaluate(() => window.__cueRows)), ...(await cueWindow(pg)) };
  check("the cue pane puts each cue into the page once as it arrives, never puts back a row already shown, and follows its end",
    filling.added === 50 && filling.again === 0 && runsOn(filling.ns) && filling.rows === 150 && filling.ns.at(-1) === 450 && filling.atEnd,
    JSON.stringify({ ...filling, ns: `${filling.ns[0]}…${filling.ns.at(-1)} (${filling.ns.length})` }));
  // scrolled back to its top at once with the wheel (a fling, or Home): older rows come in above, and the row that was
  // at the top of the window stays at the top of the view, as far down as at scrollTop 0 (line-window.js scroll handler)
  const cueBefore = await cueWindow(pg);
  await pg.evaluate(() => window.__cues.scrollTo(0, true));
  await frames();
  const cueLeft = await cueWindow(pg);
  await pg.clock.runFor(1100);
  await cues(30);
  await frames();
  const cueHeld = await cueWindow(pg);
  // to the top again, not by the player: the pane has let go of its end, and older rows come in again
  await pg.evaluate(() => window.__cues.scrollTo(0, false));
  await frames();
  const cueOlder = await cueWindow(pg);
  await pg.evaluate(() => window.__cues.scrollTo("end", true));
  await frames();
  const cueCaughtUp = await cueWindow(pg);
  const span = (w) => `${w.ns[0]}…${w.ns.at(-1)} (${w.rows} rows, ${w.seen} at the top of the view, ${w.seenAt} px down${w.atEnd ? ", at its end" : ""})`;
  check("scrolled back to its top, the cue pane brings older cues in above what is seen, which stays where it is, holds there as 30 cues are added, and follows again from the newest once scrolled to its end",
    !cueLeft.atEnd && runsOn(cueLeft.ns) && cueLeft.ns[0] < cueBefore.ns[0] && cueLeft.seen === cueBefore.ns[0] && cueHeld.ns.join() === cueLeft.ns.join() && cueHeld.seenAt === cueLeft.seenAt && !cueHeld.atEnd
      && runsOn(cueOlder.ns) && cueOlder.ns[0] < cueHeld.ns[0] && cueOlder.seen === cueHeld.ns[0] && cueOlder.seenAt === cueLeft.seenAt
      && runsOn(cueCaughtUp.ns) && cueCaughtUp.atEnd && cueCaughtUp.rows === 150 && cueCaughtUp.ns.at(-1) === 480,
    JSON.stringify({ before: span(cueBefore), left: span(cueLeft), held: span(cueHeld), older: span(cueOlder), caughtUp: span(cueCaughtUp) }));
  // A wheel scroll the browser animates (WebKit on Linux, Chromium on Linux and Windows): a wheel event, then scrollTop
  // moving up 10 px a frame, here for 30 frames with a cue added each frame. Within the second after the wheel,
  // line-window.js draw() must not set scrollTop to the end: before 2026-11-17 it did, and the scroll stopped at its
  // first frame. A second after, 10 more cues, and the pane is still off its end and no longer following.
  await pg.clock.runFor(1100);
  await cues(5);
  await frames();
  let stoppedAt = null;
  await pg.evaluate(() => document.querySelector("#cues").dispatchEvent(new WheelEvent("wheel", { deltaY: -300, bubbles: true })));
  for (let frame = 0; frame < 30 && stoppedAt === null; frame++) {
    const expected = await pg.evaluate(() => { const box = document.querySelector("#cues"); box.scrollTop = Math.max(0, box.scrollTop - 10); return box.scrollTop; });
    await frames();   // the scroll event, and the pane's scroll handler
    await pg.evaluate(() => window.__cues.add(1));
    await pg.clock.runFor(16);
    if ((await pg.evaluate(() => document.querySelector("#cues").scrollTop)) > expected + 1) stoppedAt = frame;
  }
  await pg.clock.runFor(1100);
  await cues(10);
  await frames();
  const animated = { stoppedAt, offEnd: await pg.evaluate(() => window.__cues.offEnd()), following: await pg.evaluate(() => window.sonicPi.panes().cues.following) };
  check("an animated wheel scroll moves the cue pane off its end while cues are added, and the new cues do not move it back",
    animated.stoppedAt === null && animated.offEnd >= 40 && animated.following === false, JSON.stringify(animated));
  const cleared = await pg.evaluate(() => {
    for (const id of ["log-clear", "cue-clear"]) document.getElementById(id).click();
    return ["#log", "#cues"].map((s) => { const b = document.querySelector(s); return { rows: b.shadowRoot.querySelector(".shadow-pane").children.length, empty: b.hasAttribute("data-empty") }; });
  });
  check("Clear empties the log and the cues", cleared.every((c) => c.rows === 0 && c.empty), JSON.stringify(cleared));
  check("log scroll check: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};
const flashLeftChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1400, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage();
  await pg.goto(BASE + "#app");
  await pg.waitForFunction(() => /ready|Error/.test(document.getElementById("status-engine")?.textContent ?? ""), null, { timeout: HANG });
  // From here this page runs on the fake clock: no waitForFunction on it (it waits on frames, which the clock holds)
  const t0 = Date.now();
  await pg.clock.install({ time: t0 });
  await pg.clock.pauseAt(t0 + 1000);
  const FADE = 700, STEP = 1000, ROUNDS = 20;   // STEP: longer than a lit line's fade and its glow's (flash-fade.js GLOW_MS)
  await pg.evaluate((fade) => {
    const ed = window.sonicPi.editor, root = document.querySelector("#editor-mount").shadowRoot;
    document.body.classList.remove("reduce-motion");
    ed.setCode("live_loop :drums do\n  synth :hollow, note: :e2, sustain: 30\n  sleep 0.5\n  sample :bd_haus\n  sleep 0.5\n  sample :sn_dolf\n  sleep 1\nend");
    ed.setFlashFade(fade);
    ed.setFlashGlow(true);
    // each animation started on a shape or on a part of it (its edge, its glow's rings): [shape, animation, part]
    const shapeOf = (el) => (el.classList?.contains("sp-flash-wash") ? el : el.closest?.(".sp-flash-wash"));
    window.__given = [];
    const animate = Element.prototype.animate;
    Element.prototype.animate = function (...args) {
      const a = animate.apply(this, args), shape = shapeOf(this);
      if (shape) window.__given.push([shape, a, this]);
      return a;
    };
    window.__made = 0;
    new MutationObserver((rs) => { for (const r of rs) for (const n of r.addedNodes) if (n.classList?.contains("sp-flash-wash")) window.__made++; })
      .observe(root, { subtree: true, childList: true });
    ed.setHeld([{ ran: null, line: 1, by: "block" }, { ran: null, line: 2, by: "sound" }, { ran: null, line: 8, by: "block" }]);
  }, FADE);
  await pg.clock.runFor(100);
  for (let i = 0; i < ROUNDS; i++) {
    if (i === ROUNDS / 2) await pg.evaluate(() => window.sonicPi.editor.flash({ edges: true }));   // Run, its colour on every lit shape's edge
    for (const [line, by] of [[1, "block"], [2, "sound"], [4, "sound"], [6, "sound"]]) {
      await pg.evaluate(([n, b]) => window.sonicPi.editor.flashLines(new Map([[n, b]])), [line, by]);
      await pg.clock.runFor(STEP);   // a line inside it out, and its shape taken away on the frame after
      await pg.evaluate(() => { for (const [, a] of window.__given) if (a.playState === "running") a.finish(); });   // the moment's animations over
    }
  }
  // the shapes still drawn: their animations not cancelled, on each part, more than the part has slots for (its
  // edge two: its dashes and Run's colour; the shape and each ring one)
  const drawn = await pg.evaluate(() => {
    const live = window.__given.filter(([shape, a]) => shape.isConnected && a.playState !== "idle");
    const onPart = new Map();
    for (const [, , part] of live) onPart.set(part, (onPart.get(part) ?? 0) + 1);
    const note = document.querySelector("#editor-mount").shadowRoot.querySelector(".sp-flash-washes > .sp-flash-wash[data-line=\"2\"]:not(.sp-flash-block)");
    return {
      crowded: [...onPart].filter(([part, n]) => n > (part.classList.contains("sp-flash-body") ? 2 : 1)).map(([part, n]) => `${part.getAttribute("class")}: ${n}`),
      noteRings: note?.querySelectorAll(".sp-flash-ring").length ?? 0,
      noteGiven: window.__given.filter(([shape]) => shape === note).length,   // the note's shape: the same one all along, lit at every round
    };
  });
  check("a lit shape lit again and again has one animation going on each of its parts, those before it cancelled, ended or not: a held note with its glow hit 20 times",
    drawn.crowded.length === 0 && drawn.noteRings > 0 && drawn.noteGiven >= ROUNDS * (2 + drawn.noteRings), JSON.stringify(drawn));
  await pg.evaluate(() => window.sonicPi.editor.setHeld([]));   // the loop let go: its shape fades out and goes
  await pg.clock.runFor(2 * FADE);
  const gone = await pg.evaluate(() => {
    const gone = window.__given.filter(([shape]) => !shape.isConnected);
    const shapes = new Set(gone.map(([shape]) => shape));
    return {
      made: window.__made, goneShapes: shapes.size, goneBlocks: [...shapes].filter((s) => s.classList.contains("sp-flash-block")).length,
      left: gone.filter(([, a]) => a.playState !== "idle").length,   // idle: cancelled
      drawnNow: document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-flash-washes > .sp-flash-wash").length,
    };
  });
  check("a lit shape the editor no longer draws has had every animation it was given cancelled: the lines inside a held loop lit and out again 20 times each, then the loop let go",
    gone.goneShapes >= 2 * ROUNDS + 1 && gone.goneBlocks >= 1 && gone.drawnNow === 0 && gone.left === 0, JSON.stringify(gone));
  await ctx.close();
};
// The plugin page's preview and the page's own sound: one is heard at a time, and the last asked for is the one. An
// example left playing on the Examples page kept Sound on from doing anything (29 December 2026).
const previewSoundChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  const pg = await ctx.newPage(), errors = [];
  pg.on("pageerror", (e) => errors.push(e.message));
  const heard = () => pg.evaluate(() => {
    const f = document.querySelector("#plugin .showcase iframe"), w = f?.contentWindow;
    return { page: window.sonicPi.liveJobs, sounding: document.body.classList.contains("sounding"), preview: !!w?.spAudioContext && w.spAudioContext === f.showcase.audio && w.spAudioContext.state === "running", says: document.querySelector("#plugin .showcase-sound span")?.textContent };
  });
  const until = (fn) => pg.waitForFunction(fn, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  await pg.goto(BASE + "examples.html");
  await pg.locator(".qs-card.flip-front .qs-run:not(.qs-stop)").click();
  await until(() => window.sonicPi?.liveJobs > 0 && document.body.classList.contains("sounding"));
  await pg.click('#site-nav [data-tab="plugin"]');
  await until(() => document.querySelector("#plugin .showcase iframe")?.contentWindow?.document.getElementById("status-engine")?.textContent.trim().startsWith("running"));
  const before = await heard();
  await pg.evaluate(() => document.querySelector("#plugin .showcase-sound").click());
  // the example stopped, its last sound gone, and the preview still heard after it
  await until(() => { const w = document.querySelector("#plugin .showcase iframe")?.contentWindow; return window.sonicPi.liveJobs === 0 && !document.body.classList.contains("sounding") && w?.spAudioContext?.state === "running"; });
  const on = await heard();
  check("an example still playing on the plugin page is stopped by the preview's Sound on, and the preview is heard", before.page > 0 && before.sounding && !before.preview && before.says === "Sound on" && on.page === 0 && !on.sounding && on.preview && on.says === "Sound off", JSON.stringify({ before, on }));
  await pg.evaluate(() => { window.sonicPi.editor.setCode("live_loop :held do\n  play 60, release: 0.1\n  sleep 1\nend"); document.getElementById("btn-run").click(); });
  await until(() => window.sonicPi.liveJobs > 0 && document.querySelector("#plugin .showcase iframe")?.contentWindow?.document.getElementById("statusbar") && !document.querySelector("#plugin .showcase iframe").contentWindow.spAudioContext);
  const run = await heard();
  check("a run on the page silences the preview, and plays on", run.page > 0 && !run.preview && run.says === "Sound on" && errors.length === 0, JSON.stringify({ run, errors }));
  await ctx.close();
};
const openingChecks = async (browser) => {
  // The plugin page's opening picture is its preview (live-wall.js): turned beside the words, or on a phone on a
  // building over them, and flat in its own place once scrolled to, its sound button in the row under it. With
  // Reduce animations it is there from the start, with no room left over the words for a building. In a big window it is
  // the page's column that scrolls, not the page: listening to the page alone, it never left the words (23 December 2026)
  for (const [what, viewport, reducedMotion] of [["a wide window", { width: 1280, height: 900 }, "no-preference"], ["a big window", { width: 2320, height: 1580 }, "no-preference"], ["a phone", { width: 393, height: 659 }, "no-preference"], ["a phone with Reduce animations", { width: 393, height: 659 }, "reduce"]]) {
    const open = await browser.newPage({ ...HTTPS, viewport, reducedMotion });
    open.setDefaultTimeout(HANG);
    await open.goto(BASE + "plugin.html");
    const still = reducedMotion === "reduce", slim = viewport.width <= 900;
    await open.waitForFunction((still) => (still ? document.querySelector("#plugin.lw-flat") : document.querySelector("#plugin .showcase.lw-away")), still, { timeout: HANG }).catch(timedOut);
    if (slim && !still) await open.waitForFunction(() => document.querySelector(".lw-street")?.style.backgroundImage, null, { timeout: HANG }).catch(timedOut);
    const look = () => open.evaluate(() => {
      const at = (s) => document.querySelector(s).getBoundingClientRect(), wall = at("#plugin .showcase"), words = at("#plugin header h1"), row = at("#plugin .showcase-row"), sound = at("#plugin .showcase-sound"), buy = at("#plugin .plugin-buy"), street = document.querySelector(".lw-street");
      return { turned: getComputedStyle(document.querySelector("#plugin .showcase")).transform !== "none", over: wall.bottom <= words.top + 1, beside: wall.left > words.left + 100 && wall.top < words.bottom, words: Math.round(words.top), building: !street.hidden,
        inRow: sound.top >= row.top - 1 && sound.bottom <= row.bottom + 1 && Math.abs(sound.right - row.right) < 2, buyInRow: buy.top >= row.top - 1 && buy.bottom <= row.bottom + 1 && buy.right < sound.left && buy.left > row.left, under: row.top >= wall.bottom - 1, wide: document.getElementById("info-body").scrollWidth <= innerWidth };
    });
    const first = await look();
    // the Buy button on the way down: the preview came across it and covered it (23 December 2026). Beside the words it
    // goes down over the preview, on show all the way, to the row under it; on a phone it stays in the words, over what goes behind them
    const buy = { covered: [], steps: 0 };
    for (let to = 0; to <= 900 && !still; to += 100) {
      const at = await open.evaluate(async (to) => {
        const page = [document.querySelector("#plugin").closest(".ic-main"), document.getElementById("info-body")].find((e) => /auto|scroll/.test(getComputedStyle(e).overflowY) && e.scrollHeight > e.clientHeight + 1);
        page.scrollTo({ top: to, behavior: "instant" });
        for (let i = 0; i < 3; i++) await new Promise(requestAnimationFrame);
        const b = document.querySelector("#plugin .plugin-buy"), r = b.getBoundingClientRect(), seen = r.top > 100 && r.bottom < innerHeight;
        return { seen, over: seen && [0.1, 0.5, 0.9].every((x) => b.contains(document.elementFromPoint(r.left + r.width * x, r.top + r.height / 2))) };
      }, to);
      if (at.seen) buy.steps++;
      if (at.seen ? !at.over : !slim && to < 600) buy.covered.push(to);
    }
    await open.evaluate(() => { const row = document.querySelector("#plugin .showcase-row"); row.scrollIntoView({ block: "end", behavior: "instant" }); if (innerHeight > 1200) row.closest(".ic-main").scrollTop = 320; });
    await open.waitForFunction(() => !document.querySelector("#plugin .showcase.lw-away"), null, { timeout: HANG }).catch(timedOut);
    const then = await look();
    check(`the plugin page on ${what} opens on its preview${still ? " in its own place" : slim ? " on a building over the words" : " turned beside the words"}, and scrolled to it is flat with its sound button in the row under it`,
      (still ? !first.turned && !first.building && first.words < 250 : first.turned && (slim ? first.over && first.building : first.beside && !first.building)) && first.wide && !then.turned && then.inRow && then.under, JSON.stringify({ first, then }));
    check(`the plugin page on ${what}: ${still || slim ? "the Buy button stays in the words" : "the Buy button goes down with the preview, to the row under it"}, with nothing over it on the way`,
      buy.covered.length === 0 && (still || buy.steps > 2) && then.buyInRow === !(still || slim), JSON.stringify({ buy, inRow: then.buyInRow }));
    await open.close();
  }
  // to a section from the list, on a phone too busy to say it is scrolling: one scroll takes it there. The section was
  // put in its place while the scroll to it still ran, and the page jerked between the two (23 December 2026)
  const phone = await browser.newContext({ ...HTTPS, viewport: { width: 393, height: 760 }, isMobile: true, hasTouch: true }), pl = await phone.newPage();
  await pl.goto(BASE + "plugin.html"); await pl.waitForSelector("#plugin .showcase.lw-away", { timeout: HANG }).catch(timedOut); await settled(pl);
  const jump = await pl.evaluate(async () => {
    const to = document.getElementById("randomisation"), page = document.getElementById("info-body"), calls = [], own = Element.prototype.scrollIntoView;
    Element.prototype.scrollIntoView = function (o) { if (this === to) calls.push(o.behavior); return own.call(this, o); };
    let busy = 0;
    page.addEventListener("scroll", () => { if (busy++ < 3) { const end = performance.now() + 260; while (performance.now() < end); } });
    document.querySelector('.ic-side a[href="#randomisation"]').click();
    const aiming = () => page.dataset.aiming !== undefined, frame = () => new Promise(requestAnimationFrame);
    while (aiming()) await frame();
    Element.prototype.scrollIntoView = own;
    return { calls, busy, top: to.getBoundingClientRect().top, bars: parseFloat(getComputedStyle(page).scrollPaddingTop) };
  });
  check("a section picked from the list on a phone is gone to in one scroll, however busy the page is, and lands clear of the bars",
    jump.busy > 0 && jump.calls.length === 1 && jump.calls[0] === "smooth" && jump.top >= jump.bars && jump.top < jump.bars + 60, JSON.stringify(jump));
  await phone.close();
  // a mouse's wheel scrolls in jumps: the preview glides to where each has it, and with a scroll of no wheel's (a
  // trackpad's, a finger's) it is there at the next frame. Its wheel is told here, on a clock of the check's own: how
  // big a notch is, and how it is smoothed, is each browser's and each system's
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  const pg = await ctx.newPage();
  await pg.goto(BASE + "plugin.html");
  await pg.waitForFunction(() => document.querySelector("#plugin .showcase.lw-away"), null, { timeout: HANG }).catch(timedOut);
  await clockOn(pg);
  const scrolled = async (top, wheel) => {
    await pg.evaluate(([top, wheel]) => {
      const page = [document.querySelector("#plugin").closest(".ic-main"), document.getElementById("info-body")].find((e) => /auto|scroll/.test(getComputedStyle(e).overflowY) && e.scrollHeight > e.clientHeight + 1);
      if (wheel) page.dispatchEvent(new WheelEvent("wheel", { ...wheel, bubbles: true, composed: true }));
      page.scrollTo({ top, behavior: "instant" });
      page.dispatchEvent(new Event("scroll"));   // the browser's own comes on its own time, not the clock's
    }, [top, wheel]);
    const at = [];
    for (let i = 0; i < 90; i++) { await pg.clock.runFor(16); at.push(await look()); }
    return at;
  };
  // where its middle is on the screen: its turning alone glided at first, and it still went up with the page's jump (23 December 2026)
  const look = () => pg.evaluate(() => { const b = document.querySelector("#plugin .showcase").getBoundingClientRect(); return [b.left + b.width / 2, b.top + b.height / 2]; });
  const far = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1]), went = {};
  // one says it is a notch (Firefox's), the other nothing of the kind (a mouse on a Mac), and it is the jump that tells
  for (const [what, wheel] of [["a notch", { deltaMode: 1, deltaY: 3 }], ["a jump", { deltaMode: 0, deltaY: 40 }]]) {
    await scrolled(0, null);
    const start = await look(), at = await scrolled(200, wheel), steps = at.map((v, i) => far(v, i ? at[i - 1] : start));
    went[what] = { all: far(start, at.at(-1)), most: Math.max(...steps), moving: steps.filter((d) => d > 0.05).length, left: far(at[80], at.at(-1)) };
  }
  const smooth = await scrolled(100, null);
  check("the plugin page's preview glides on the screen after a notch of a mouse's wheel, whatever the mouse says of itself, and goes with any other scroll as it is",
    Object.values(went).every((w) => w.all > 20 && w.most < 12 && w.moving > 20 && w.left < 0.05) && far(smooth[1], smooth.at(-1)) < 0.05, JSON.stringify({ went, smooth: [smooth[0], smooth[1], smooth.at(-1)] }));
  await ctx.close();
  await previewSoundChecks(browser);
};
// The status bar's words, with the help panel shut: the chevron that opens and shuts the panel is in the bar, and what is
// going on and the version are clear of it (in a plugin, the version of its resize grip too), with the side column there and hidden. They
// overlapped in the plugin (11 December 2026). And the chevron brings back a help pane, whatever was open last: after
// the preferences, which open in the side column, its chevron opened them again (23 December 2026).
const cornerChecks = async (browser) => {
  for (const plugin of [false, true]) {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1100, height: 760 } });
    ctx.setDefaultTimeout(HANG);
    if (plugin) await asPlugin(ctx, "");
    else await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
    const pg = await ctx.newPage();
    await pg.goto(BASE + "code.html");
    await pg.waitForFunction(() => !!window.sonicPi?.editor && !document.body.classList.contains("panel-open") && !!document.getElementById("status-version").textContent, null, { timeout: HANG }).catch(timedOut);
    const where = plugin ? "in the plugin" : "on the web";
    for (const side of ["there", "hidden"]) {
      if (side === "hidden") { await pg.click("#side-grip"); await pg.waitForFunction(() => document.body.classList.contains("side-shut"), null, { timeout: HANG }).catch(timedOut); }
      const at = await pg.evaluate(() => {
        const box = (r) => r && { left: r.left, top: r.top, right: r.right, bottom: r.bottom };
        const words = document.createRange();
        words.selectNodeContents(document.getElementById("status-version"));
        const state = document.createRange();
        state.selectNodeContents(document.getElementById("status-engine"));
        return { words: box(words.getBoundingClientRect()), state: box(state.getBoundingClientRect()), chevron: box(document.getElementById("status-help").getBoundingClientRect()), resize: box(document.getElementById("plugin-grip")?.getBoundingClientRect()), bar: box(document.getElementById("statusbar").getBoundingClientRect()) };
      });
      const clear = (a, b) => !b || a.right <= b.left || b.right <= a.left || a.bottom <= b.top || b.bottom <= a.top;
      const looked = at.words.right > at.words.left && at.chevron.right > at.chevron.left && at.chevron.bottom > at.bar.top && (!plugin || !!at.resize);
      check(`the status bar's words are clear of the help panel's chevron ${where}, with the side column ${side}`, looked && at.state.right > at.state.left && clear(at.words, at.chevron) && clear(at.state, at.chevron) && clear(at.state, at.words) && clear(at.words, at.resize), JSON.stringify(at));
    }
    await pg.click("#side-grip");   // the side column back
    await pg.click("#btn-prefs");
    await pg.waitForFunction(() => document.body.classList.contains("prefs-open"), null, { timeout: HANG }).catch(timedOut);
    await pg.click("#btn-prefs");
    await pg.waitForFunction(() => !document.body.classList.contains("prefs-open"), null, { timeout: HANG }).catch(timedOut);
    await pg.click("#status-help");
    const back = await pg.evaluate(() => ({ pane: document.body.dataset.drawer, prefs: document.body.classList.contains("prefs-open") }));
    const lit = () => pg.evaluate(() => { const b = document.getElementById("status-help"), r = b.getBoundingClientRect(); return { pane: document.body.dataset.drawer, pressed: b.getAttribute("aria-pressed"), left: r.left, top: r.top }; });
    const opened = await lit();
    await pg.click("#status-help");
    const shut = await lit();
    await pg.click("#status-help");   // open again, for what follows
    check(`the status bar's chevron opens the help panel and shuts it, down while it is open, and stays where it is, ${where}`, !!opened.pane && opened.pressed === "true" && !shut.pane && shut.pressed === "false" && Math.abs(opened.left - shut.left) < 1 && Math.abs(opened.top - shut.top) < 2, JSON.stringify({ opened, shut }));
    // the panel slides: held part way, it is part way up with its pane at full height; put away part way, its pane is
    // drawn until it is down, then nothing is left of the slide. Under Reduce animations it does not move at all
    const slide = await pg.evaluate(async () => {
      const $ = (id) => document.getElementById(id), top = () => $("drawer-divider").getBoundingClientRect().top;
      const move = () => document.getAnimations().find((a) => a.effect?.target?.id === "main");
      const over = async () => { const m = move(); if (m) { m.finish(); await m.finished; await new Promise(requestAnimationFrame); } };
      await over();
      const up = top(), tall = $("drawer").offsetHeight;
      $("status-help").click();
      const m = move();
      if (!m) return { up, tall, moved: false };
      m.pause(); m.currentTime = 60;
      const part = top(), held = $("drawer").offsetHeight, pane = document.body.dataset.drawer;
      await over();
      const down = top(), left = $("drawer").offsetHeight, rest = document.body.dataset.leaving ?? null;
      const still = document.body.classList.contains("panel-sliding");
      $("status-help").click();
      await over();
      return { up, tall, moved: true, part, held, pane, down, left, rest, still, back: top() };
    });
    check(`the help panel slides away and back ${where}, its pane drawn until it is down`, slide.moved && slide.up < slide.part && slide.part < slide.down && slide.held === slide.tall && slide.pane === "" && slide.left === 0 && slide.rest === null && !slide.still && Math.abs(slide.back - slide.up) < 1, JSON.stringify(slide));
    await pg.emulateMedia({ reducedMotion: "reduce" });
    await pg.waitForFunction(() => document.body.classList.contains("reduce-motion"), null, { timeout: HANG }).catch(timedOut);
    const still = await pg.evaluate(() => { const b = document.getElementById("status-help"), any = () => document.getAnimations().some((a) => a.effect?.target?.id === "main"); b.click(); const one = any(); b.click(); return one || any(); });
    check(`and under Reduce animations it does not slide ${where}`, still === false);
    await pg.emulateMedia({ reducedMotion: "no-preference" });
    await pg.waitForFunction(() => !document.body.classList.contains("reduce-motion"), null, { timeout: HANG }).catch(timedOut);
    // the bars along the foot of the code drag as the divider does, from a gap or from a buffer, which a drag does not
    // choose and a press does; the volume's own drag leaves the panel alone
    const dragBar = async (sel, dy, at = null) => {
      const b = await pg.locator(sel).boundingBox(), x = b.x + (at ?? b.width / 2), y = b.y + Math.min(b.height / 2, 20);
      const now = () => pg.evaluate(() => ({ top: document.getElementById("drawer-divider").getBoundingClientRect().top, pane: document.body.dataset.drawer, buffer: document.querySelector('#buffer-tabs .buffer-tab[aria-selected="true"], #buffer-tabs .buffer-tab.active')?.textContent ?? null }));
      const was = await now();
      await pg.mouse.move(x, y); await pg.mouse.down(); await pg.mouse.move(x, y + dy / 2); await pg.mouse.move(x, y + dy); await pg.mouse.up();
      await settled(pg);
      return { was, is: await now() };
    };
    const went = (d, dy) => Math.abs(d.is.top - d.was.top - dy) < 3 && d.is.pane === d.was.pane && d.is.buffer === d.was.buffer;
    const drags = { gap: await dragBar("#editor-foot", -60, 24), buffer: await dragBar("#buffer-tabs .buffer-tab >> nth=3", 40), metronome: await dragBar(".link-bar.second-bar", 30, 5), volume: await dragBar("#lk-volume", 30) };
    check(`the bar along the foot of the code drags the help panel's divider ${where}, from a gap, a buffer and beside the metronome, and not from the volume`, went(drags.gap, -60) && went(drags.buffer, 40) && went(drags.metronome, 30) && went(drags.volume, 0) && !!drags.gap.was.buffer, JSON.stringify(drags));
    const away = await dragBar("#editor-foot", 600, 24), again = await dragBar("#editor-foot", -300, 24);
    check(`dragged to the foot of the window the bar puts the help panel away, and up again brings it back ${where}`, away.is.pane === "" && !!again.is.pane, JSON.stringify({ away, again }));
    // at the side column's narrowest, and at a middling width, every control on the metronome's bar is whole and inside it, the tempo's words too
    for (const width of [780, 1100]) {
      await pg.setViewportSize({ width, height: 760 });
      const strip = await pg.evaluate(() => {
        const bar = document.querySelector(".link-bar.second-bar").getBoundingClientRect(), bpm = document.getElementById("lk-bpm");
        const at = ["#lk-tap", "#lk-bpm", ".lk-level-col"].map((q) => { const r = document.querySelector(q).getBoundingClientRect(); return [r.left, r.right]; });
        return { bar: [bar.left, bar.right], at, cut: bpm.scrollWidth - bpm.clientWidth, heights: [...new Set(["#lk-tap", "#lk-bpm", ".lk-level-col", ".set-chip", ".buffer-tab.active", ".jam-toggle"].map((q) => Math.round(document.querySelector(q).getBoundingClientRect().height)))] };
      });
      check(`the metronome's bar in a ${width}px window has every control whole, in a row, and as tall as the buffers ${where}`, strip.at.every(([l, r], i) => r > l + 20 && l >= (i ? strip.at[i - 1][1] : strip.bar[0]) - 0.5) && strip.at.at(-1)[1] <= strip.bar[1] + 0.5 && strip.cut <= 0 && strip.heights.length === 1, JSON.stringify(strip));
    }
    // the buffers' boxes are 2px apart, each cut at its corners with the bar showing between (one long box was behind them
    // all: 23 December 2026), and the first and last fill the row's ends
    const boxes = [];
    for (const width of [393, 780, 1100]) {
      await pg.setViewportSize({ width, height: 760 });
      boxes.push(await pg.evaluate(() => {
        const at = [...document.querySelectorAll(".buffer-tab")].map((t) => { const r = t.getBoundingClientRect(), half = parseFloat(getComputedStyle(t, "::before").width) / 2, mid = r.left + r.width / 2; return [mid - half, mid + half]; });
        const row = document.querySelector(".buffer-tabs-list").getBoundingClientRect();
        return { behind: getComputedStyle(document.querySelector(".buffer-tabs-list")).backgroundColor, gaps: at.slice(1).map(([l], i) => l - at[i][1]), ends: [at[0][0] - row.left, row.right - at.at(-1)[1]] };
      }));
    }
    check(`the buffers' boxes are 2px apart, with nothing behind them, and fill their row from end to end ${where}`, boxes.every((b) => b.behind === "rgba(0, 0, 0, 0)" && b.gaps.every((g) => Math.abs(g - 2) <= 0.1) && b.ends.every((e) => Math.abs(e) <= 0.1)), JSON.stringify(boxes));
    // jam's row and its grid, on a phone's width and a wide one: RUN, SHOW and EXEC fill their box from top to foot (RUN
    // stopped 3px short of it, 23 December 2026), and nothing is against the bar's edge or the status line
    const jams = [];
    for (const width of [393, 1100]) {
      await pg.setViewportSize({ width, height: 760 });
      for (let kind = 0; kind < 2; kind++) {
        await pg.click(".jam-toggle");
        jams.push(await pg.evaluate(() => { const r = (e) => e.getBoundingClientRect(), box = r(document.querySelector(".jam-modes")), foot = r(document.getElementById("editor-foot")), all = [...document.querySelectorAll("#buffer-tabs :is(.set-chip, .jam-modes, .jam-toggle, .buffer-tab)")].map(r); return { short: [...document.querySelectorAll(".jam-mode")].map((m) => [r(m).top - box.top, box.bottom - r(m).bottom]), over: Math.min(...all.map((b) => b.top)) - foot.top, under: r(document.getElementById("statusbar")).top - Math.max(...all.map((b) => b.bottom)) }; }));
      }
      await pg.click(".jam-toggle");   // jam off again
    }
    check(`jam's RUN, SHOW and EXEC fill their box, with room over and under the pads ${where}`, jams.every((j) => j.short.length === 3 && j.short.flat().every((d) => d >= 0 && d <= 1.1) && j.over >= 6 && j.under >= 4), JSON.stringify(jams));
    // A pad has no flash of its own: it shrinks as it is pressed and fills as it is picked. The flash it had went from the
    // accent to white and back, and turning jam on set it off on every buffer picked before (Sam, 23 Dec 2026). An
    // animation is there from the first style after the change, so what is running is read in the same task.
    {
      const running = (sel) => pg.evaluate((sel) => {
        const b = document.querySelector(sel);
        if (b.matches(".jam-toggle")) b.click(); else for (const type of ["pointerdown", "pointerup"]) b.dispatchEvent(new PointerEvent(type, { bubbles: true, cancelable: true, isPrimary: true }));
        const pads = [...document.querySelectorAll(".buffer-tab")];
        return { on: document.querySelector("#buffer-tabs").classList.contains("jam-on"), picked: pads.findIndex((p) => p.classList.contains("active")), flashing: document.getAnimations().filter((a) => a.animationName && pads.includes(a.effect.target)).length };
      }, sel);
      const mode = await pg.evaluate(() => { const on = document.querySelector(".jam-mode.on").dataset.mode; document.querySelector('.jam-mode[data-mode="show"]').click(); return on; });   // a tap plays nothing
      const seen = [];
      for (const sel of ['.buffer-tab[data-idx="1"]', '.buffer-tab[data-idx="2"]', ".jam-toggle", '.buffer-tab[data-idx="1"]', '.buffer-tab[data-idx="1"]', '.buffer-tab[data-idx="0"]']) seen.push(await running(sel));
      await pg.evaluate((mode) => { document.querySelector(`.jam-mode[data-mode="${mode}"]`).click(); for (let i = 0; i < 2; i++) document.querySelector(".jam-toggle").click(); }, mode);
      check(`a buffer's pad fills as it is picked and never flashes, as jam is turned on or a pad is tapped ${where}`,
        seen.map((s) => s.picked).join() === "1,2,2,1,1,0" && seen.map((s) => s.on).join() === "false,false,true,true,true,true" && seen.every((s) => s.flashing === 0), JSON.stringify(seen));
    }
    // Drive is with the global time warp, in the row over the tempo's, whole at the column's narrowest too, and in line with it
    await pg.click("#lk-more");   // its row brought by the arrow
    const beside = [];
    for (const width of [780, 1100]) {
      await pg.setViewportSize({ width, height: 760 });
      beside.push(await pg.evaluate(() => { const r = (q) => document.querySelector(q).getBoundingClientRect(), row = r("#lk-warp-row"), volume = r(".lk-level-col"), all = ["#lk-warp-slider", "#lk-warp", "#lk-drive"].map(r); return { ends: all[2].right - volume.right, row: [row.left, row.right, row.height], at: all.map((a) => [a.left, a.right]), middles: all.map((a) => a.top + a.height / 2) }; }));
    }
    check(`Drive is beside the global time warp, whole and in line with it, and ends where the volume does ${where}`, beside.every((s) => Math.abs(s.ends) <= 0.5 && s.row[2] >= 40 && s.at.every(([l, r], i) => r > l + 20 && l >= (i ? s.at[i - 1][1] : s.row[0]) - 0.5) && s.at[2][1] <= s.row[1] + 0.5 && Math.max(...s.middles) - Math.min(...s.middles) <= 1), JSON.stringify(beside));
    // a side column dragged very wide: the controls keep their size, at its right (Tap went right across it, 23 December 2026)
    await pg.setViewportSize({ width: 2200, height: 760 });
    const wide = await pg.evaluate(() => { const r = (q) => document.querySelector(q).getBoundingClientRect(), bar = r("#link-section > .link-bar"), tap = r("#lk-tap"), volume = r(".lk-level-col"); return { bar: bar.width, tap: tap.width, volume: volume.width, left: tap.left - bar.left, right: bar.right - volume.right }; });
    check(`in a wide side column the metronome's controls stay their size, at the right, the chevron after them ${where}`, wide.bar > 500 && wide.tap <= 89 && wide.volume <= 161 && wide.right >= 0 && wide.right <= 29, JSON.stringify(wide));
    await pg.setViewportSize({ width: 1100, height: 760 });
    // Drive fills its five slants by ratio, evenly under a drag: 40px of it is a quarter of the whole range
    const drive = await pg.locator("#lk-drive").boundingBox(), fills = [];
    await pg.focus("#lk-drive");
    await pg.keyboard.press("Home");
    const filled = () => pg.evaluate(() => { const d = document.getElementById("lk-drive"), v = (n) => Number(d.style.getPropertyValue(n)); return [Number(d.getAttribute("aria-valuenow")), v("--full") + v("--part") + v("--hot")]; });
    fills.push(await filled());
    await pg.mouse.move(drive.x + 30, drive.y + 13);
    await pg.mouse.down();
    for (let i = 1; i <= 4; i++) { await pg.mouse.move(drive.x + 30, drive.y + 13 - 40 * i); fills.push(await filled()); }
    await pg.mouse.up();
    check(`Drive fills its slants evenly as it is dragged ${where}`, [25, 50, 100, 200, 400].every((v, i) => Math.abs(fills[i][0] - v) <= 1 && Math.abs(fills[i][1] - i * 1.25) < 0.03), JSON.stringify(fills));
    // its tip is the toolbar's Δ's, word for word: they do the same
    const tip = async (id) => { await pg.mouse.move(400, 300); await pg.waitForFunction(() => !document.querySelector(".sp-tip.in"), null, { timeout: HANG }).catch(timedOut); await pg.hover(id); await pg.waitForFunction(() => !!document.querySelector(".sp-tip.in")?.textContent, null, { timeout: HANG }).catch(timedOut); return pg.evaluate(() => document.querySelector(".sp-tip.in")?.textContent ?? null); };
    const tips = [await tip("#btn-help"), await tip("#status-help")];
    check(`the status bar's chevron has the same tip as the toolbar's ${where}`, !!tips[0] && tips[0] === tips[1], JSON.stringify(tips));
    check(`the help panel's chevron opens a help pane ${where} after the preferences were open`, !!back.pane && !back.prefs, JSON.stringify(back));
    // two quick clicks on a divider, clear of its buttons, put away what it divides off; one does nothing
    const bar = async (id, clickCount) => { const b = await pg.locator(id).boundingBox(); await pg.mouse.click(b.x + b.width / 2, b.width > b.height ? b.y + b.height / 2 : b.y + 60, { clickCount }); return pg.evaluate(() => ({ pane: document.body.dataset.drawer, side: !document.body.classList.contains("side-shut") })); };
    const [one, two, side] = [await bar("#drawer-divider", 1), await bar("#drawer-divider", 2), await bar("#panel-divider", 2)];
    check(`two quick clicks on a divider close the help panel, and the side column, ${where}, and one closes neither`, !!one.pane && one.side && !two.pane && two.side && !side.side, JSON.stringify({ one, two, side }));
    await ctx.close();
  }
};
// The tempo field in a plugin whose host says the tempo: read, not written. Pointed at, its tip says where the tempo is
// changed; a click, a double click, a drag or a scroll on it leaves the tempo as it was and puts no caret in it. It let
// no pointer through at first (pointer-events: none), so its tip never showed (Sam, 13 December 2026). The page's own
// session can't start here (it needs the plugin's engine), so the field is put as main.js's hostLeadsTempo leaves it.
const hostTempoChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1440, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  await asPlugin(ctx, "");
  const pg = await ctx.newPage();
  await pg.goto(BASE + "code.html");
  await pg.waitForSelector("#lk-bpm", { state: "visible" });
  const said = await pg.evaluate(() => {
    document.body.classList.add("host-tempo");
    const f = document.getElementById("lk-bpm");
    f.readOnly = true;
    f.tabIndex = -1;
    f.title = "Sonic Pi automatically syncs to your DAW's tempo. Use your DAW's controls to change the tempo.";
    delete f.dataset.tipTitle;
    return f.value;
  });
  const box = await pg.locator("#lk-bpm").boundingBox();
  const [x, y] = [box.x + box.width / 2, box.y + box.height / 2];
  await pg.mouse.move(x, y);
  const tipped = await pg.waitForFunction(() => /Use your DAW's controls to change the tempo/.test(document.querySelector(".sp-tip.in")?.textContent ?? ""), null, { timeout: HANG }).then(() => true, (e) => void timedOut(e));
  check("in a plugin whose host says the tempo, the tempo field's tip shows as it is pointed at, and says to change the tempo in the DAW", !!tipped);
  const after = [];
  const look = async (what) => after.push(await pg.evaluate((what) => { const f = document.getElementById("lk-bpm"); return { what, value: f.value, caret: document.activeElement === f }; }, what));
  await pg.mouse.click(x, y); await look("click");
  await pg.mouse.dblclick(x, y); await look("double click");
  await pg.mouse.move(x, y); await pg.mouse.down(); await pg.mouse.move(x, y - 40, { steps: 4 }); await pg.mouse.up(); await look("drag");
  await pg.mouse.move(x, y); await pg.mouse.wheel(0, -100); await look("scroll");
  check("…and a click, a double click, a drag or a scroll on it leaves the tempo as it was, with no caret in the field", after.every((a) => a.value === said && !a.caret), JSON.stringify({ said, after }));
  await ctx.close();
};
// The buffers' bar and the metronome's are one bar, 40px, the numbers in line with SET, JAM and the tempo. In a plugin each
// buffer has a sync light under its number: over the status line, or, with help open or on a narrow page, in a bar of
// 48px. A light is clicked anywhere under its number, and the number is not. The code runs up under the site's bar, folded or not.
const bufferBarChecks = async (browser) => {
  // The set's popover: its name and its buffers' are typed over where they are and kept, and in a plugin each buffer has a
  // SYNC and there is one for them all, the same as the lights under the numbers
  const setsPanel = async (plugin) => {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1440, height: 900 } });
    ctx.setDefaultTimeout(HANG);
    if (plugin) await asPlugin(ctx, "");
    const pg = await ctx.newPage();
    await pg.goto(BASE + "code.html"); await pg.waitForSelector(".buffer-tab", { state: "visible" }); await settled(pg);
    const lit = () => pg.evaluate(() => { const on = (s) => [...document.querySelectorAll(s)].flatMap((e, i) => (e.getAttribute("aria-pressed") === "true" ? [i] : [])).join(); return [on(".buffer-arm"), on(".sv-buffer .sv-sync"), document.querySelector(".sv-sync-all")?.getAttribute("aria-pressed") ?? null]; });
    await pg.click(".set-chip");
    await pg.click(".sv-typed-name"); await pg.keyboard.press("ControlOrMeta+a"); await pg.keyboard.type("Night Drive");
    await pg.click(".sv-buffer:nth-child(3) .sv-buffer-name"); await pg.keyboard.type("bass");
    const synced = [];
    if (plugin) {
      for (const press of [".sv-buffer:nth-child(3) .sv-sync", ".buffer-arm >> nth=5", ".sv-sync-all", ".sv-buffer:nth-child(1) .sv-sync", ".sv-sync-all", ".sv-sync-all"]) {
        if (press.startsWith(".buffer-arm")) await pg.locator(press).evaluate((e) => e.click()); else await pg.click(press);   // a real press outside the popover shuts it
        synced.push(await lit());
      }
    }
    await pg.click(".sv-buffer:nth-child(3) .sv-number");
    const kept = await pg.evaluate(() => { const w = window.sonicPi.workspace; return { set: w.set().name, buffer: w.bufferName(2), active: w.active, open: !document.getElementById("sets-menu").hidden, shown: document.querySelector(".sv-buffer:nth-child(3) .sv-buffer-name")?.value, syncs: document.querySelectorAll(".sv-sync").length }; });
    await ctx.close();
    return { kept, synced };
  };
  const [webSets, pluginSets] = await Promise.all([setsPanel(false), setsPanel(true)]);
  check("the set's popover: its name and a buffer's are typed over in place and kept, and a buffer's number shows it", [webSets, pluginSets].every(({ kept: k }) => k.set === "Night Drive" && k.buffer === "bass" && k.shown === "bass" && k.active === 2 && k.open) && webSets.kept.syncs === 0, JSON.stringify([webSets.kept, pluginSets.kept]));
  const every = "0,1,2,3,4,5,6,7", butOne = "1,2,3,4,5,6,7";
  check("…and in a plugin its SYNC buttons and the lights are the same, one buffer or all of them", JSON.stringify(pluginSets.synced) === JSON.stringify([["2", "2", "mixed"], ["2,5", "2,5", "mixed"], [every, every, "true"], [butOne, butOne, "mixed"], [every, every, "true"], ["", "", "false"]]), JSON.stringify(pluginSets.synced));
  const at = async (plugin, viewport) => {
    const ctx = await browser.newContext({ ...HTTPS, viewport });
    ctx.setDefaultTimeout(HANG);
    if (plugin) await asPlugin(ctx, "");
    const pg = await ctx.newPage();
    const open = async () => { await pg.goto(BASE + "code.html"); await pg.waitForSelector(".buffer-tab", { state: "visible" }); await settled(pg); };
    const look = () => pg.evaluate(() => {
      const box = (s) => { const e = document.querySelector(s); return e?.getClientRects().length ? e.getBoundingClientRect() : null; }, round = (n) => Math.round(n * 10) / 10;
      const middle = (s) => { const b = box(s); return b && round(b.top + b.height / 2); };
      const foot = document.getElementById("editor-foot"), under = 2 + (parseFloat(getComputedStyle(foot).getPropertyValue("--under-h")) || 0);   // the 2px past the editor's end, and the status line's height when the bar's surface goes on under it
      const top = foot.getBoundingClientRect().top, light = document.querySelector(".buffer-arm"), l = box(".buffer-arm");
      const hit = (y, x = l.left + l.width / 2) => document.elementFromPoint(x, y), number = box(".buffer-tab"), metronome = box("#link-section > .link-bar");
      // how each bar looks: the same at every width (ui/second-bar.css)
      const looks = Object.fromEntries(["#site-nav", "#toolbar", "#editor-foot"].map((s) => { const e = document.querySelector(s), c = getComputedStyle(e), f = getComputedStyle(e, "::before"); return [s, [c.backgroundColor, c.borderTop, c.borderBottom, c.boxShadow, f.display, f.backgroundColor, f.backgroundImage.replace(/[\d.]+px/g, "its height"), f.backdropFilter || f.webkitBackdropFilter].join(" ")]; }));
      // and what is in them, and at the window's foot: the same thing in the same colours and type, whatever the width
      const frame = Object.fromEntries(["#site-nav .sn-stop", "#site-nav .ic-tab-home .logo-icon", "#site-nav .sn-brand", "#statusbar", "#status-help", "#status-engine", "#status-version", "#lk-tap", "#lk-bpm", "#lk-drive"].map((s) => { const e = document.querySelector(s); if (!e) return [s, null]; const c = getComputedStyle(e); return [s, [s.startsWith("#lk") || !!e.getClientRects().length, c.color, c.backgroundColor, c.fontFamily, c.fontSize, c.fontWeight, c.borderTopColor, c.clipPath].join(" ")]; }));
      const sheet = document.getElementById("toolbar").getBoundingClientRect().top + parseFloat(getComputedStyle(document.getElementById("toolbar"), "::before").top);   // where the frost under both top bars begins
      // the code really goes up there: nothing round it cuts it off below the bars (a phone's did, and its frost had nothing under it)
      const cut = (() => { const names = []; for (let e = document.getElementById("editor-mount"); e && e !== document.body; e = e.parentElement) if (e.getBoundingClientRect().top > 0.5 && getComputedStyle(e).overflowY !== "visible") names.push(e.id); return names; })();
      return { looks, frame, cut, sheet: round(sheet), bar: round(foot.getBoundingClientRect().height - under), site: round(box("#site-nav").height), metronome: metronome && [round(metronome.top - top), round(metronome.height)], under: round(box("#editor-mount").top),
        middles: { number: middle(".buffer-tab"), set: middle(".set-chip"), jam: middle(".jam-toggle"), tap: middle("#lk-tap"), tempo: middle("#lk-bpm"), volume: middle(".lk-level-col") },
        lights: l ? document.querySelectorAll(".buffer-arm").length : 0, clicks: l && { light: hit(l.top + 8) === light, top: hit(l.top + 2) === light, left: hit(l.top + 8, l.left + 2) === light, right: hit(l.top + 8, l.right - 2) === light, number: hit(number.top + number.height * 0.75)?.classList.contains("buffer-tab"), "the line beside them": innerWidth <= 760 || !document.body.classList.contains("under-status") || document.elementFromPoint(l.left - 60, l.top + 14)?.id === "statusbar" } };
    });
    await open();
    const got = { open: await look() };
    if (viewport.width > 760) {
      await pg.click("#site-nav .sn-close");
      await settled(pg);
      got.folded = await look();
    }
    if (plugin && viewport.width > 760) {
      await pg.click("#btn-help");
      await pg.waitForFunction(() => document.body.classList.contains("under-divider"));
      await settled(pg);
      got.help = await look();
    }
    await ctx.close();
    return got;
  };
  const inLine = (m) => { const all = Object.values(m).filter((v) => v != null); return Math.max(...all) - Math.min(...all) <= 0.5; };
  const clicked = (g) => g.lights > 0 && Object.values(g.clicks).every(Boolean);
  const [web, plugin, narrow, narrowPlugin] = await Promise.all([at(false, { width: 1440, height: 900 }), at(true, { width: 1440, height: 900 }), at(false, { width: 700, height: 800 }), at(true, { width: 700, height: 800 })]);
  check("the buffers' bar and the metronome's are one height, 40px, and 48 in a plugin with help open, everything in them in line, and a sync light is clicked under its number",
    [[web.open, 40], [plugin.open, 40], [plugin.help, 48]].every(([g, h]) => g.bar === h && g.metronome[0] === 0 && g.metronome[1] === h && inLine(g.middles) && g.middles.jam != null) && web.open.lights === 0 && clicked(plugin.open) && clicked(plugin.help), JSON.stringify({ web: web.open, plugin: plugin.open, help: plugin.help }));
  check("on a narrow page the bar is 40px on the web and 48 in a plugin, and a light is clicked under its number", narrow.open.bar === 40 && narrowPlugin.open.bar === 48 && clicked(narrowPlugin.open), JSON.stringify({ narrow, narrowPlugin }));
  check("the code goes up under the site's bar as well as the toolbar, whatever the width, and one sheet of frost is over it", [web.open, web.folded, narrow.open].every((g) => g.under === 0 && g.sheet === 0 && !g.cut.length), JSON.stringify([web.open, web.folded, narrow.open].map((g) => [g.under, g.sheet, g.cut])));
  check("the bars look the same on a narrow page as on a wide one: their colour, frost and lines", JSON.stringify(narrow.open.looks) === JSON.stringify(web.open.looks), JSON.stringify({ wide: web.open.looks, narrow: narrow.open.looks }));
  check("the stop, Home, the line at the window's foot and the tempo's controls look the same on a narrow page as on a wide one", JSON.stringify(narrow.open.frame) === JSON.stringify(web.open.frame), JSON.stringify({ wide: web.open.frame, narrow: narrow.open.frame }));
};
// A first visit: a starter that is only code, and a note at Run that says how to start and stop, the code moved down
// clear of it (welcome.js). Once the code has been started and stopped, it goes, and there is one at Help (main.js
// showHelpHint), the Δ swelling out of itself, gone for good once Help is opened. Closed by its ×, or a click anywhere
// else, it goes at once, and the one at Help waits for the next visit.
const helpHintChecks = async (browser) => {
  for (const [width, height] of [[1280, 800], [390, 760]]) {
    const first = await browser.newPage({ ...HTTPS, viewport: { width, height } });
    first.setDefaultTimeout(HANG);
    await first.goto(BASE + "#app");
    await first.waitForSelector("#welcome:not([hidden])", { timeout: HANG }).catch(timedOut);
    await twoFrames(first);
    // on a phone Run is so near the edge that the caret, kept clear of the note's cut corner, is 3px right of its middle
    const welcome = await first.evaluate(() => {
      const el = document.getElementById("welcome"), code = window.sonicPi.editor.getCode();
      if (!el || el.hidden) return { code };
      const n = el.getBoundingClientRect(), run = document.getElementById("btn-run"), c = run.getBoundingClientRect(), view = window.sonicPi.editor.view;
      return { code, says: el.textContent, icons: [...el.querySelectorAll("[role=img]")].map((g) => g.getAttribute("aria-label")).join(""), tip: el.classList.contains("sp-tip"), beneath: n.top - c.bottom,
        aim: Math.abs(n.left + parseFloat(el.style.getPropertyValue("--caret-x")) - (c.left + c.width / 2)), clear: view.coordsAtPos(0).top - n.bottom, onScreen: n.left >= 0 && n.right <= innerWidth, inks: [...el.querySelectorAll("[role=img]")].map((g) => getComputedStyle(g).backgroundColor).join() === ["btn-run", "btn-stop"].map((id) => getComputedStyle(document.querySelector(`#${id} .tb-glyph`)).backgroundColor).join(), hinting: run.classList.contains("hinting"), name: run.getAttribute("aria-label") };
    });
    check(`at ${width}px a first visit's code is only code, no comments`, /^live_loop/.test(welcome.code) && !welcome.code.includes("#"), JSON.stringify(welcome.code));
    check(`at ${width}px a first visit has a note at Run saying how to start and stop, their signs in the buttons' own colour, clear of the code`,
      /Welcome to Sonic Pi!/.test(welcome.says) && welcome.icons === "▶■" && welcome.inks && welcome.tip && welcome.beneath > 0 && welcome.aim <= 4 && welcome.clear > 0 && welcome.clear < 40 && welcome.onScreen && welcome.hinting && welcome.name === "Run", JSON.stringify(welcome));
    await first.click("#btn-run");
    await first.waitForFunction(() => !document.getElementById("btn-run").classList.contains("hinting"), null, { timeout: HANG }).catch(timedOut);
    check(`at ${width}px the note stays while the code plays, Run no longer swelling, and there is no other note`, await first.evaluate(() => !!document.querySelector("#welcome:not([hidden])") && !document.querySelector("#btn-run.hinting") && !document.getElementById("help-hint")));
    await first.click("#btn-stop");
    await first.waitForSelector("#help-hint:not([hidden])", { timeout: HANG }).catch(timedOut);
    await twoFrames(first);
    const after = await first.evaluate(() => ({ welcome: !!document.getElementById("welcome"), room: document.getElementById("editor-mount").style.paddingTop, tips: ["btn-run", "btn-stop"].map((id) => { const b = document.getElementById(id); return b.title || b.dataset.tip || ""; }) }));
    check(`at ${width}px, stopped, the note goes, the code goes back up, and Run and Stop have their tooltips`, !after.welcome && after.room === "" && after.tips.every(Boolean), JSON.stringify(after));
    const hint = await first.evaluate(() => {
      const el = document.getElementById("help-hint");
      if (!el || el.hidden) return null;
      const r = document.querySelector("#btn-help .tb-glyph").getBoundingClientRect(), e = getComputedStyle(document.getElementById("btn-help"), "::before"), c = document.getElementById("btn-help").getBoundingClientRect(), g = e.content === "none" ? { left: NaN, top: NaN, width: 0, height: 0 } : { left: c.left + c.width / 2 - parseFloat(e.width) / 2, top: c.top + c.height / 2 - parseFloat(e.height) / 2, width: parseFloat(e.width), height: parseFloat(e.height) };
      // the note a tooltip, as the button's own: beneath it, its caret's point (tooltip.js placeTip --caret-x) at the button's middle
      const n = el.getBoundingClientRect(), point = n.left + parseFloat(el.style.getPropertyValue("--caret-x"));
      return { off: Math.hypot((g.left + g.width / 2) - (r.left + r.width / 2), (g.top + g.height / 2) - (r.top + r.height / 2)), says: el.textContent,
        tip: el.classList.contains("sp-tip"), beneath: n.top - c.bottom, aim: Math.abs(point - (c.left + c.width / 2)) };
    });
    check(`at ${width}px it then points at Help: the Δ's echo centred on it and a note beneath it, drawn as a tooltip with its caret at the button`,
      hint && hint.off < 1 && /Press Δ for help/.test(hint.says) && hint.tip && hint.beneath > 0 && hint.aim <= 1, JSON.stringify(hint));
    await first.click("#btn-help");
    await first.reload();
    await first.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
    await twoFrames(first);
    check(`at ${width}px, once Help has been opened, neither note comes back`, await first.evaluate(() => !document.getElementById("help-hint") && !document.getElementById("welcome")));
    await first.close();
    const shut = await browser.newPage({ ...HTTPS, viewport: { width, height } });
    shut.setDefaultTimeout(HANG);
    await shut.goto(BASE + "#app");
    await shut.click("#welcome .dialog-close").catch(timedOut);
    await twoFrames(shut);
    const notes = () => shut.evaluate(() => ({ welcome: !!document.getElementById("welcome"), help: !!document.getElementById("help-hint"), room: document.getElementById("editor-mount").style.paddingTop, hinting: document.getElementById("btn-run").classList.contains("hinting") }));
    const closed = await notes();
    await shut.reload();
    await shut.waitForSelector("#help-hint:not([hidden])", { timeout: HANG }).catch(timedOut);
    const next = await notes();
    check(`at ${width}px the note at Run goes at its ×, with no other in its place, and the next visit has the one at Help`,
      !closed.welcome && !closed.help && closed.room === "" && !closed.hinting && next.help && !next.welcome, JSON.stringify({ closed, next }));
    await shut.evaluate(() => localStorage.clear());
    await shut.reload();
    await shut.waitForSelector("#welcome:not([hidden])", { timeout: HANG }).catch(timedOut);
    await twoFrames(shut);
    await shut.click("#welcome .sp-tip-title");
    const kept = await notes();
    const line3 = await shut.evaluate(() => { const v = window.sonicPi.editor.view, r = v.coordsAtPos(v.state.doc.line(3).to); return [r.left - 2, (r.top + r.bottom) / 2]; });
    await shut.mouse.click(...line3);
    await twoFrames(shut);
    const away = { ...(await notes()), line: await shut.evaluate(() => { const s = window.sonicPi.editor.view.state; return s.doc.lineAt(s.selection.main.head).number; }) };
    check(`at ${width}px a click on the note leaves it, and one in the code closes it with the caret on the line clicked`, kept.welcome && !away.welcome && !away.help && away.room === "" && away.line === 3, JSON.stringify({ kept, away }));
    await shut.close();
  }
};
// Sonic Pi on a phone's screen, as a video of it shows it (Sam, 14 December 2026): the bar's Home is the app's icon, its
// π and arcs centred on the tile (they sat 19 of its 310 units low at first) and in the colour the theme writes on the
// accent (white was 1.36:1 on Phosphor's green), and the name is quiet at the right of the line at the window's foot.
// The top menu's words stay where they are from a page to the editor and back: the fold in the editor is in the code icon's
// place, and as big as it. Smaller, it moved the words on a phone by up to 5px (29 December 2026). And the bar under it, the
// page's or the editor's toolbar, ends at the same place.
const menuStillChecks = async (browser) => {
  for (const [width, height] of [[1280, 900], [440, 900], [393, 760], [375, 700], [320, 600]]) {
    const ctx = await browser.newContext({ ...HTTPS, viewport: { width, height } }), pg = await ctx.newPage();
    ctx.setDefaultTimeout(HANG);
    await pg.goto(BASE + "plugin.html");
    await pg.waitForFunction(() => window.sonicPi?.keys && [...document.fonts].every((f) => f.status !== "loading"), null, { timeout: HANG }).catch(timedOut);
    const to = async (tab) => {
      await pg.evaluate((tab) => document.querySelector(`#site-nav .ic-tab[data-tab="${tab}"]`).click(), tab);
      await pg.waitForFunction((code) => document.body.classList.contains("info-open") !== code, tab === "code", { timeout: HANG }).catch(timedOut);
      // the bar is fitted a frame after it changes size (main.js fitAll)
      await twoFrames(pg); await twoFrames(pg);
      return pg.evaluate((under) => ({ words: [...document.querySelectorAll("#site-nav .ic-tab")].filter((t) => t.offsetParent).map((t) => { const r = t.getBoundingClientRect(); return [t.dataset.tab, r.left, r.top]; }), foot: document.querySelector(under).getBoundingClientRect().bottom }), tab === "code" ? "#toolbar" : "#site-strip");
    };
    const page = await to("plugin"), code = await to("code"), back = await to("plugin");
    const moved = (a, b) => Math.max(...a.map(([tab, x, y], i) => (b[i]?.[0] === tab ? Math.hypot(x - b[i][1], y - b[i][2]) : Infinity)));
    const by = [moved(page.words, code.words), moved(page.words, back.words)], feet = [page.foot, code.foot, back.foot];
    check(`at ${width}px the top menu's words and the foot of the bar under them stay where they are, from a page to the editor and back`, page.words.length >= 5 && page.words.length === code.words.length && by.every((d) => d < 0.5) && page.foot > 60 && feet.every((y) => Math.abs(y - page.foot) < 0.5), JSON.stringify({ words: page.words.length, by, feet }));
    await pg.goto(BASE + "tutorial.html");
    const tut = await pg.evaluate(() => { const shown = [...document.querySelectorAll("#site-nav .ic-tab:not(.ic-tab-home)")].filter((t) => t.offsetParent), unlit = getComputedStyle(document.querySelector('#site-nav [data-tab="support"]')).color; return { shown: shown.map((t) => t.dataset.tab).join(" "), lit: shown.filter((t) => getComputedStyle(t).color !== unlit).map((t) => t.dataset.tab).join(" ") }; });
    const wide = width > 760;
    check(`at ${width}px the top menu ${wide ? "has the Tutorial, lit on its pages" : "has no Tutorial, and Learn is lit on its pages"}`, tut.shown === (wide ? "examples learn tutorial support plugin code" : "examples learn support plugin code") && tut.lit === (wide ? "tutorial" : "learn"), JSON.stringify(tut));
    await ctx.close();
  }
};
const brandChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, ...devices["iPhone 15"] });
  ctx.setDefaultTimeout(HANG);
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage();
  await pg.goto(BASE + "code.html");
  await pg.waitForFunction(() => !!window.sonicPi?.theme && !!document.querySelector("#site-nav .ic-tab-home"), null, { timeout: HANG }).catch(timedOut);
  const mark = await pg.evaluate(() => {
    const t = window.sonicPi.theme, svg = document.querySelector("#site-nav .ic-tab-home svg.logo-icon"), was = t.settings();
    if (!svg || svg.getBoundingClientRect().width === 0) return null;
    // the glyphs' box through their group's transform (a scale and a move), against the tile's
    const tile = svg.querySelector("rect").getBBox(), g = svg.querySelector("g"), m = g.transform.baseVal.consolidate().matrix, b = g.getBBox();
    const off = { x: m.a * (b.x + b.width / 2) + m.e - (tile.x + tile.width / 2), y: m.d * (b.y + b.height / 2) + m.f - (tile.y + tile.height / 2) };
    const low = [];
    for (const { id } of t.schemes()) {
      t.set({ scheme: id, hue: 0 });
      const ratio = t.contrastRatio(t.parseColour(getComputedStyle(g).fill), t.parseColour(getComputedStyle(svg).color));
      if (!(ratio >= 3)) low.push(`${id} ${ratio.toFixed(2)}`);
    }
    t.set(was);
    return { off: { x: +off.x.toFixed(2), y: +off.y.toFixed(2) }, schemes: t.schemes().length, low };
  });
  check("a phone's Home is Sonic Pi's icon, its π and arcs centred on the tile", !!mark && Math.abs(mark.off.x) < 1 && Math.abs(mark.off.y) < 1, JSON.stringify(mark?.off ?? null));
  check("…and drawn at 3:1 or more on it in every colour scheme", !!mark && mark.schemes > 0 && mark.low.length === 0, JSON.stringify(mark));
  const name = await pg.evaluate(() => { const r = (id) => document.getElementById(id).getBoundingClientRect(), bar = r("statusbar"), v = r("status-version"), c = r("status-help"); return { says: document.getElementById("status-version").textContent, right: innerWidth - v.right, foot: innerHeight - bar.bottom, chevron: [c.left, c.right], tall: bar.height }; });
  check("…and the line at the foot of the window says Sonic Pi and its version at its right, its chevron at its left, as a wide page's does", /^Sonic Pi \d/.test(name.says) && name.right >= 0 && name.right < 40 && name.tall > 0 && Math.abs(name.foot) < 1 && name.chevron[0] >= 0 && name.chevron[0] < 40 && name.chevron[1] > name.chevron[0], JSON.stringify(name));
  // the preferences below the code are full size by the divider's up chevron, or dragged to the top, and down again: at
  // the most that could be dragged they had half the screen (Sam, 23 December 2026)
  const prefs = () => pg.evaluate(() => { const r = (s) => document.querySelector(s).getBoundingClientRect(), box = r("#prefs-pane"); return { tall: box.height, room: r("#statusbar").top - r("#toolbar").bottom, foot: r("#statusbar").top - box.bottom, full: document.body.classList.contains("panel-full"), open: document.body.classList.contains("prefs-open") }; });
  const grab = async (y) => { const d = await pg.locator("#drawer-divider").boundingBox(); await pg.mouse.move(200, d.y + d.height / 2); await pg.mouse.down(); await pg.mouse.move(200, (d.y + y) / 2, { steps: 3 }); await pg.mouse.move(200, y, { steps: 3 }); await pg.mouse.up(); await settled(pg); };
  await pg.tap("#btn-prefs"); await settled(pg);
  const first = await prefs();   // full size, until made smaller
  await pg.tap("#divider-grip"); await settled(pg);
  const half = await prefs();
  await pg.tap("#divider-full"); await settled(pg);
  const whole = await prefs();
  await pg.tap("#divider-grip"); await settled(pg);
  const again = await prefs();
  await grab(110);
  const dragged = await prefs();
  await pg.tap("#status-help"); await settled(pg);
  await pg.tap("#btn-prefs"); await settled(pg);
  const kept = await prefs();   // put away and opened again, as it was left
  await grab(400);
  const pulled = await prefs();
  await pg.tap("#status-help"); await settled(pg);
  const gone = await prefs();
  const fills = (p) => p.full && p.open && p.room - p.tall < 24 && Math.abs(p.foot) < 2;
  check("on a phone the preferences open full size, go beside the code and back, by the divider's chevrons and by dragging it to the top, open again at the size they were left, and are put away from the foot",
    fills(first) && half.open && !half.full && fills(whole) && !again.full && again.open && Math.abs(again.tall - half.tall) < 2 && fills(dragged) && fills(kept) && !pulled.full && pulled.open && pulled.tall < dragged.tall - 100 && !gone.open, JSON.stringify({ first, half, whole, again, dragged, kept, pulled, gone }));
  // the docs' list folded into its strip: the page starts clear of it and goes up under its frost, as the code does the toolbar's
  if (await pg.evaluate(() => document.body.dataset.drawer) !== "docs") { await pg.tap("#btn-help"); await pg.locator('#drawer-rail [data-drawer="docs"]').tap(); }
  await pg.locator("#docs-pane button").filter({ hasText: /^samples$/i }).first().tap(); await settled(pg);
  const strip = await pg.evaluate(() => {
    const bar = document.querySelector("#docs-pane .ic-fold-bar"), page = document.querySelector("#docs-pane .docs-content"), r = (e) => e.getBoundingClientRect(), frost = getComputedStyle(bar, "::before");
    return { bar: r(bar).height, over: Math.abs(r(page).top - r(bar).top), clear: r(page.firstElementChild).top - r(bar).bottom, frost: frost.backdropFilter || frost.webkitBackdropFilter };
  });
  check("on a phone the docs start clear of the strip their list folds into, and pass under its frost", strip.bar > 40 && strip.over < 1 && strip.clear >= -1 && strip.clear < 30 && /blur/.test(strip.frost), JSON.stringify(strip));
  await ctx.close();
  await menuStillChecks(browser);
};
// The main scope draws only while it can be seen and has something to show (scope.js start). It drew every frame,
// out of sight and faded out alike: about 6% of the page's main thread at 2x as a beat played (Sam, 14 December
// 2026: "low hanging optimsation fruit"). Out of sight here is its pane hidden (the scope button off: body.no-scope).
// A sound wakes it (main.js onRecord, which the layout checks' scope check goes through with a real sound), and a
// sound's record comes ahead of the sound, so once woken it draws on for loopscope.js SILENT_HOLD_MS before it may
// rest. The engine's output is one made here, a loud sine or silence, so what the scope reads is known; draws are
// counted, not timed, on Playwright's fake clock in a context of its own (its clock holds every page in a context).
const scopeRestChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1440, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
  const pg = await ctx.newPage();
  await pg.goto(BASE + "#app");
  // the engine boots at the first Run (main.js ensureSession): a Run of no code, to be silent
  await pg.waitForFunction(() => !!window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
  await pg.evaluate(() => window.sonicPi.editor.setCode(""));
  await tap(pg, "#btn-run");
  const booted = await pg.waitForFunction(() => !!window.sonicPi.engine && window.sonicPi.scope.engine === window.sonicPi.engine, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
  if (!booted) { check("the main scope's resting: the engine booted", false, "no engine"); await ctx.close(); return; }
  // From here this page runs on the fake clock: no waitForFunction on it (it waits on frames, which the clock holds)
  const t0 = Date.now();
  await pg.clock.install({ time: t0 });
  await pg.clock.pauseAt(t0 + 1000);
  await pg.evaluate(() => {
    const { scope, engine } = window.sonicPi, draw = scope.draw;
    scope.paused = false;   // as Reduce animations leaves it, were it on
    window.__draws = 0;
    scope.draw = function (...args) { window.__draws++; return draw.apply(this, args); };
    // the engine's output as the scope reads it, a block on from the last at each read: a sine at 0.8 while __loud
    let at = 0;
    window.__loud = false;
    engine.getDeviceScope = (slot, frames) => {
      const interleaved = new Float32Array(frames * 2);
      if (window.__loud) for (let i = 0; i < frames; i++) interleaved[2 * i] = interleaved[2 * i + 1] = 0.8 * Math.sin(((at + i) * 2 * Math.PI * 440) / 48000);
      at += 128;
      return { frames, channels: 2, interleaved, writePosition: at };
    };
  });
  const over = async (ms) => {
    await pg.evaluate(() => { window.__draws = 0; });
    await pg.clock.runFor(ms);
    return pg.evaluate(() => ({ draws: window.__draws, sound: document.getElementById("scope-canvas").dataset.sound ?? null }));
  };
  // A rendering step of the page's own: an IntersectionObserver made now is told of the scope's canvas in the next
  // one, after that step's frame callbacks and the scope's own observer (made before it). Stepped a frame at a time
  // until then, giving up at HANG. With `shown`, the scope's pane is hidden or shown first, and the step is the one
  // that sees it so.
  const rendered = async (shown = null) => {
    await pg.evaluate((shown) => {
      window.__seen = null;
      const io = new IntersectionObserver((es) => { window.__seen = es[es.length - 1].isIntersecting; io.disconnect(); });
      if (shown !== null) document.body.classList.toggle("no-scope", !shown);
      io.observe(document.getElementById("scope-canvas"));
    }, shown);
    return !!(await until(async () => (await pg.evaluate((shown) => window.__seen !== null && (shown === null || window.__seen === shown), shown)) || void (await pg.clock.runFor(16))));
  };
  // a frame asked for before the clock was put in comes on the real clock: once that step has run, every frame the
  // scope asks for is the fake clock's
  const stepped = await rendered();
  const silentAtFirst = await over(1000);
  await pg.evaluate(() => { window.__loud = true; window.sonicPi.scope.wake?.(); });
  const loud = await over(500);
  const hid = await rendered(false);
  const hidden = await over(500);
  const reshown = await rendered(true);
  const back = await over(500);
  await pg.evaluate(() => { window.__loud = false; });
  await pg.clock.runFor(4000);   // the sound gone, data-sound "off" (SILENT_HOLD_MS after the trace settles)
  const silentAfter = await over(1000);
  await pg.evaluate(() => window.sonicPi.scope.wake?.());   // a record, its sound not out yet
  const waiting = await over(1000);
  await pg.clock.runFor(1500);
  const restedAgain = await over(1000);
  const drew = (p) => p.draws >= 20, rested = (p) => p.draws === 0;
  check("the main scope draws nothing while silent, faded out (data-sound off), and every frame once woken by a sound",
    stepped && rested(silentAtFirst) && silentAtFirst.sound === "off" && drew(loud) && loud.sound === "on", JSON.stringify({ stepped, silentAtFirst, loud }));
  check("…nothing while its pane is hidden, the sound playing on, and every frame again once it is shown",
    hid && rested(hidden) && reshown && drew(back), JSON.stringify({ hid, hidden, reshown, back }));
  check("…nothing once the sound has gone and its canvas has faded out; woken by a sound's record ahead of the sound, it draws on, silent, then rests again",
    rested(silentAfter) && silentAfter.sound === "off" && drew(waiting) && rested(restedAgain), JSON.stringify({ silentAfter, waiting, restedAgain }));
  await ctx.close();
};
// The Save and Share panel's links in a plugin. Its page's address (sonic-pi://app/ in a real one) is one only the
// plugin can open, so the link it shows and the one in its QR code are sonic-pi.net's, as native's are
// (app/gui/widgets/sharepanel.h LinkBase). Both were the page's own at first: a phone could not open the QR code's
// (Sam, 14 December 2026). The QR code is read off the page by jsQR, as a phone's camera would read it.
const pluginShareChecks = async (browser) => {
  const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1440, height: 900 } });
  ctx.setDefaultTimeout(HANG);
  await asPlugin(ctx, "");
  const pg = await ctx.newPage();
  await pg.goto(BASE + "code.html");
  await pg.waitForFunction(() => !!window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
  const shared = "live_loop :pocket do\n  play 67\n  sleep 0.5\nend\n";
  await pg.evaluate((c) => window.sonicPi.editor.setCode(c), shared);
  await pg.click("#btn-share");
  await pg.click("#link-menu .sm-act[data-act=show]");
  const shown = await pg.waitForSelector("#link-menu .sm-url").then((f) => f.inputValue(), (e) => { timedOut(e); return null; });
  await pg.click("#link-menu .sm-act[data-act=qr]");
  const pixels = await pg.waitForSelector("canvas.sm-qr").then(() => pg.evaluate(() => {
    const c = document.querySelector("canvas.sm-qr"), d = c.getContext("2d").getImageData(0, 0, c.width, c.height);
    return { w: c.width, h: c.height, data: Array.from(d.data) };
  }), (e) => { timedOut(e); return null; });
  const scanned = pixels && jsQR(Uint8ClampedArray.from(pixels.data), pixels.w, pixels.h)?.data;
  const opens = (url) => { try { return url.startsWith("https://sonic-pi.net/code.html#code=") && decodeCode(url) === shared; } catch { return false; } };
  check("in a plugin, Show link's link is sonic-pi.net's, and opens the buffer's code", opens(shown), String(shown).slice(0, 80));
  check("…and so is the link in its QR code", opens(scanned), String(scanned).slice(0, 80));
  await ctx.close();
};
const cardChecks = async (browser) => {
  const { ctx, pg, errors } = await appPage(browser, { ...devices["iPhone 15"] });
  await openPane(pg, "docs");
  await pg.waitForFunction(() => window.sonicPi.docs(), null, { timeout: HANG });
  const faceLook = (on = pg, place = "#docs-pane") => on.evaluate((place) => {
    const face = document.querySelector(".pg-card.qs-max .pg-face") ?? document.querySelector(`${place} .pg-face`), card = face.getBoundingClientRect(), shown = (e) => { const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; };
    const out = (sel) => [...face.querySelectorAll(sel)].filter(shown).filter((e) => { const r = e.getBoundingClientRect(); return r.left < card.left - 1 || r.right > card.right + 1; }).map((e) => e.className.split(" ")[0]);
    const dials = [...face.querySelectorAll(".dial")].filter(shown), row = (sel) => { const e = [...face.querySelectorAll(sel)].find(shown); const r = e?.getBoundingClientRect(); return r ? { top: r.top, bottom: r.bottom, left: r.left, right: r.right } : null; };
    const view = face.closest(".qs-card")?.querySelector(".qs-card-maximize");
    return { basic: face.classList.contains("basic"), w: card.width, outside: out(".dial, .pg-region, .pg-universal, .pg-group, .pg-inputs, .pg-fx-on, .pg-keys, .pg-piano"),
      cut: dials.filter((d) => { const l = d.querySelector(".dial-label"); return l && l.scrollWidth > l.clientWidth + 1; }).map((d) => d.querySelector(".dial-label").textContent),
      cutNames: [...face.querySelectorAll(".pg-group-name, .pg-module-name")].filter(shown).filter((n) => n.scrollWidth > n.clientWidth + 1).map((n) => n.textContent),
      inRing: dials.filter((d) => { const v = d.querySelector(".dial-val")?.getBoundingClientRect(), ring = d.querySelector("svg")?.getBoundingClientRect(); return v && ring && v.height > 0 && v.top < ring.bottom - 1; }).length, dials: dials.length,
      ring: dials[0] ? dials[0].querySelector("svg").getBoundingClientRect().width : 0,
      keyBar: [...face.querySelectorAll(".pg-keys")].some(shown) ? { octaves: [...face.querySelectorAll(".pg-octave .zoom-btn")].filter(shown).map((b) => { const r = b.getBoundingClientRect(); return { says: b.getAttribute("aria-label"), mid: r.left + r.width / 2, top: r.top, bottom: r.bottom }; }), size: row(".pg-size"), keys: row(".pg-piano") } : null,
      inRow: row(".pg-region-in"), own: row(".pg-region-spare, .pg-region-core"), outRow: row(".pg-universal"), padL: parseFloat(getComputedStyle(face).paddingLeft),
      view: view && { says: view.getAttribute("aria-label"), pressed: view.getAttribute("aria-pressed"), screen: face.closest(".qs-card").classList.contains("qs-max-screen") } };
  }, place);
  const whole = (f) => f.outside.length === 0 && f.cut.length === 0 && f.cutNames.length === 0 && f.inRing === 0 && f.dials > 0 && f.ring >= 38;
  const faces = {};
  for (const [section, key] of [["synths", "bass_foundation"], ["synths", "rhodey"], ["synths", "noise"], ["fx", "echo"], ["fx", "bitcrusher"], ["fx", "autotuner"]]) {
    await pg.evaluate(([section, key]) => window.sonicPi.docs().show(section, key), [section, key]);
    await pg.waitForSelector("#docs-pane .pg-face .dial", { timeout: HANG }).catch(timedOut);
    await settled(pg);
    faces[key] = await faceLook();
  }
  // the home page's synth is the same card, in the page's own styles
  const home = await ctx.newPage();
  home.on("pageerror", (e) => errors.push(String(e)));
  await home.goto(BASE + "index.html", { waitUntil: "load" });
  await home.waitForSelector(".home-synth.live .pg-piano .sp-key", { timeout: HANG }).catch(timedOut);
  await settled(home);
  faces["the home page's"] = await faceLook(home, ".home-synth");   // (the docs pane is open on this page too)
  // the plugin page's pluck is wrapped in the with_fx given in data-through
  await home.goto(BASE + "plugin.html", { waitUntil: "load" });
  await home.waitForSelector(".home-synth.live .pg-piano .sp-key", { timeout: HANG }).catch(timedOut);
  await settled(home);
  faces["the plugin page's"] = await faceLook(home, ".home-synth");
  const inReverb = await home.evaluate(() => document.querySelector(".home-synth .qs-card-body")?.innerText.trim());
  check("the plugin page's pluck shows its reverb in the card's code", inReverb === "with_fx :reverb, room: 1 do\n  use_synth :pluck\n  play 52\nend", JSON.stringify(inReverb));
  await home.close();
  check("a phone, an instrument's Basic face: nothing hangs out of the card, every dial's name is whole and its number is under its ring, the rings a thumb's size",
    Object.values(faces).every((f) => f.basic && whole(f)), JSON.stringify(Object.fromEntries(Object.entries(faces).map(([k, f]) => [k, { outside: f.outside, cut: f.cut, cutNames: f.cutNames, inRing: f.inRing, dials: f.dials, ring: f.ring }]))));
  // The rows of a Basic face, the same on every card: In across it, on an FX's; one row of knobs, its own and Out's,
  // one height, filling the card (the widest names are Rhodey's); the keys' own controls in a row over the keys, − at
  // their low end, the keyboard size switch between, + at their high end
  const oneRow = (f) => !!f.own && !!f.outRow && near(f.own.top, f.outRow.top, 2) && near(f.own.bottom, f.outRow.bottom, 2) && f.own.right <= f.outRow.left && f.outRow.right - f.own.left >= f.w - 2 * f.padL - 2;
  const inAcross = (f) => !!f.inRow && f.inRow.right - f.inRow.left >= f.w - 2 * f.padL - 2 && f.inRow.bottom <= f.own.top + 1;
  check("a phone, an instrument's Basic face is one row of knobs, its own and Out's at one height, filling the card, with an FX's In across the card above it",
    Object.values(faces).every(oneRow) && ["echo", "bitcrusher", "autotuner"].every((k) => inAcross(faces[k])), JSON.stringify(Object.fromEntries(Object.entries(faces).map(([k, f]) => [k, { w: f.w, inRow: f.inRow, own: f.own, outRow: f.outRow }]))));
  const barOver = ({ keyBar: b, outRow }) => {
    if (b?.octaves.length !== 2 || !b.size || !b.keys) return false;
    const [down, up] = b.octaves, key = (b.keys.right - b.keys.left) / 8;   // eight white keys: an octave and its top note
    return down.says === "Octave down" && up.says === "Octave up" && near(down.top, up.top, 1) && down.mid < b.keys.left + key && up.mid > b.keys.right - key && near((b.size.left + b.size.right) / 2, (down.mid + up.mid) / 2, 4)
      && down.top >= outRow.bottom && b.size.top >= outRow.bottom && Math.max(down.bottom, b.size.bottom) <= b.keys.top + 1;
  };
  const keyed = ["bass_foundation", "rhodey", "noise", "autotuner", "the home page's"];
  check("a phone, the keys of a synth's card and an FX's have the same controls in the same places: between the knobs and the keys, octave down over the low end, the keyboard size in the middle, octave up over the high end",
    keyed.every((k) => barOver(faces[k])) && faces.echo.keyBar === null, JSON.stringify(Object.fromEntries(keyed.map((k) => [k, faces[k].keyBar]))));
  // Maximise: Basic in its place, All as a screen of its own, and back
  await pg.evaluate(() => window.sonicPi.docs().show("fx", "echo"));
  await settled(pg);
  const basic = await faceLook();
  await pg.evaluate(() => document.querySelector("#docs-pane .pg-card .qs-card-maximize").click());
  await pg.waitForSelector(".pg-face.fullscreen", { timeout: HANG }).catch(timedOut);
  await settled(pg);
  const all = await faceLook();
  check("a phone, a card's faces: Basic in its place, and Maximise makes it the screen with All its dials", basic.basic && basic.view?.says === "Maximise" && basic.view.pressed === "false" && !all.basic && all.view?.says === "Minimise" && all.view.pressed === "true" && all.view.screen, JSON.stringify({ basic: basic.view, all: all.view }));
  check("a phone, an FX's All face: nothing hangs out of the screen, every group's and dial's name is whole, each number under its ring, and In runs across the top",
    whole(all) && !!all.inRow && all.inRow.right - all.inRow.left >= all.w - 2 * all.padL - 2, JSON.stringify({ outside: all.outside, cut: all.cut, cutNames: all.cutNames, inRing: all.inRing, dials: all.dials, w: all.w, inRow: all.inRow }));
  await pg.evaluate(() => document.querySelector(".pg-card.qs-max .qs-card-maximize").click());
  await settled(pg);
  const back = await pg.evaluate(() => ({ max: document.querySelectorAll(".qs-max").length, basic: document.querySelector("#docs-pane .pg-face")?.classList.contains("basic"), page: document.documentElement.classList.contains("qs-max-open") }));
  check("a phone, a maximised card: Minimise puts it back in its place, Basic", back.max === 0 && back.basic === true && !back.page, JSON.stringify(back));
  check("a phone, the cards: no uncaught errors on the page", errors.length === 0, errors.slice(0, 3).join(" | "));
  await ctx.close();
};
for (const [name, engineType] of [["chromium", chromium], ["webkit", webkit]].filter(([n]) => ENGINES.includes(n))) {
  engine = name;
  // Chromium wants telling that a page may make a sound unasked; WebKit has no such switch
  const browser = quiet(await engineType.launch(name === "chromium" ? { args: ["--autoplay-policy=no-user-gesture-required", "--mute-audio"] } : {}));
  // Silent: Chromium has --mute-audio, WebKit nothing like it, so there every page's way to the speakers goes through
  // a gain of 0 instead. The checks listen before it (the engine's own node, an analyser on it), so they hear it all.
  if (name === "webkit") {
    const mute = () => {
      const connect = AudioNode.prototype.connect, silent = new WeakMap();
      AudioNode.prototype.connect = function (to, ...rest) {
        // an output, whichever page's context it is: a framed page plays on its framer's (a showcase out loud)
        if (!to || to !== to.context?.destination) return connect.call(this, to, ...rest);
        let g = silent.get(to);
        if (!g) { g = to.context.createGain(); g.gain.value = 0; connect.call(g, to); silent.set(to, g); }
        return connect.call(this, g, ...rest);
      };
    };
    const newContext = browser.newContext.bind(browser), newPage = browser.newPage.bind(browser);
    browser.newContext = async (...a) => { const c = await newContext(...a); await c.addInitScript(mute); return c; };
    browser.newPage = async (...a) => { const p = await newPage(...a); await p.context().addInitScript(mute); return p; };
  }
  try {
    if (ONLY === "record") { await recordChecks(browser); continue; }   // Record runs the code when nothing is playing
    if (ONLY === "history") { await historyChecks(browser); continue; }   // the plugin's changelog in About
    if (ONLY === "fonts") { await fontChecks(browser); continue; }   // each font the page's once
    if (ONLY === "window") { await windowChecks(browser); continue; }   // the end of home's
    if (ONLY === "home") { await homeChecks(browser); await heroScopeChecks(browser); await firstPaintChecks(browser); await studioChecks(browser); await headlineChecks(browser); await homeDemoChecks(browser); await windowChecks(browser); continue; }   // the home page's three cards, and its demo on a phone
    if (ONLY === "prefs") { await prefsChecks(browser); await warpRowChecks(browser); continue; }   // the preferences' tabs
    if (ONLY === "language") { await languageChecks(browser); continue; }   // the page in a person's language
    if (ONLY === "learn") { await learnChecks(browser); continue; }   // the Learn page's ways in
    if (ONLY === "flashes") { await flashLeftChecks(browser); continue; }   // a lit shape no longer drawn has nothing left animating
    if (ONLY === "height") { await pageHeightChecks(browser); continue; }   // a keyboard gone, its room still counted
    if (ONLY === "layout") { await layoutChecks(browser); continue; }
    if (ONLY === "indent") { await indentChecks(browser); continue; }   // end lined up with its block as it is typed
    if (ONLY === "completion") { await completionChecks(browser); continue; }   // the completion popup's looks and place, on a fake clock
    if (ONLY === "panes") { await paneChecks(browser); continue; }
    if (ONLY === "refused") { await sampleRefusedChecks(browser); continue; }   // a full sample memory: the load refused, and said
    if (ONLY === "growth") { await growthChecks(browser); continue; }   // DOM element count after filling the logs
    if (ONLY === "logs") { await logScrollChecks(browser); await logFormChecks(browser); continue; }   // the logs and the cues scrolled back, then to their end
    if (ONLY === "docs") { await docsChecks(browser); await insertDragChecks(browser); continue; }
    if (ONLY === "cards") { await cardChecks(browser); continue; }
    if (ONLY === "server") { await lostServerChecks(browser); await partLoadedChecks(browser); continue; }
    if (ONLY === "reopen") { await reopenChecks(browser); continue; }
    if (ONLY === "opening") { await openingChecks(browser); continue; }   // the plugin page's preview, beside its words and below them
    if (ONLY === "corner") { await cornerChecks(browser); continue; }
    if (ONLY === "tempo") { await hostTempoChecks(browser); continue; }
    if (ONLY === "bar") { await bufferBarChecks(browser); continue; }   // the buffers' and the metronome's bar, on the web and in a plugin
    if (ONLY === "share") { await pluginShareChecks(browser); continue; }
    if (ONLY === "hint") { await helpHintChecks(browser); continue; }
    if (ONLY === "brand") { await brandChecks(browser); continue; }
    if (ONLY === "scope") { await scopeRestChecks(browser); continue; }
    // ── the app ──
    const page = await browser.newPage({ ...HTTPS, viewport: { width: 1400, height: 900 } });
    page.setDefaultTimeout(HANG);   // its clicks, gotos and locators wait on the one hang guard
    if (CPU_THROTTLE > 1 && name === "chromium") {
      const cdp = await page.context().newCDPSession(page);
      await cdp.send("Emulation.setCPUThrottlingRate", { rate: CPU_THROTTLE });
    }
    const pageErrors = [];
    page.on("pageerror", (e) => pageErrors.push(e.message));
    // where each synthdef is fetched from: the engine loads them in a worker, so this watches the whole context
    // rather than the page's own resource timings, which Chromium leaves those out of
    const defURLs = [], defBodies = [];
    page.context().on("request", (r) => { if (r.url().includes(".scsyndef")) defURLs.push(new URL(r.url()).pathname); });
    // and where the piano's sample table comes from, whenever it is asked for (the piano check, below)
    const pianoFrom = [];
    page.context().on("request", (r) => { if (/piano[-_]wavetable/.test(r.url())) pianoFrom.push(new URL(r.url()).pathname); });
    // and what came back: Sonic Pi's own build of each, byte for byte, whether from beside the app or the CDN
    page.context().on("response", (r) => { if (r.url().includes(".scsyndef") && r.ok()) defBodies.push(r.body().then((b) => ({ file: new URL(r.url()).pathname.split("/").pop(), b }), () => null)); });
    // a clean slate before app.js runs, rather than a load-clear-reload: the reload cancels the first load's own
    // requests, and WebKit calls the runtime's module worker going with them an uncaught error
    // (and the first visit's pointer to Help already seen: it floats over the panel the checks click in; the phone
    // page below checks it)
    await page.addInitScript(() => { try { localStorage.clear(); localStorage.setItem("sp-help-seen", "true"); localStorage.setItem("sp-flight", "true"); } catch {} });   // the recorder on: the checks read it (it is off by default)
    await page.goto(BASE + "#app");   // the site lands over the editor; the checks are the editor's
    await page.waitForFunction(() => /ready|Error/.test(document.getElementById("status-engine").textContent), null, { timeout: HANG });
    // the runtime says its version as it loads, in the Runtime log (main.js loadRuntime; the status line only says it
    // is ready). Waited for: it loads beside the engine, and may finish after the engine says it is ready. Read from
    // the page's logs, kept from its start whether or not the Logs pane is open
    const runtimeSaid = await page.waitForFunction(() => window.sonicPi.logs.recent("Runtime", 200).find((l) => /mruby runtime \S+ loaded/.test(l)) ?? false, null, { timeout: HANG })
      .then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
    check("the runtime loads in the page and says its version in the Runtime log", !!runtimeSaid, String(runtimeSaid));
    // Check the status line and About show the major of package.json's version, About the build's name with the version
    // in full (web-v6.0.0), and the date and commit the build was made from (any commit: a build is not remade for
    // every commit), and that the served HTML already has the status line before any script runs
    {
      const shown = await page.evaluate(() => ({
        status: document.getElementById("status-version")?.textContent ?? null,
        language: document.getElementById("about-v-language")?.textContent ?? null,
        build: document.getElementById("about-v-build")?.textContent ?? null,
        target: document.getElementById("about-v-target")?.textContent ?? null,
      }));
      const want = { status: versionLine(WEB_VERSION), language: sonicPiVersion(WEB_VERSION), build: buildName(WEB_VERSION) };
      check("status line and About show the web's version, its name and the build's commit",
        shown.status === want.status && shown.language === want.language && shown.build === want.build && want.build !== "" && /^Web \d{4}-\d\d-\d\d [0-9a-f]{7,}$/.test(shown.target ?? ""),
        `shown ${JSON.stringify(shown)}, want ${JSON.stringify(want)} and a target of "Web <date> <commit>"`);
      const served = await (await page.request.get(BASE + "index.html")).text();
      const line = /<span id="status-version"[^>]*>([^<]*)</.exec(served)?.[1];
      check("served HTML has the same status line before any script runs", line === want.status, `served "${line}"`);
    }
    const setCode = (code) => page.evaluate((c) => window.sonicPi.editor.setCode(c), code);
    // the log's lines are in its shadow root (app/src/shadow.js): the box's own text is only its placeholder's
    const logText = () => page.evaluate(() => document.getElementById("log").shadowRoot.textContent);
    // the shadow roots' copy of app.css is its rules read back (app/src/shadow.js), and a rule that comes back without
    // some of what it says (a shorthand with a var() in it, then a longhand of it in the same rule) is missed in them
    const lostCss = await page.evaluate(() => {
      const own = [...document.styleSheets].find((s) => /\/app\.css(\?|$)/.test(s.href ?? ""));
      const text = [...own.cssRules].map((r) => r.cssText).join("\n");
      return [...text.matchAll(/([^{}]*)\{[^{}]*?([\w-]+):\s*;/g)].map((m) => `${m[1].trim()} (${m[2]})`);
    });
    check("app.css reads back whole, so the editor's and the panes' shadow roots have all of it", lostCss.length === 0, lostCss.join(", "));
    // as native: Help opens the help pane, and its rail picks cards, docs or threads
    const openPane = async (name) => {
      if (!(await page.evaluate(() => document.body.dataset.drawer))) await page.click("#btn-help");
      if ((await page.evaluate(() => document.body.dataset.drawer)) !== name) await page.click(`#drawer-rail button[data-drawer='${name}']`);   // a pane already open stays so (its rail button would shut it)
    };
    const caretToEnd = () => page.evaluate(() => { const v = window.sonicPi.editor.view; v.focus(); v.dispatch({ selection: { anchor: v.state.doc.length } }); });

    await footFloats(page, "desktop");

    // highlighting: native's lexer keys. A cleared buffer has none of them in it, so the code is put there first
    await setCode("live_loop :beat do    # a comment\n  sample :bd_haus, amp: 2\n  sleep 1\nend");
    await page.waitForSelector("#editor-mount .cm-content .sp-keyword", { timeout: HANG });   // the buffer's, in its shadow root: not a card's
    const colours = await page.evaluate(() => {
      const get = (sel) => getComputedStyle(window.sonicPi.editor.view.root.querySelector(sel)).color;   // in the editor's shadow root
      return { keyword: get(".cm-content .sp-keyword"), symbol: get(".cm-content .sp-symbol"), number: get(".cm-content .sp-number"), comment: get(".cm-content .sp-comment") };
    });
    check("the editor highlights with the theme's lexer colours", new Set(Object.values(colours)).size === 4, JSON.stringify(colours));

    // autocomplete, as native offers it
    await setCode("");
    await caretToEnd();
    await page.keyboard.type("sample ");
    await page.waitForSelector(".cm-tooltip-autocomplete li", { timeout: HANG }).catch(timedOut);
    const sampleRows = await page.locator(".cm-tooltip-autocomplete li").allTextContents();
    check("after sample the popup offers samples", sampleRows.some((t) => t.startsWith(":bd_haus")), `${sampleRows.length} rows`);
    // each step waits for what it expects, not a while: CodeMirror opens the popup on a timer after a key, which a
    // busy moment in the page (a load landing) holds back, and a fixed 200 ms read nothing then. A wrong answer never
    // shows, and the read after the wait says what did. Not a popup kept up, greyed, while the list for the latest key
    // is still being worked out (CodeMirror's cm-tooltip-autocomplete-disabled): its rows are the keys before's
    const popupShows = (pattern, { first = false } = {}) => page.waitForFunction(({ pattern, first }) => {
      const tip = window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete");
      if (!tip || tip.classList.contains("cm-tooltip-autocomplete-disabled")) return false;
      const rows = [...tip.querySelectorAll("li")].map((li) => li.textContent);
      return (first ? rows.slice(0, 1) : rows).some((t) => new RegExp(pattern).test(t));
    }, { pattern, first }, { timeout: HANG }).catch(timedOut);
    // Tab takes the chosen row into the code, but CodeMirror takes none in a list's first 75 ms, and the editor then
    // tries again a moment later (editor.js Tab): what comes next waits for the row to be in the code, so it is not
    // typed in first
    const tabbedIn = (pattern) => page.waitForFunction((pattern) => new RegExp(pattern).test(window.sonicPi.editor.getCode()), pattern, { timeout: HANG }).catch(timedOut);
    await page.keyboard.type("amb_dr");
    await popupShows("^:ambi_drone", { first: true });
    const fuzzy = await page.locator(".cm-tooltip-autocomplete li").first().textContent();
    check("the popup ranks fuzzily, as native does", fuzzy.startsWith(":ambi_drone"), fuzzy);
    await page.keyboard.press("Tab");
    await tabbedIn("^sample :ambi_drone\\w*$");
    await page.keyboard.type(", ");
    await popupShows("^rate:");
    const optRows = await page.locator(".cm-tooltip-autocomplete li").allTextContents();
    check("after a sample and a comma the popup offers sample opts", optRows.some((t) => t.startsWith("rate:")), `${optRows.length} rows`);
    await page.keyboard.type("amp");
    await popupShows("^amp:", { first: true });
    await page.keyboard.press("Tab");
    await tabbedIn(", amp: $");
    await popupShows("^\\d", { first: true });
    const range = await page.locator(".cm-tooltip-autocomplete li").first().textContent().catch(() => "");
    const rangeCode = await page.evaluate(() => window.sonicPi.editor.getCode());
    check("a ranged opt offers its default", /^\d/.test(range), `${range} · buffer: ${JSON.stringify(rangeCode)}`);
    await page.keyboard.press("Tab");
    await tabbedIn(", amp: [\\d.]+$");
    await page.waitForSelector(".sp-slider", { timeout: HANG }).catch(timedOut);
    const slider = page.locator(".sp-slider input");
    const hasSlider = await slider.count();
    let slid = "";
    if (hasSlider) {
      await slider.evaluate((i) => { i.value = i.max; i.dispatchEvent(new Event("input", { bubbles: true })); });
      slid = await page.evaluate(() => window.sonicPi.editor.getCode());
    }
    check("the slider over a ranged value edits the buffer", hasSlider && /amp: 4\b/.test(slid), slid);
    // Escape and Ctrl-G put it away, and it stays away while the caret stays on that value
    await page.evaluate(() => window.sonicPi.editor.view.focus());
    await page.keyboard.press("Escape");
    await page.waitForFunction(() => !window.sonicPi.editor.view.root.querySelector(".sp-slider"), null, { timeout: HANG }).catch(timedOut);
    const gone = await page.evaluate(() => !window.sonicPi.editor.view.root.querySelector(".sp-slider"));
    // whether the slider comes back is settled in the change that moves the caret (completion/cm.js sliderField), its
    // popup made, or not, in that same update: looked at once the caret has moved
    const head = await page.evaluate(() => window.sonicPi.editor.view.state.selection.main.head);
    await page.keyboard.press("ArrowLeft");
    await page.waitForFunction((head) => window.sonicPi.editor.view.state.selection.main.head !== head, head, { timeout: HANG }).catch(timedOut);
    const stays = await page.evaluate(() => !window.sonicPi.editor.view.root.querySelector(".sp-slider"));
    check("Escape puts the value's slider away, and it stays away on that value", hasSlider && gone && stays, `${gone} ${stays}`);
    // Return after `end` starts a new line. `end` is a complete word, as native has it (SonicPiScintilla::updateCompletion,
    // kRubyKeywords), so no list opens on it. Before, the list matched the letters inside osc_send and Return took it.
    // CodeMirror works out whether a list opens a moment after the last key (its typing delay), the completion
    // "pending" from the key's own change until then: Return is pressed once it no longer is, so a list that wrongly
    // opened would be up by then.
    await setCode("");
    await caretToEnd();
    await page.keyboard.type("end");
    await page.waitForFunction(() => { const ed = window.sonicPi.editor; return ed.getCode() === "end" && ed.completionStatus() !== "pending"; }, null, { timeout: HANG }).catch(timedOut);
    const listOnEnd = await page.evaluate(() => !!window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete"));
    await page.keyboard.press("Enter");
    const afterEnd = await page.evaluate(() => window.sonicPi.editor.getCode());
    check("Return after end starts a new line rather than completing it to osc_send", !listOnEnd && afterEnd.startsWith("end\n") && !afterEnd.includes("osc_send"), JSON.stringify({ listOnEnd, afterEnd }));
    // A word taken in front of other text keeps that text: `sam|foo` and a function's name give the name and then foo,
    // the caret between them, as v4's editor did. v5 took foo away with it (completion/context.js keepsRestOfWord)
    await setCode("foo");
    await page.evaluate(() => { const v = window.sonicPi.editor.view; v.focus(); v.dispatch({ selection: { anchor: 0 } }); });
    await page.keyboard.type("sam");
    await popupShows("^sample", { first: true });
    await page.keyboard.press("Tab");
    await tabbedIn("^sample\\w*foo$");
    const keptRest = await page.evaluate(() => { const ed = window.sonicPi.editor; return { code: ed.getCode(), caret: ed.view.state.selection.main.head }; });
    check("a word taken in front of other text keeps that text, the caret between them", /^sample\w*foo$/.test(keptRest.code) && keptRest.caret === keptRest.code.length - 3, JSON.stringify(keptRest));
    await setCode("use_synth :prophet\nplay 60, ");
    await caretToEnd();
    await page.keyboard.type("res");
    await popupShows("^res:");   // a list worked out for "res", so the arrows below move in it (completion/cm.js moveCompletion: an active list only)
    const synthOpts = await page.locator(".cm-tooltip-autocomplete li").allTextContents();
    check("play offers the current synth's opts", synthOpts.some((t) => t.startsWith("res:")), `${synthOpts.length} rows`);
    // a screen reader, as native: the list is not in the accessibility tree (the code keeps the reader), and each
    // move says the row, its kind, summary and place, and nothing at the list's ends
    await page.evaluate(() => { window.__said = []; new MutationObserver((ms) => ms.forEach((m) => m.addedNodes.forEach((n) => { if (n.parentElement?.closest?.("[aria-live=assertive]")) window.__said.push(n.textContent); }))).observe(document.body, { childList: true, subtree: true }); });
    await page.keyboard.press("ArrowUp");
    await page.keyboard.press("ArrowDown");
    await page.waitForFunction(() => (window.__said ?? []).length >= 1, null, { timeout: HANG }).catch(timedOut);
    const speech = await page.evaluate(() => ({ said: window.__said, hidden: window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete")?.getAttribute("aria-hidden"), combobox: window.sonicPi.editor.view.contentDOM.hasAttribute("aria-activedescendant") }));
    check("the completion list speaks each move (name, kind, summary, place), silent at its ends, out of the accessibility tree",
      speech.said.length === 1 && / 2 of \d+$/.test(speech.said[0]) && speech.said[0].split(", ").length >= 3 && speech.hidden === "true" && !speech.combobox, JSON.stringify(speech));
    await page.keyboard.press("Escape");
    await setCode("");
    await caretToEnd();
    await page.keyboard.type("play ");
    // a list that is all notes gets native's NotePiano: one keyboard under the rows, in the popup itself, not in a row's detail pane
    await page.waitForSelector(".cm-tooltip-autocomplete .sp-cpiano .sp-piano", { timeout: HANG }).catch(timedOut);
    check("play offers notes with a piano", (await page.locator(".cm-tooltip-autocomplete .sp-cpiano .sp-piano").count()) === 1);
    // and the chosen note has docs of its own: written on the grand staff (both staves, both clefs, the note), its
    // frequency (A4 440 Hz) and a wave, its key lit on a piano's 88; the keyboard to play it still the list's alone
    await page.waitForSelector(".cm-tooltip-autocomplete .cm-completionInfo .sp-staff", { state: "attached", timeout: HANG }).catch(timedOut);
    const noteDocs = await page.evaluate(() => {
      const tip = window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete"), info = tip?.querySelector(".cm-completionInfo");
      const row = tip?.querySelector("li[aria-selected]"), num = Number(/\b(\d+)\b/.exec(row?.textContent ?? "")?.[1]);
      return { num, lines: info?.querySelectorAll(".sp-staff .sp-staff-line:not(.sp-staff-ledger)").length ?? 0, clefs: info?.querySelectorAll(".sp-staff-clef").length ?? 0, notes: info?.querySelectorAll(".sp-staff-note").length ?? 0,
        hz: info?.querySelector(".sp-hz-says b")?.textContent ?? null, wave: !!info?.querySelector(".sp-hz-wave path"), keys: info?.querySelectorAll(".sp-range-key").length ?? 0, lit: info?.querySelectorAll(".sp-range-key.lit").length ?? 0,
        pianos: tip?.querySelectorAll(".sp-piano").length ?? 0 };
    });
    check("the chosen note's docs: the note on the grand staff, its frequency and a wave, its key on a piano's 88, and still one keyboard to play",
      noteDocs.num >= 0 && noteDocs.lines === 11 && noteDocs.clefs === 2 && noteDocs.notes >= 1 && noteDocs.hz === (440 * 2 ** ((noteDocs.num - 69) / 12)).toFixed(2) && noteDocs.wave && noteDocs.keys === 88 && noteDocs.lit === (noteDocs.num >= 21 && noteDocs.num <= 108 ? 1 : 0) && noteDocs.pianos === 1,
      JSON.stringify(noteDocs));
    await page.keyboard.press("Escape");
    // a number typed: the notes whose number begins with it, low to high (not 45, 65 or :c5, which have a 5 elsewhere)
    await setCode("");
    await caretToEnd();
    await page.keyboard.type("play 5");
    await page.waitForFunction(() => window.sonicPi.editor.view.root.querySelectorAll(".cm-tooltip-autocomplete li").length > 0, null, { timeout: HANG }).catch(timedOut);
    const fives = await page.evaluate(() => [...window.sonicPi.editor.view.root.querySelectorAll(".cm-tooltip-autocomplete li")].map((li) => Number(/\d+/.exec(li.textContent)?.[0])));
    check("a number typed where a note goes offers the notes it begins, in pitch order", JSON.stringify(fives) === JSON.stringify([50, 51, 52, 53, 54, 55, 56, 57, 58, 59]), JSON.stringify(fives));
    await page.keyboard.press("Escape");

    // Run, live loops, redefinition, errors, Stop
    await setCode("live_loop :kick do\n  sample :bd_haus\n  sleep 0.5\nend\nlive_loop :hat do\n  sample :drum_cymbal_closed\n  sleep 0.25\nend");
    await page.click("#btn-run");
    // Wait for start-up to finish before stillness() below: both loops listed in the status bar, body.sounding set,
    // both loop scopes painted once (data-painted), and the main scope marked as having sound (loopscope.js sayHeard:
    // data-sound set once as the sound starts, and kept while the loops play).
    await page.waitForFunction(() => { const t = document.getElementById("status-jobs").title; return /:kick/.test(t) && /:hat/.test(t) && document.body.classList.contains("sounding")
      && document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-loop-scope[data-painted]").length >= 2
      && document.getElementById("scope-canvas")?.dataset.sound === "on"; }, null, { timeout: HANG }).catch(timedOut);
    const jobs = await page.locator("#status-jobs").getAttribute("title");
    check("Run plays both live loops", /:kick/.test(jobs) && /:hat/.test(jobs), jobs);
    // every refusal from scsynth from here on, in its own words, for the check that there are none (all session long)
    await page.evaluate(() => { window.__refused = []; window.sonicPi.engine.on?.("in", (m) => { if (m?.[0] === "/fail") window.__refused.push({ at: Date.now(), said: m.map(String).join(" ").slice(0, 200) }); }); });
    // The page stays still as a program plays (stillness, above): what changes as it plays is in shadow roots
    // (app/src/shadow.js), or drawn on a canvas, or said only as it changes. Here the editor, the log and the cues;
    // below, the Threads pane open, a docs card, a quickstart card, a site page's card and the phone's page.
    const heard = await stillness(page);
    check("the page stays still as a program plays: a page-wide watcher (an ad blocker's) hears nothing", still(heard), JSON.stringify(heard));
    // and the editor's code stays still, as it plays and as Run is pressed again: its flashes are painted over its text
    // watched from before two sounds play, through Run pressed again, until the run has sent SOUNDS more
    const heardCode = await codeStillness(page, async () => { await played(page, 2); await page.click("#btn-run"); });
    check("the editor's code stays still as a program plays and as Run is pressed again (on iOS, an element appearing in it under a tap takes the tap's click)", still(heardCode), JSON.stringify(heardCode));
    const runs = await page.locator("#status-jobs").textContent();
    check("the status bar says the runs going as their ids alone", /^\[\d+(, \d+)*\]$/.test(runs), runs);
    // each loop's line once, with a count for its repeats (main.js putBlock)
    const logged = await page.waitForFunction(() => {
      const log = document.getElementById("log").shadowRoot, lines = [...log.querySelectorAll(".log-line")].map((l) => l.textContent);
      return ["bd_haus", "drum_cymbal_closed"].every((name) => lines.some((l) => l.includes(name))) && !!log.querySelector(".log-count");
    }, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    check("the log shows what played: each loop's sample, and how many times a line has come round", logged);
    // the main scope draws what the engine sent to the audio output (its device scope, which a plugin's page reads
    // too): the kick and the hats as they play, not a flat line. Waited for in the scope's copy of the output (scope.js
    // read), not looked for over so many frames: the output is the real-time engine's, so how soon it shows is not
    // checked, only that it does
    const scopeLevel = await page.waitForFunction(() => {
      const { L, R } = window.sonicPi.scope;
      let peak = 0;
      for (let i = 0; L && i < L.length; i++) peak = Math.max(peak, Math.abs(L[i]), Math.abs(R[i]));
      return peak > 0.01 && { peak: Math.round(peak * 1000) / 1000 };
    }, null, { polling: "raf", timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return { peak: 0, hung: true }; });
    check("the main scope draws what is playing, read from the engine's output", scopeLevel.peak > 0.01, JSON.stringify(scopeLevel));
    const audio = await page.evaluate(() => ({ sent: window.sonicPi.session.bridge.sent, failures: window.sonicPi.session.failures }));
    check("sounds reach the engine as the runtime's own OSC, and scsynth refuses none", audio.sent > 3 && audio.failures === 0, JSON.stringify(audio));
    // the pool every node is made from is the 64 MB the page boots the engine with (web/sonic_pi.js bootEngine), not
    // SuperSonic's own 8 MB, which a reverb around each note of a fast line fills in eight seconds
    const pool = await page.evaluate((hang) => new Promise((resolve) => {
      const e = window.sonicPi.engine;
      const h = (m) => { if (m?.[0] === "/rtMemoryStatus.reply") { e.off?.("in", h); resolve({ freeMB: Math.round(m[1] / 1048576) }); } };
      e.on("in", h);
      e.send("/rtMemoryStatus");
      setTimeout(() => { e.off?.("in", h); resolve({ freeMB: 0, unanswered: true }); }, hang);   // the hang guard: no answer is a failure
    }), HANG);
    check("the engine's real-time pool is the 64 MB it is booted with", pool.freeMB > 56 && pool.freeMB <= 64, JSON.stringify(pool));
    // A line the program put in the log, waited for: the first whose text matches `re`, read line by line (the log's
    // own text runs each line into the phone's row after it, whose time would read as more digits), or null at HANG.
    // A string a program puts is shown as the string, in its quotes ("node destroyed 184"): matched without them
    const programSaid = (re) => page.waitForFunction((src) => {
      const re = new RegExp(src);
      return [...document.getElementById("log").shadowRoot.querySelectorAll(".log-line")].map((l) => l.textContent.trim().replace(/^"(.*)"$/s, "$1")).find((t) => re.test(t)) ?? false;
    }, re.source, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
    // The engine reports each node's start and end, and the runtime records each report with the engine's time
    // (web/live-worker.js handleEgress, web/sonic_pi.js). The program waits for the report of its note's end (its
    // engine_state), not for an amount of time, and reads both reports back from the node play gave it: the engine
    // ends the note when its envelope ends, 0.2 s after it started (a release of 0.4 beats at the page's 120, main.js
    // START_BPM), the length the runtime works out for it. Both times are the engine's: each report is the start of
    // the block (128 frames) the engine wrote it in, so the length is the envelope's to within the blocks around its
    // two ends, more than a block short of it never and two blocks over it never (202.67 ms at 48 kHz, 9 Dec 2026: the
    // end reported a block on). That holds once the engine has been running a while, as here: the first note after a
    // boot, started late, was measured at 184.
    await setCode('n = play 60, attack: 0, sustain: 0, release: 0.4\nuntil n.engine_state == :destroyed\n  sleep 0.01\nend\nputs "node #{n.engine_state} #{n.engine_started_at ? ((n.engine_ended_at - n.engine_started_at) * 1000).round(2) : "unstarted"}"');
    await page.click("#btn-run");
    const nodeEnd = /^node (\w+) (-?[\d.]+|unstarted)$/.exec(await programSaid(/^node \w+ (-?[\d.]+|unstarted)$/) ?? "");
    const blockMs = await page.evaluate(() => (128 / window.sonicPi.engine.audioContext.sampleRate) * 1000);
    check("the engine's report of a node's end reaches the runtime, with the engine's time: its length the envelope's, to the block",
      nodeEnd?.[1] === "destroyed" && Number(nodeEnd[2]) > 200 - blockMs && Number(nodeEnd[2]) < 200 + 2 * blockMs,
      nodeEnd ? `${nodeEnd[1]}, ${nodeEnd[2]} ms long in the engine's time, its envelope 200, a block ${blockMs.toFixed(2)} ms` : "the program printed no line about its node");
    // A sound is over for the program a quarter of a second after the engine ends it (Scheduler#sound_end), whatever
    // the length the runtime works out from the envelope: for :sc808_congalo that is 18 s, and the engine ends it in under
    // a second. Following the engine's reports, live? turns false only once the report of the end has come (sound_end
    // never reads the worked-out end), so the program looking every 10 ms until it is over is the check, with no cap
    // on its looks (the hang guard ends a run whose report never comes); it says how far before the worked-out end the
    // engine's was, both on the session's clock. (A synth called with no opts at all is a rest, so it is given one.)
    await setCode('n = synth :sc808_congalo, amp: 1\nlooks = 0\nwhile n.live?\n  sleep 0.01\n  looks += 1\nend\nputs "congalo over: #{n.engine_state} #{((n.ends_at - n.engine_ended_at) * 1000).round} #{looks}"');
    await page.click("#btn-run");
    const congalo = /^congalo over: (\w+) (-?\d+) (\d+)$/.exec(await programSaid(/^congalo over: \w+ -?\d+ \d+$/) ?? "");
    check("a program finds a sound over once the engine has ended it, not at the end the runtime works out",
      congalo?.[1] === "destroyed" && Number(congalo[2]) > 10000,
      congalo ? `${congalo[1]}, the engine's end ${congalo[2]} ms before the one worked out, found after ${congalo[3]} looks` : "the program printed no line about its sound");
    await setCode("live_loop :kick do\n  sample :bd_haus\n  puts :redefined\n  sleep 0.5\nend");
    await page.click("#btn-run");
    await page.waitForFunction(() => /redefined/.test(document.getElementById("log").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
    const jobs2 = await page.locator("#status-jobs").getAttribute("title");
    check("a second Run redefines a live loop in place", (await logText()).includes("redefined") && /:hat/.test(jobs2), jobs2);
    // A loop another buffer takes over runs that buffer's code: its scope goes there with it, and from here, where
    // another loop's stays (main.js followLoop; native's SonicPiScintilla::releaseLiveLoopScopeElsewhere). A card that
    // takes a loop over is a run with no buffer: the scope goes from every buffer.
    const scopedLoops = () => page.evaluate(() => [...document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-loop-scope")]
      .map((c) => /^live_loop :(\w+)/.exec(c.closest(".cm-line")?.textContent.trim() ?? "")?.[1]).filter(Boolean).sort().join(" "));
    await setCode("live_loop :kick do\n  sample :bd_haus\n  sleep 0.5\nend\nlive_loop :hat do\n  sample :drum_cymbal_closed\n  sleep 0.25\nend");
    await page.click("#btn-run");   // both loops' headers in this buffer again, for both scopes to show
    await page.waitForFunction(() => document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-loop-scope").length >= 2, null, { timeout: HANG }).catch(timedOut);
    const home = await page.evaluate(() => window.sonicPi.editor.active);
    const scopedHere = await scopedLoops();
    await page.evaluate((i) => window.sonicPi.workspace.showBuffer((i + 1) % window.sonicPi.workspace.size), home);
    const otherCode = await page.evaluate(() => window.sonicPi.editor.getCode());
    await setCode("live_loop :kick do\n  sample :bd_haus\n  sleep 0.5\nend");
    await page.click("#btn-run");
    await page.waitForFunction(() => [...document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-loop-scope")]
      .map((c) => /^live_loop :(\w+)/.exec(c.closest(".cm-line")?.textContent.trim() ?? "")?.[1]).filter(Boolean).join(" ") === "kick", null, { timeout: HANG }).catch(timedOut);
    const scopedThere = await scopedLoops();
    await setCode(otherCode);
    await page.evaluate((i) => window.sonicPi.workspace.showBuffer(i), home);
    await page.waitForFunction(() => [...document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-loop-scope")]
      .map((c) => /^live_loop :(\w+)/.exec(c.closest(".cm-line")?.textContent.trim() ?? "")?.[1]).filter(Boolean).join(" ") === "hat", null, { timeout: HANG }).catch(timedOut);
    const scopedBack = await scopedLoops();
    check("a loop another buffer takes over takes its scope there, and the one it left keeps only its own loops'",
      scopedHere === "hat kick" && scopedThere === "kick" && scopedBack === "hat", JSON.stringify({ scopedHere, scopedThere, scopedBack }));
    // The synths are this repo's build of each one (web/sonic_pi.js bootEngine), from the CDN only where its copy is
    // this one: SuperSonic's set drifts, and a stale one plays differently or not at all. The autotuner is what this
    // listens to — 0.85.0's copy predates the fix for the pitch tracker's first reading, and makes no sound at all — so
    // a sour saw through it must come out audible. Its bytes are compared once its synthdef has come (the run fetches
    // it), and it plays alone: what played before is stopped and gone first, or the kick still playing would be what
    // was heard. Audible is a wait for sound to show, however long that takes. Its pitch is not checked here: that is
    // the FX's DSP, for an offline render (as the piano's, app/plugin/test/offline.rs).
    await page.click("#btn-stop");
    await page.waitForFunction(() => !document.body.classList.contains("sounding"), null, { timeout: HANG }).catch(timedOut);
    const autotunerDef = page.context().waitForEvent("response", { predicate: (r) => r.url().endsWith("sonic-pi-fx_autotuner.scsyndef"), timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    await setCode("live_loop :sour do\n  with_fx :autotuner do\n    synth :saw, note: 60.4, sustain: 2\n  end\n  sleep 2\nend");
    await page.click("#btn-run");
    await page.evaluate(() => {
      const e = window.sonicPi.engine;
      window.__peakTap = Object.assign(e.audioContext.createAnalyser(), { fftSize: 16384, smoothingTimeConstant: 0 });
      e.node.connect(window.__peakTap);
    });
    const tuned = await page.waitForFunction(() => {
      const buf = new Float32Array(16384);
      window.__peakTap.getFloatTimeDomainData(buf);
      let peak = 0;
      for (const v of buf) peak = Math.max(peak, Math.abs(v));
      return peak > 0.02 ? peak : false;
    }, null, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return 0; })
      .then((peak) => ({ peak: +Number(peak).toFixed(3), defs: defURLs.length, from: defURLs[0] ?? "" }));
    tuned.fetched = await autotunerDef;
    const bodies = (await Promise.all(defBodies)).filter(Boolean);
    const differ = bodies.filter(({ file, b }) => { try { return !b.equals(fs.readFileSync(path.join(COMPILED, file))); } catch { return true; } }).map(({ file }) => file);
    tuned.own = bodies.some(({ file }) => file === "sonic-pi-fx_autotuner.scsyndef") && !differ.length;
    if (differ.length) tuned.differ = differ;
    check("an FX plays this repo's build of its synthdef, byte for byte, wherever it is served from", tuned.fetched && tuned.own && tuned.peak > 0.02, JSON.stringify(tuned));
    await page.click("#btn-stop");
    await setCode("live_loop :broken do\n  play [60, 64].tock\n  sleep 0.25\nend");
    await page.click("#btn-run");
    await page.waitForSelector("#error-pane:not([hidden])", { timeout: HANG }).catch(timedOut);
    const errors = await page.locator("#error-pane").textContent();
    check("an error in a thread shows in the error pane with its line", /NoMethodError/.test(errors) && /line 2/.test(errors), errors.trim());
    check("the error's line is marked in the editor", (await page.locator("#editor-mount .cm-sp-error-line").count()) === 1);
    // Its number the caret's line's mark (editor.js --sp-mark), outlined in the error's colour: the caret's block's own
    // shape, its edge 2px of the error's colour round the gutter's ground, the number in that colour; the caret on
    // another line, filled (Sam, 13 Dec 2026: an arrow of another shape under the caret's block did not go with it).
    // The ground is the theme's gutter colour itself, read on an element of its own: the gutter's background is
    // tinted by Run's flash for 280 ms (style.css sp-cell-kick), and the error can come before that has faded, as
    // it did on CI's runners every time (13 Dec 2026).
    const errorMark = await page.evaluate(() => {
      const view = window.sonicPi.editor.view;
      view.dispatch({ selection: { anchor: 0 } });
      const root = view.root, mark = root.querySelector(".cm-gutterElement.cm-sp-error-gutter"), caret = root.querySelector(".cm-lineNumbers .cm-activeLineGutter");
      if (!mark || !caret || mark === caret) return null;
      const css = getComputedStyle(mark), edge = getComputedStyle(mark, "::before"), inside = getComputedStyle(mark, "::after");
      const probe = root.querySelector(".cm-gutters").appendChild(document.createElement("div"));
      probe.style.background = "var(--MarginBackground)";
      const ground = getComputedStyle(probe).backgroundColor;
      probe.remove();
      return { fill: css.backgroundColor, number: css.color, edge: edge.backgroundColor, shape: edge.clipPath, caretShape: getComputedStyle(caret).clipPath,
        inset: inside.top, inside: inside.backgroundColor, ground };
    });
    check("the error's line number is the caret's line's mark outlined in the error's colour: the caret's block's shape, a 2px edge round the gutter's ground, the number in the edge's colour",
      !!errorMark && errorMark.fill === "rgba(0, 0, 0, 0)" && errorMark.edge === errorMark.number && errorMark.shape === errorMark.caretShape && errorMark.shape.startsWith("polygon")
        && errorMark.inset === "2px" && errorMark.inside === errorMark.ground, JSON.stringify(errorMark));
    await page.click("#btn-stop");
    await page.waitForFunction(() => document.getElementById("status-jobs").textContent === "", null, { timeout: HANG }).catch(timedOut);
    check("Stop stops everything", (await page.locator("#status-jobs").textContent()) === "");

    // The piano's samples are not in the engine: the page loads etc/buffers/piano-wavetable.wav, the file the
    // desktop app and the plugin load too, and hands it to the piano with /supersonic/piano/wavetable (web/sonic_pi.js
    // pianoTable). Without it :piano is silent, and nothing says so. What this waits on is the engine's own answer to
    // that hand-over, /done or /fail, never a level read off the live output: that was a race, and in CI the tail of
    // the last check's Stop was taken for the piano (28 November 2026). That the piano then sounds, at its pitch, is
    // the plugin's offline tests' (app/plugin/test/offline.rs the_piano_sounds_at_its_pitch), on the same engine.
    // The page's first piano: no check before this one plays it. Where the table came from is counted from the
    // page's start (pianoFrom, beside defURLs).
    await page.evaluate(() => {
      const e = window.sonicPi.engine;
      window.__pianoAnswer = new Promise((resolve) => {
        const heard = (m) => {
          if ((m?.[0] === "/done" || m?.[0] === "/fail") && m?.[1] === "/supersonic/piano/wavetable") { e.off("in", heard); resolve(m.map(String)); }
        };
        e.on("in", heard);
      });
    });
    await setCode("use_synth :piano\nplay 70\n");
    await page.click("#btn-run");
    // the hang guard bounds a check that would otherwise hang; nothing waits on it to pass
    const answer = await page.evaluate((hang) => Promise.race([window.__pianoAnswer, new Promise((resolve) => setTimeout(() => resolve(null), hang))]), HANG);
    await page.click("#btn-stop");
    const pianoHanded = { answer, from: pianoFrom };
    check("the piano is handed its samples, from the one sample table every Sonic Pi loads (etc/buffers), and the engine takes them",
      answer?.[0] === "/done" && pianoFrom.length > 0 && pianoFrom.every((p) => p.endsWith("/buffers/piano-wavetable.wav")), JSON.stringify(pianoHanded));

    // And a piano whose table will not load says so, as a synth that will not load does, rather than play silence
    // (until 28 November 2026 the page took no answer from the engine for a yes). A page of its own, since this one
    // has the table now, with the table answered by a 404.
    {
      const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
      ctx.setDefaultTimeout(HANG);
      await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
      await ctx.route(new URL("buffers/piano-wavetable.wav", BASE).href, (r) => r.fulfill({ status: 404, contentType: "text/plain", body: "not here" }));
      const pg = await ctx.newPage();
      await pg.goto(BASE + "code.html");
      await pg.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG });
      await pg.evaluate(() => window.sonicPi.editor.setCode("use_synth :piano\nplay 70\n"));
      await pg.click("#btn-run");
      await pg.waitForFunction(() => !document.getElementById("error-pane").hidden, null, { timeout: HANG }).catch(timedOut);
      const said = await pg.evaluate(() => (document.getElementById("error-pane").hidden ? "" : document.getElementById("err-message").textContent));
      await ctx.close();
      check("a piano whose samples will not load says so in the error pane, as a synth that will not load does",
        /piano/.test(said) && /samples/.test(said) && /404/.test(said), said);
    }

    // In the plugin the page's runs are the instance's (web/sonic_pi.js PluginSession), which says a run's job as it
    // starts and the table with what its head left playing after. A card handed its job before that table read the
    // table from before its run, took the run for over and went to rest, Stop dead and lines dark, while its program
    // played on (Live's Audio Unit, 28 November 2026). The instance's messages here, in its order, to a fake plugin.
    const pluginRun = await page.evaluate(async () => {
      const { PluginSession } = await import(new URL("sonic_pi.js", location.href).href);
      let heard = null;
      const had = Object.getOwnPropertyDescriptor(globalThis, "__sonicPiPlugin");
      globalThis.__sonicPiPlugin = { listen(fn) { heard = fn; return () => {}; }, post() {} };
      let session;
      try { session = new PluginSession({}); } finally { if (had) Object.defineProperty(globalThis, "__sonicPiPlugin", had); else delete globalThis.__sonicPiPlugin; }
      const row = (uid, parent, job, kind, state) => [uid, parent, job, kind, state, -1, 0, 0, 60, 0, 0, 0, 0, -1, 2000];   // PROCESS_FIELDS
      const table = (...rows) => new Uint8Array(new Float64Array(rows.flat()).buffer);
      let job = null;
      const ran = session.run("play 60", { group: 2000 }).then((j) => { job = j; });
      heard(4, new Uint8Array(new Int32Array([7]).buffer));   // PLUGIN_SAYS.run: job 7 started
      // a turn of the page's task queue, no timer: every promise the start could have settled has settled by its end
      await new Promise((resolve) => { const c = new MessageChannel(); c.port1.onmessage = () => { c.port1.close(); resolve(); }; c.port2.postMessage(0); });
      const atStart = { job, runs: session.status().runs };
      heard(6, table(row(1, -1, 7, 0, 0), row(2, 1, 7, 1, 1)));   // PLUGIN_SAYS.table: run 7, a thread of it sleeping
      await ran;
      return { atStart, job, runs: session.status().runs };
    });
    check("in the plugin, a card has its run's job once the table after its start has come, and the run is live in it then",
      pluginRun.atStart.job === null && pluginRun.job === 7 && pluginRun.runs.includes(7), JSON.stringify(pluginRun));

    // A plugin's window always opens at the editor's address, a new page each time (app/plugin/core/lib.rs), so a
    // page there goes back to the address the last one was left at, which the plugin kept and hands it
    // (__sonicPiPlugin.place; src/place.js; main.js returnToPlace): the card of the examples it was on. Closed on a
    // playing example, the window had opened on the editor (10 December 2026). The page here is dressed as a
    // plugin's, with no instance behind it: what it says to its plugin is kept in window.__posts.
    {
      const ids = await page.evaluate(async () => [...(await (await fetch("examples.html")).text()).matchAll(/id="(example-[\w-]+)"/g)].map((m) => m[1]));
      const card = ids[Math.min(7, ids.length - 1)];   // one well down the page: out of view unless it is gone to
      const opens = async (kept) => {
        const pctx = await browser.newContext({ ...HTTPS, viewport: { width: 1400, height: 900 } });
        pctx.setDefaultTimeout(HANG);
        await asPlugin(pctx, kept);
        await pctx.addInitScript(() => {
          // whether the page is shown, each time that changes (html.returning: not shown), with where it is then
          window.__shown = [];
          const note = () => { const hidden = document.documentElement.classList.contains("returning"); if (window.__shown.at(-1)?.hidden !== hidden) window.__shown.push({ hidden, pages: !!document.body?.classList.contains("info-open"), address: location.pathname.split("/").pop() + location.hash }); };
          new MutationObserver(note).observe(document, { subtree: true, attributes: true, attributeFilter: ["class"] });
          document.addEventListener("readystatechange", note);
        });
        const pp = await pctx.newPage();
        await pp.goto(BASE + "code.html");
        // the page has gone to its place once it says it to its plugin (place.js keepPlace). A card gone to is then
        // scrolled to, which is waited for too; one never reached fails below as out of view
        await pp.waitForFunction(() => window.__posts.some((m) => m.t === "place") && !document.documentElement.classList.contains("returning")).catch(() => {});   // never: the check below says what was seen
        const id = typeof kept === "string" ? kept.split("#")[1] ?? null : null;
        if (id) await pp.waitForFunction((id) => { const r = document.getElementById(id)?.getBoundingClientRect(); return document.body.classList.contains("info-open") && !!r && r.top >= 0 && r.top < innerHeight; }, id).catch(() => {});
        const at = await pp.evaluate((id) => {
          const el = id ? document.getElementById(id) : null, r = el?.getBoundingClientRect();
          return { address: location.pathname.split("/").pop() + location.hash, pages: document.body.classList.contains("info-open"), said: window.__posts.filter((m) => m.t === "place").map((m) => m.place), shown: window.__shown, card: r ? r.top >= 0 && r.top < innerHeight : null };
        }, id);
        // and it says where it is as it moves: to the examples' page
        await pp.evaluate(() => history.pushState(null, "", "examples.html"));
        at.moved = await pp.evaluate(() => window.__posts.filter((m) => m.t === "place").at(-1)?.place ?? null);
        await pctx.close();
        return at;
      };
      const onCard = await opens(`examples.html#${card}`), onEditor = await opens("code.html"), fresh = await opens(null), foreign = await opens("https://example.com/examples.html");
      const last = (at) => at.said.at(-1) ?? null;
      check("in the plugin, a window opens where the last one was left: on the example's card it was on, on the editor when it was on the editor or nothing is kept, and never at an address that is not the page's own; and the page says where it is as it moves",
        ids.length > 7 && onCard.address === `examples.html#${card}` && onCard.pages && onCard.card === true && last(onCard) === `examples.html#${card}`
          && onEditor.address === "code.html" && !onEditor.pages && fresh.address === "code.html" && !fresh.pages && last(fresh) === "code.html"
          && foreign.address === "code.html" && !foreign.pages && last(foreign) === "code.html"
          && [onCard, onEditor, fresh, foreign].every((at) => at.moved === "examples.html"),
        JSON.stringify({ card, onCard, onEditor, fresh, foreign }));
      // on its way to a page the editor is not seen: nothing is shown from the first until the page is there
      const hid = (at) => at.shown.length >= 2 && at.shown[0].hidden === true && at.shown.at(-1).hidden === false && at.shown.filter((x) => !x.hidden).length === 1;
      check("in the plugin, a window that opens on a page of the site shows nothing until that page is there, and one that opens on the editor is shown from the first; a place that is not the page's own is shown as the editor",
        hid(onCard) && onCard.shown.at(-1).pages && onCard.shown.at(-1).address.startsWith("examples.html")
          && onEditor.shown.every((x) => !x.hidden) && fresh.shown.every((x) => !x.hidden)
          && hid(foreign) && !foreign.shown.at(-1).pages && foreign.shown.at(-1).address === "code.html",
        JSON.stringify({ onCard: onCard.shown, onEditor: onEditor.shown, fresh: fresh.shown, foreign: foreign.shown }));
    }

    // And the runs still going in its instance are the new page's as they were the last one's. A card's run goes to
    // the instance with a label saying whose it is, and the instance says the labels to a page that opens, ahead of
    // the table (sp_instance_earlier): the session hands each on (on.owner), and the decks take those cards back as
    // playing (ui/deck.js; app/test/kept-runs.test.mjs). Without it the card stood at rest over its own sound, its
    // Stop dead (10 December 2026). The table says each run's group, so a buffer's run is that buffer's
    // (src/run-owners.js). The instance's messages here, in its order, to a fake plugin.
    {
      const told = await page.evaluate(async () => {
        const { PluginSession } = await import(new URL("sonic_pi.js", location.href).href);
        let heard = null;
        const posts = [], owners = [], order = [];
        const had = Object.getOwnPropertyDescriptor(globalThis, "__sonicPiPlugin");
        globalThis.__sonicPiPlugin = { listen(fn) { heard = fn; return () => {}; }, post(m) { posts.push(m); } };
        let session;
        try { session = new PluginSession({ owner: (job, label) => { owners.push([job, label]); order.push("owner"); }, status: () => order.push("status") }); }
        finally { if (had) Object.defineProperty(globalThis, "__sonicPiPlugin", had); else delete globalThis.__sonicPiPlugin; }
        const row = (uid, parent, job, kind, state, group) => [uid, parent, job, kind, state, -1, 0, 0, 60, 0, 0, 0, 0, -1, group];   // PROCESS_FIELDS
        const owner = (job, label) => { const text = new TextEncoder().encode(label), b = new Uint8Array(4 + text.length); new DataView(b.buffer).setInt32(0, job, true); b.set(text, 4); return b; };
        heard(16, owner(7, '{"where":"examples.html","key":"acid","slot":3}'));   // PLUGIN_SAYS.owner
        // run 7 a card's with a loop asleep, run 8 buffer 4's with a loop asleep, run 9 a card's with nothing left of it
        heard(6, new Uint8Array(new Float64Array([row(1, -1, 7, 0, 0, 2000), row(2, 1, 7, 2, 1, 2000), row(3, -1, 8, 0, 0, 1004), row(4, 3, 8, 2, 1, 1004), row(5, -1, 9, 0, 3, 2000)].flat()).buffer));   // PLUGIN_SAYS.table
        const s = session.status();
        session.run("play 60", { group: 2000, label: '{"where":"docs","key":"drums","slot":1}' });
        session.run("play 60", { group: 1001 });
        return { owners, order, runs: s.runs, runGroups: s.runGroups, asked: posts.filter((m) => m.t === "run").map((m) => [m.group, m.label ?? null]) };
      });
      const whose = { buffers: bufferRuns(told.runGroups ?? []), cards: cardRuns({ runs: told.runs ?? [], runGroups: told.runGroups ?? [] }) };
      check("in the plugin, the session hands on whose each run from before the page is, ahead of the table's status, says each run's group (a buffer's run is that buffer's, a card's live run the cards'), and sends a run's label with it",
        JSON.stringify(told.owners) === JSON.stringify([[7, '{"where":"examples.html","key":"acid","slot":3}']]) && JSON.stringify(told.order) === '["owner","status"]'
          && JSON.stringify(told.runGroups) === "[[7,2000],[8,1004],[9,2000]]" && JSON.stringify(whose.buffers) === "[[8,4]]" && JSON.stringify(whose.cards) === "[7]"
          && JSON.stringify(told.asked) === JSON.stringify([[2000, '{"where":"docs","key":"drums","slot":1}'], [1001, null]]),
        JSON.stringify({ told, whose }));
    }

    // an alias plays another synth's synthdef (:sine is sonic-pi-beep): what is loaded ahead of a run is what the
    // runtime says each name plays, not a name made from the symbol, which would be a 404 and an error card
    defURLs.length = 0;
    await setCode("use_synth :sine\nplay 60, release: 0.1\nuse_synth :mod_beep\nplay 62, release: 0.1");
    const modSine = page.context().waitForEvent("request", { predicate: (r) => r.url().endsWith("sonic-pi-mod_sine.scsyndef"), timeout: HANG }).catch(timedOut);   // the second synth's, so the first's has been asked for too
    await page.click("#btn-run");
    await modSine;
    await page.click("#btn-stop");
    const aliasDefs = defURLs.map((u) => u.split("/").pop());
    check("a synth alias loads the synthdef it plays (:sine → sonic-pi-beep, :mod_beep → sonic-pi-mod_sine), and no made-up one",
      aliasDefs.includes("sonic-pi-mod_sine.scsyndef") && !aliasDefs.some((f) => /sonic-pi-(sine|mod_beep)\.scsyndef/.test(f)), aliasDefs.join(" "));
    // The studio's random stream, as native's studio loads it (web/sonic_pi.js randStream): slicer, panslicer and wobble
    // toss their probability: coins with it, given as rand_buf. In the engine it is the values native's scsynth reads
    // (a browser's decoder resamples at any rate but the context's, and Chromium's divides by 32767). Without it every
    // coin reads 0, below any probability, and every slice is kept. What is checked: the buffer the host loads the
    // stream into, its values read back from the engine (/b_getn), and the slicer's /s_new as it went to the engine,
    // naming that buffer as its rand_buf and with its probability. How many slices a slicer then keeps is its DSP,
    // not checked here (a share heard over time is not the same on every machine): that is for an offline render.
    await page.evaluate(async () => {
      const bridge = window.sonicPi.session.bridge, load = bridge.loadBuffer.bind(bridge);
      bridge.loadBuffer = (bufnum, file) => { if (file === "rand-stream.wav") window.__randAt = bufnum; return load(bufnum, file); };
      // the slicer's /s_new among what goes to the engine (as the Debug pane's To SuperSonic log hears it, main.js),
      // its named args
      const { decode } = await import(new URL("osc.js", location.href).href);
      const e = window.sonicPi.engine;
      const slicerIn = (p) => {
        if (Array.isArray(p)) return p[0] === "/s_new" && p[1] === "sonic-pi-fx_slicer" ? p : null;
        for (const q of p?.packets ?? []) { const m = slicerIn(q); if (m) return m; }
        return null;
      };
      window.__slicerSent = null;
      const heard = (d) => {
        let m = null;
        try { m = slicerIn(decode(d.oscData)); } catch {}
        if (!m) return;
        e.off?.("out:osc", heard);
        const args = {};
        for (let i = 5; i + 1 < m.length; i += 2) args[m[i]] = m[i + 1];
        window.__slicerSent = args;
      };
      e.on("out:osc", heard);
    });
    await setCode("with_fx :slicer, phase: 0.04, wave: 1, probability: 0.5 do\n  synth :saw, note: 48, sustain: 4, release: 0\nend");
    await page.click("#btn-run");
    const slicerSent = await page.waitForFunction(() => window.__slicerSent, null, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
    // Read back while the slicer plays, Stop pressed only after: a Stop empties the engine's schedule, and a message
    // still in its ring as that purge lands is dropped with it (web/sonic_pi.js Bridge#settle), so a read sent just
    // after Stop was answered or not by how soon the purge came (in WebKit, not in two runs of three). While the run
    // plays there is no purge to come: a Run starts once the Stop before it has purged (Session#run awaits it, and
    // Clockwork's purge() its worklet's word that it has). And once the stream is in the engine (the bridge's load of
    // it come in: web/sonic_pi.js loadBuffer, its allocation and its values sent before /b_getn, which the engine
    // answers in order); a read before then is of no buffer, and scsynth answers that with a /fail, not values.
    const coins = await page.evaluate(async (hang) => {
      const n = window.__randAt, e = window.sonicPi.engine;
      if (n == null) return null;
      const loaded = await window.sonicPi.session.bridge.bufferLoaded(n);
      return new Promise((resolve) => {
        // with no answer, what did come back about buffers, or refused (a failure says what it saw)
        const other = [];
        const h = (m) => {
          if (m?.[0] === "/b_setn" && m[1] === n) { e.off?.("in", h); resolve({ bufnum: n, loaded, values: m.slice(4, 12) }); }
          else if (other.length < 8 && /^\/(b_|fail|done)/.test(String(m?.[0]))) other.push(JSON.stringify(m).slice(0, 100));
        };
        e.on?.("in", h);
        e.send("/b_getn", n, 0, 8);
        setTimeout(() => { e.off?.("in", h); resolve({ bufnum: n, loaded, values: null, other }); }, hang);   // the hang guard: no answer is a failure
      });
    }, HANG);
    await page.click("#btn-stop");
    const own = !!coins?.values && coins.values.length === 8 && coins.values.every((v, i) => Math.abs(v - RAND_FIRST[i]) < 1e-6);
    check("the random stream is in the engine as the file's own values, the one rand_buf a slicer is given",
      own, JSON.stringify({ ...coins, file: RAND_FIRST.map((v) => +v.toFixed(4)) }));
    check("a slicer with probability: 0.5 is sent to the engine with the random stream as its rand_buf, to toss its coins with",
      coins?.bufnum != null && Number(slicerSent?.rand_buf) === coins.bufnum && Number(slicerSent?.probability) === 0.5,
      JSON.stringify({ sent: slicerSent && { rand_buf: slicerSent.rand_buf, probability: slicerSent.probability }, stream: coins?.bufnum ?? null }));
    // the browser pausing the sound (a call, another app, the tab away): a card asks for the one tap that may start it
    // again, and that tap is the recovery — no other tap or key on the page doubles as a resume. A resume is a call to
    // the engine's recover() (main.js, the card's button) or to the context's resume(), each counted from here: none
    // from the key, by the time the card is read after it and by the time its button is pressed (a resume the key had
    // started would be under way by then), and the button's recover() the one there is.
    await page.evaluate(() => {
      const e = window.sonicPi.engine, ac = e.audioContext, recover = e.recover, resume = ac.resume;
      const wakes = window.__wakes = { recover: 0, resume: 0 };
      e.recover = function (...a) { wakes.recover++; return recover.apply(this, a); };
      ac.resume = function (...a) { wakes.resume++; return resume.apply(this, a); };
      window.__wakesOff = () => { e.recover = recover; ac.resume = resume; return { ...wakes }; };
    });
    await page.evaluate(() => window.sonicPi.engine.audioContext.suspend());
    const asked = await page.waitForSelector("#resume-overlay:not([hidden])", { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    const atKey = await page.evaluate(() => ({ ...window.__wakes }));
    await page.keyboard.press("Shift");   // a key on the page is only a key
    const byKey = await page.evaluate(() => ({ shown: !document.getElementById("resume-overlay").hidden, ...window.__wakes }));
    const atPress = await page.evaluate(() => ({ ...window.__wakes }));
    if (asked) await page.click("#resume-go");
    const resumed = await page.waitForFunction(() => document.getElementById("resume-overlay").hidden && window.sonicPi.engine.audioContext.state === "running", null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    const wakes = await page.evaluate(() => window.__wakesOff());
    const stillAsked = byKey.shown && byKey.recover === atKey.recover && byKey.resume === atKey.resume && atPress.recover === atKey.recover && atPress.resume === atKey.resume;
    check("sound paused by the browser: a card asks for the tap, a stray key does not resume, and its button brings the sound back",
      asked && stillAsked && resumed && wakes.recover === atKey.recover + 1, JSON.stringify({ asked, stillAsked, resumed, atKey, byKey, atPress, wakes }));
    // the lines the runtime lights as their sounds play, as native's code flash (#3587): a loop's header, its sound and
    // its end together, each behind just its code, a puts never, watched three times round. How long each stays lit,
    // and how it fades, is the check on a clock of its own ("how a flash lights and fades")
    await flashQuiet(page);
    await setCode("live_loop :lit do\n  play 60\n  puts :hi\n  sleep 1\nend");
    await page.click("#btn-run");
    const editorLit = await flashWatch(page, "editor");
    check("a live loop's header, its sound and its end light together in the editor, behind just their code, as native's; a puts never",
      litAsNative(editorLit, 5) && !editorLit.washed.includes(3), JSON.stringify(editorLit));
    await page.click("#btn-stop");
    // A sound written over two lines stays lit on both lines while it plays, not just on its first line, where the
    // runtime records it. main.js paintHeld calls editor.setHeld just before each flash, with the lines from the
    // flash records (scheduler.rb record_flash). We read what setHeld gets at the run's first flash. amp: 0 keeps it
    // silent; its node is in the process table all the same.
    await flashQuiet(page);
    await setCode("synth :beep, note: 60,\n  sustain: 4, amp: 0\nsleep 1");
    const heldAtFlash = page.evaluate((hang) => new Promise((resolve) => {
      const ed = window.sonicPi.editor, flash = ed.flashLines, hold = ed.setHeld;
      let told = null;
      const done = (v) => { clearTimeout(guard); ed.flashLines = flash; ed.setHeld = hold; resolve(v); };
      const guard = setTimeout(() => done("hung"), hang);
      ed.setHeld = function (entries, ...rest) { told = entries.map((e) => e.line).sort((a, b) => a - b).join(); return hold.call(this, entries, ...rest); };
      ed.flashLines = function (...a) { const r = flash.apply(this, a); done(told); return r; };
    }), HANG);
    await page.click("#btn-run");
    const heldLines = await heldAtFlash;
    await page.click("#btn-stop");
    check("a sound written over two lines stays lit on both lines while it plays, not just on its first", heldLines === "1,2", String(heldLines));
    // Flashed hard, the editor keeps one wash a lit line, each with one fade, the latest flash's (flash-fade.js: each
    // flash cancels the one before), and holds no Range the browser must keep up to date. The washes were once live
    // Ranges (CSS highlights), which the browser keeps up to date on every change to the page, and the thousands a
    // playing program's flashes made between collections had WebKit spend most of each frame on them (2026-11-15: a
    // piece flashing 60 lines a second was at 5 fps after two minutes, its buttons answering late). So the page's
    // highlights hold as many Ranges after the 4000 flashes as before. What 300 changes to the page cost before and
    // after is measured too, and only said: a time is not the same on every machine, and decides nothing here.
    const flashCost = await page.evaluate(({ long, usual }) => new Promise((resolve) => {
      const ed = window.sonicPi.editor, scratch = document.body.appendChild(document.createElement("div"));
      scratch.hidden = true;
      const mutate = () => {   // 300 changes elsewhere in the page: a line in, the oldest out, as the log's pane does
        const t0 = performance.now();
        for (let i = 0; i < 300; i++) { const d = document.createElement("div"); d.textContent = `line ${i}`; scratch.appendChild(d); if (scratch.childElementCount > 150) scratch.firstElementChild.remove(); }
        return performance.now() - t0;
      };
      // live Ranges in the page's highlights (a StaticRange, as the kick's, is not kept up to date)
      const ranges = () => [...(globalThis.CSS?.highlights?.values() ?? [])].reduce((n, h) => n + [...h].filter((r) => r instanceof Range).length, 0);
      const before = mutate(), rangesBefore = ranges();
      const lines = ed.getCode().split("\n").length;
      ed.setFlashFade(long);
      for (let i = 0; i < 4000; i++) ed.flashLine(1 + (i % lines));
      // read once the washes are drawn: CodeMirror lays its layers on the frame after an update
      requestAnimationFrame(() => requestAnimationFrame(() => {
        const washes = [...document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-flash-wash")];
        const lit = new Set(washes.map((w) => w.dataset.line)).size, fades = washes.map((w) => w.getAnimations().length);
        const after = mutate();
        scratch.remove();
        const cost = { washes: washes.length, lit, fades: [...new Set(fades)], ranges: [rangesBefore, ranges()], ms: [Math.round(before * 10) / 10, Math.round(after * 10) / 10] };
        ed.setFlashFade(usual);
        ed.setCode(ed.getCode());   // an edit puts the lines out
        resolve(cost);
      }));
    }), { long: LONG_FADE, usual: FLASH_FADE.ms });
    await flashQuiet(page);   // the lines out again before the next check
    check("flashed 4000 times, the editor keeps one wash a lit line, each with one fade, and holds no more Ranges than before",
      flashCost.washes > 0 && flashCost.washes === flashCost.lit && String(flashCost.fades) === "1" && flashCost.ranges[1] === flashCost.ranges[0],
      `${JSON.stringify(flashCost)} (ms: 300 changes to the page before and after, said only)`);
    // The log and cue panes scrolling as lines arrive are checked in logScrollChecks, with no program playing
    const paneCodeWas = await page.evaluate(() => window.sonicPi.editor.getCode());
    // native's flash settings, the web's too (settingswidget.cpp; main.js flashPrefs)
    const prefsShut = await openPrefs(page);
    await prefTab(page, "animate");
    const onSound = prefIn(page, "Clockwork Animation"), prefSwitch = (words) => onSound.locator("button.switch", { hasText: words });
    const brightness = onSound.locator('input[aria-label="Brightness"]');
    const setBrightness = (v) => brightness.evaluate((i, v) => { i.value = v; i.dispatchEvent(new Event("input", { bubbles: true })); }, v);
    const codeSwitch = prefSwitch("Clockwork Animation");
    const hasFlashPrefs = (await codeSwitch.count()) === 1 && (await brightness.count()) === 1;
    // Flash code off, as native's: switched off as a loop plays, the lines the loop keeps lit go out (main.js paintHeld
    // lets go of them) and no more light (flashLine). Once nothing is lit and no flash waits, the loop's next SOUNDS
    // sounds light no line and queue no flash. Switched on again, its next three times round light its header, its
    // sound and its end, so the watch is seen to see them. It starts from Flash code on, whatever it was, and is left
    // as it was.
    let codeOff = null, codeOn = null;
    if (hasFlashPrefs) {
      const codeWas = (await codeSwitch.getAttribute("aria-checked")) === "true";
      if (!codeWas) await codeSwitch.click();
      await flashQuiet(page);
      await setCode("live_loop :off do\n  play 60, release: 0.05\n  sleep 0.25\nend");
      await page.click("#btn-run");
      await page.waitForFunction(() => !!document.querySelector("#editor-mount").shadowRoot.querySelector(".sp-flash-wash"), null, { timeout: HANG }).catch(timedOut);
      await codeSwitch.click();
      await page.waitForFunction(() => window.sonicPi.flashesWaiting === 0 && !document.querySelector("#editor-mount").shadowRoot.querySelector(".sp-flash-wash"), null, { timeout: HANG }).catch(timedOut);
      codeOff = await flashWatch(page, "editor", { sounds: SOUNDS });
      await codeSwitch.click();
      codeOn = await flashWatch(page, "editor");
      await page.click("#btn-stop");
      if (!codeWas) await codeSwitch.click();
      await setCode(paneCodeWas);
    }
    check("Flash code, as native's: switched off as a loop plays, the lines it keeps lit go out and its next sounds light none; switched on again, they light",
      !prefsShut && hasFlashPrefs && !codeOff?.hung && !codeOff?.queued && codeOff?.washed.length === 0 && litAsNative(codeOn, 4), JSON.stringify({ prefsShut, hasFlashPrefs, codeOff, codeOn }));
    // Flash Brightness at 100%, as native's: a sound's wash is the accent itself (theme.js --flashWash)
    let wash = null;
    if (hasFlashPrefs) {
      await setBrightness(100);
      wash = await page.evaluate(() => getComputedStyle(document.documentElement).getPropertyValue("--flashWash").trim());
      await setBrightness(35);
    }
    check("Flash Brightness at 100%, as native's: a sound's wash is the accent itself", hasFlashPrefs && /,\s*1\)$/.test(wash ?? ""), JSON.stringify({ wash }));
    // Flash glow on code (main.js flashPrefs.rings): off, a lit shape is drawn with no glow; switched on, the shapes lit
    // then are drawn again with it, its bands on the shape's own outline (flash-fade.js shapeEl), and a block's without.
    // The lines are held lit (editor.setHeld), as a playing loop holds its own, so they stay lit however long the
    // switch takes; each look two frames on, once the editor has drawn. Started once no other run's flash is still to
    // come (flashQuiet): the run stopped above goes on lighting its lines until its last flash has come
    const glowSwitch = prefSwitch("Glow");
    let glow = null;
    if ((await glowSwitch.count()) === 1) {
      const glowWas = (await glowSwitch.getAttribute("aria-checked")) === "true";
      if (glowWas) await glowSwitch.click();
      await flashQuiet(page);
      const shapes = () => page.evaluate(() => new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(() => {
        const all = [...document.querySelector("#editor-mount").shadowRoot.querySelectorAll(".sp-flash-washes > svg.sp-flash-wash")];
        resolve(all.map((w) => {
          const d = w.querySelector(".sp-flash-body").getAttribute("d"), bands = [...w.querySelectorAll(".sp-flash-ring")];
          return { line: w.dataset.line, by: w.dataset.by, block: w.classList.contains("sp-flash-block"), bands: bands.length, own: bands.every((b) => b.getAttribute("d") === d) };
        }));
      }))));
      await setCode("live_loop :glow do\n  play 60\n  sleep 1\nend");
      await page.evaluate(() => window.sonicPi.editor.setHeld([{ ran: null, line: 1, by: "block" }, { ran: null, line: 2, by: "sound" }, { ran: null, line: 4, by: "block" }]));
      const off = await shapes();
      await glowSwitch.click();
      const on = await shapes();
      await page.evaluate(() => window.sonicPi.editor.setHeld([]));
      if (!glowWas) await glowSwitch.click();
      await setCode(paneCodeWas);
      glow = { off, on };
    }
    check("Flash glow on code: off, a lit shape has no glow; switched on, the lit shapes are drawn again with it, on each one's own outline, and a block's without",
      !!glow && glow.off.length === 2 && glow.off.every((w) => w.bands === 0) && glow.on.length === 2 && glow.on.some((w) => w.block)
        && glow.on.every((w) => (w.block ? w.bands === 0 : w.bands === 4 && w.own)), JSON.stringify(glow));
    // A lit line's code reads on its wash (theme.js paintLit), in every scheme and both Flash styles, at Flash Brightness
    // 100%, where a sound's wash is the accent itself, a block's the keyword's colour, and Run's the accent too (twice
    // the brightness, up to RUN_MOST): a symbol drawn in the accent would vanish into it. Each piece of the code, and
    // the line's own text, at 4.5:1 or better against the ground its shape draws there: the shape's fill (Clockwork's
    // faint, Flash's the wash itself) over the editor's background, read from the shape. The caret is on a line not
    // lit, so no line's band lies over the shapes. The lines are lit by hand, as a sound lights them (editor.flashLines,
    // drawn on the next frame: read two frames on, with a Flash fade that outlasts the read), and as Run does (editor.flash), so nothing
    // sounds; Run's letters are read with their animation held at its start (style.css sp-ink), where they are on Run's
    // shape. Run's are read in a pass of their own, after the sounds' and blocks': its letters' rule stays on the editor
    // for as long as its flash (editor.js flash), and a line drawn again meanwhile starts its animation again, so a lit
    // line read then was read in Run's colours.
    let litReads = null;
    const styleButton = (label) => onSound.locator(".pref-row", { hasText: "Style" }).locator("button", { hasText: label });
    // each scheme's reads: a sound's and a block's lit lines ("lit"), or Run's ("run")
    const readLit = (what) => page.evaluate(async ({ what, long, usual }) => {
      const { editor, theme } = window.sonicPi, was = theme.settings(), view = editor.view;
      editor.setFlashFade(long);
      const root = document.querySelector("#editor-mount").shadowRoot, cm = root.querySelector(".cm-editor");
      const rgb = (c) => { const [r, g, b, a = 1] = c.match(/[\d.]+/g).map(Number); return { r, g, b, a }; };
      const over = (top, under) => ({ r: top.r * top.a + under.r * (1 - top.a), g: top.g * top.a + under.g * (1 - top.a), b: top.b * top.a + under.b * (1 - top.a) });
      const lum = (c) => { const f = (x) => { x /= 255; return x <= 0.03928 ? x / 12.92 : ((x + 0.055) / 1.055) ** 2.4; }; return 0.2126 * f(c.r) + 0.7152 * f(c.g) + 0.0722 * f(c.b); };
      const ratio = (a, b) => { const [x, y] = [lum(a), lum(b)].sort((m, n) => n - m); return (x + 0.05) / (y + 0.05); };
      // the worst piece of these lines' code against `ground`
      const worst = (lines, ground) => {
        let least = Infinity, what = null;
        for (const line of lines) for (const e of [line, ...line.querySelectorAll("span")]) {
          if (!e.textContent.trim()) continue;
          const r = ratio(rgb(getComputedStyle(e).color), ground);
          if (r < least) { least = r; what = e.textContent.trim(); }
        }
        return { least, what };
      };
      const rows = () => [...root.querySelectorAll(".cm-content > .cm-line")];
      const background = () => rgb(getComputedStyle(cm).backgroundColor);
      // line n's ground: the fill of the shape it is in (its own, or a block's whose end it is, the block's bottom on
      // it) over the editor's background
      const groundOf = (n) => {
        const row = rows()[n - 1].getBoundingClientRect();
        const w = [...root.querySelectorAll(".sp-flash-washes > svg.sp-flash-wash")].find((s) => s.sp_lines.includes(n)
          || (s.classList.contains("sp-flash-block") && Math.abs(s.getBoundingClientRect().bottom - row.bottom) < row.height / 2));
        return w && over(rgb(getComputedStyle(w.querySelector(".sp-flash-body")).fill), background());
      };
      const lit = (n) => (rows()[n - 1].classList.contains("sp-lit") ? [rows()[n - 1]] : []);
      const out = { inked: cm.classList.contains("sp-run-flash") };   // Run's flash, and so its letters' rule, on as this pass starts: what it reads is not the lit lines' own
      for (const { id } of theme.schemes()) {
        theme.set({ scheme: id });
        view.dispatch({ selection: { anchor: view.state.doc.line(3).from } });   // the caret on a line not lit
        if (what === "lit") {
          editor.flashLines(new Map([[1, "block"], [2, "sound"], [4, "block"]]));
          await new Promise((drawn) => requestAnimationFrame(() => requestAnimationFrame(drawn)));
          const [g1, g2, g4] = [1, 2, 4].map(groundOf);
          out[id] = { sound: g2 ? worst(lit(2), g2) : null, block: g1 && g4 ? [worst(lit(1), g1), worst(lit(4), g4)].reduce((a, b) => (b.least < a.least ? b : a)) : null };
        } else {
          editor.flash();
          const held = [...root.querySelectorAll(".cm-line, .cm-line span")].flatMap((e) => e.getAnimations()).filter((a) => a.animationName === "sp-ink");
          for (const a of held) { a.pause(); a.currentTime = 0; }
          const kick = over(rgb(getComputedStyle(document.documentElement).getPropertyValue("--kickWash").trim()), background());
          out[id] = { run: worst(rows().filter((l) => l.textContent.trim()), kick), held: held.length };
          for (const a of held) a.finish();
        }
        editor.setCode(editor.getCode());   // an edit puts the lines out, for the next scheme's to be its own
      }
      editor.setFlashFade(usual);
      theme.set(was);
      return out;
    }, { what, long: LONG_FADE, usual: FLASH_FADE.ms });
    if (hasFlashPrefs && (await styleButton("Flash").count()) === 1) {
      const styleWas = (await styleButton("Flash").getAttribute("aria-pressed")) === "true" ? "Flash" : "Cogs";
      await setCode("live_loop :drive do\n  sample :bd_haus, amp: 3, cutoff: 100\n  sleep 0.5\nend");
      await setBrightness(100);
      litReads = {};
      for (const style of ["Cogs", "Flash"]) {
        await styleButton(style).click();
        litReads[style] = await readLit("lit");
      }
      await styleButton(styleWas).click();
      litReads.Run = await readLit("run");
      await setBrightness(35);
      await setCode(paneCodeWas);
    }
    const reads = (r) => !!r?.what && r.least >= 4.5;
    const schemesOf = (pass) => Object.entries(pass ?? {}).filter(([k]) => k !== "inked").map(([, v]) => v);
    check("a lit line's code reads on its wash in every scheme at Flash Brightness 100%, in both Flash styles, a sound's, a block's and Run's: nothing vanishes into the accent",
      !!litReads && ["Cogs", "Flash", "Run"].every((p) => litReads[p] && !litReads[p].inked && schemesOf(litReads[p]).length > 0)
        && ["Cogs", "Flash"].every((p) => schemesOf(litReads[p]).every((s) => reads(s.sound) && reads(s.block)))
        && schemesOf(litReads.Run).every((s) => reads(s.run) && s.held > 0),
      JSON.stringify(litReads));
    // Flash fade (main.js flashPrefs.fade): after a sound its line's wash comes up from where it rests to full, then
    // fades to nothing, the browser fading it (flash-fade.js): one fade, of opacity alone, as long as the slider says,
    // read from the fade itself once drawn, then set to points along it. How long a line stays lit, and that nothing in
    // the editor changes as it fades, is the check on a clock of its own below ("how a flash lights and fades").
    const fadeSlider = onSound.locator('input[aria-label="Fade"]');
    let fade = null, edges = null, followed = null;
    if ((await fadeSlider.count()) === 1) {
      const codeWas = await page.evaluate(() => window.sonicPi.editor.getCode());
      await flashQuiet(page);
      await setCode("live_loop :fade do\n  play 60\n  sleep 1\nend");
      const setFade = (v) => fadeSlider.evaluate((i, v) => { i.value = v; i.dispatchEvent(new Event("input", { bubbles: true })); }, v);
      await setFade(500);   // not the default, so the fade's length is the slider's doing
      fade = await page.evaluate((hang) => new Promise((resolve) => {
        const ed = window.sonicPi.editor, dom = ed.view.dom, guard = setTimeout(() => resolve({ drawn: false }), hang);
        // read on the first frame the wash is there with its fade: the editor's update comes in a task of its own
        // (lit-lines.js), and asks CodeMirror for the frame that lays the wash. Flashed again each frame until then, so a
        // stall longer than the fade means another go and not a wash already gone
        const read = () => {
          const el = dom.querySelector('.sp-flash-washes > .sp-flash-wash[data-line="2"]'), as = el?.getAnimations() ?? [];
          if (!as.length) { ed.flashLine(2); return requestAnimationFrame(read); }
          clearTimeout(guard);
          const fades = as.map((a) => ({ of: [...new Set(a.effect.getKeyframes().flatMap((k) => Object.keys(k)))].filter((p) => !["offset", "computedOffset", "easing", "composite"].includes(p)).join(), ms: a.effect.getTiming().duration }));
          if (as.length !== 1) return resolve({ fades });
          // in hundredths of full: at its start, where it is brightest (its keyframe at full), and at points from there
          // to its end. The animation is the page's own, set by hand only here, at the end, and finished after
          const [a] = as, ms = a.effect.getTiming().duration;
          const peak = a.effect.getKeyframes().find((k) => Number(k.opacity) === 1)?.computedOffset;
          const at = (f) => { a.pause(); a.currentTime = f * ms; return Math.round(100 * Number(getComputedStyle(el).opacity)); };
          const steps = peak == null ? null : [0, peak, (2 * peak + 1) / 3, (peak + 2) / 3, 0.99].map(at);
          a.finish();
          resolve({ fades, peak, steps });
        };
        read();
      }), HANG);
      // each lit shape's edge in the colour of what lit its line (style.css svg.sp-flash-wash[data-by]), against the
      // theme's colour: four lines lit at once by four kinds of thing, a shape each (litShapes joins only lines lit by
      // the same kind, and the do's end here is lit by another)
      edges = await page.evaluate((long) => new Promise((resolve) => {
        const ed = window.sonicPi.editor, view = ed.view;
        ed.setFlashFade(long);
        ed.flashLines(new Map([[1, "block"], [2, "sound"], [3, "midi"], [4, "control"]]));
        requestAnimationFrame(() => requestAnimationFrame(() => {
          const drawn = [1, 2, 3, 4].map((n) => { const e = view.dom.querySelector(`.sp-flash-washes > .sp-flash-wash[data-line="${n}"] .sp-flash-body`); return e && getComputedStyle(e).stroke; });
          const probe = view.dom.appendChild(document.createElement("i"));
          const theme = (name) => { probe.style.backgroundColor = `var(${name})`; return getComputedStyle(probe).backgroundColor; };
          const want = ["--KeywordForeground", "--HighlightedBackground", "--NumberForeground", "--HighlightedBackground"].map(theme);
          probe.remove();
          ed.setCode(ed.getCode());   // an edit puts the lines out
          resolve({ drawn, want });
        }));
      }), LONG_FADE);
      await setFade(FLASH_FADE.ms);   // back to the default
      // A line's flash follows its line through the edits made since the run (editor.js ranCode, flashLines): a line
      // put in above the loop moves its header, sound and end down one, and with its sound's line taken out, that
      // line lights nothing and the rest still light where they are. Each watched for the loop's next three times
      // round after the edit (flashWatch).
      await flashQuiet(page);
      await setCode("live_loop :follow do\n  play 60, release: 0.05\n  sleep 0.25\nend");
      await page.click("#btn-run");
      await page.waitForFunction(() => !!document.querySelector("#editor-mount").shadowRoot.querySelector(".sp-flash-wash"), null, { timeout: HANG }).catch(timedOut);
      await page.evaluate(() => window.sonicPi.editor.view.dispatch({ changes: { from: 0, insert: "# a line put in above\n" } }));
      const movedDown = await flashWatch(page, "editor");
      await page.evaluate(() => { const v = window.sonicPi.editor.view, l = v.state.doc.line(3); v.dispatch({ changes: { from: l.from, to: l.to + 1 } }); });
      const lineOut = await flashWatch(page, "editor");
      await page.click("#btn-stop");
      followed = { movedDown: movedDown.hung ? "hung" : movedDown.washed, lineOut: lineOut.hung ? "hung" : lineOut.washed };
      await setCode(codeWas);
    }
    check("each lit shape's edge in the colour of what lit its line: a block's as keywords, a sound's and a control's the accent, MIDI's as numbers",
      !!edges && edges.drawn.every((c, i) => c === edges.want[i]) && new Set(edges.want).size === 3, JSON.stringify(edges));
    check("a playing loop's lines light where they are after an edit: moved down by a line put in above, and a line taken out lights nothing",
      !!followed && String(followed.movedDown) === "2,3,5" && String(followed.lineOut) === "2,4", JSON.stringify(followed));
    const steps = fade?.steps;
    check("Flash fade: after a sound its line's wash comes up to full and fades to nothing, the browser fading it once, as long as Flash fade says",
      fade?.fades?.length === 1 && fade.fades[0].of === "opacity" && fade.fades[0].ms === 500 && fade.peak > 0 && fade.peak < 1
        && !!steps && steps[0] <= 5 && steps[1] >= 95 && steps.slice(2).every((s, i) => s <= steps[i + 1]) && steps.at(-1) <= 10, JSON.stringify(fade));
    // How a flash lights and fades, on a page of its own on Playwright's fake clock (frame-timed checks): every timer,
    // frame and performance.now() there moves only as the check steps it, 16 ms a frame, so how long a line stays lit
    // is exact on any machine. Lines 1, 2 and 5 lit at one moment, as main.js flashLine gives a live loop's header, its
    // sound and its end to the editor (editor.js flashLines): lit together from the first frame, the header and its
    // end one shape (litShapes), each shape one fade of opacity as long as Flash fade (700 ms) from that moment; lit on
    // every frame until Flash fade has passed, and gone by the frame after (lit-lines.js puts a line out Flash fade after its
    // latest flash; CodeMirror takes its wash away on the next frame); and nothing in the editor changing while they
    // fade (a fade stepped by hand had the code painted again on every frame, 2026-12-08). The page is in a context of
    // its own: Playwright's clock is the context's, and installed in this page's context it would hold every page in
    // it, the other checks' page too, its timers and frames stopped for good.
    {
      const fctx = await browser.newContext({ ...HTTPS, viewport: { width: 1400, height: 900 } });
      fctx.setDefaultTimeout(HANG);
      await fctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
      const fp = await fctx.newPage();
      await fp.goto(BASE + "#app");
      await fp.waitForFunction(() => /ready|Error/.test(document.getElementById("status-engine")?.textContent ?? ""), null, { timeout: HANG });
      // From here this page runs on the fake clock: no waitForFunction on it (it waits on frames, which the clock holds)
      const t0 = Date.now();
      await fp.clock.install({ time: t0 });
      await fp.clock.pauseAt(t0 + 1000);
      const FADE = 700, FRAME = 16;
      await fp.evaluate((fade) => {
        const ed = window.sonicPi.editor;
        document.body.classList.remove("reduce-motion");
        ed.setCode("live_loop :lit do\n  play 60\n  puts :hi\n  sleep 1\nend");
        ed.setFlashFade(fade);
        window.__changes = 0;
        window.__changeWatch = new MutationObserver((records) => { window.__changes += records.length; });
        // each fade as the page starts it, kept by its element. The clock here holds timers and frames but not the
        // animations' own timeline, which runs on in real time: a fade is over there 700 ms of real time after it
        // starts, and getAnimations() no longer lists it, however little of this clock has passed (WebKit, 2026-12-10)
        window.__fades = new Map();
        const animate = Element.prototype.animate;
        Element.prototype.animate = function (...args) {
          const fade = animate.apply(this, args);
          window.__fades.set(this, [...(window.__fades.get(this) ?? []), fade]);
          return fade;
        };
        window.__hit = performance.now();
        ed.flashLines(new Map([[1, "block"], [2, "sound"], [5, "block"]]));
      }, FADE);
      // one frame's look: ms since the hit, the shapes lit (each by its line, a block's do and end marked b), and on
      // the first frame lit, each shape's fades (those it was given and still has: not cancelled); the editor watched
      // for changes from that frame on. Where each shape lies is flashWatch's (litAsNative)
      const look = () => fp.evaluate(() => {
        const ed = window.sonicPi.editor, root = document.querySelector("#editor-mount").shadowRoot;
        const at = Math.round(performance.now() - window.__hit);
        const washes = [...root.querySelectorAll(".sp-flash-washes > .sp-flash-wash")];
        const out = { at, washed: washes.map((w) => `${w.dataset.line}${w.classList.contains("sp-flash-block") ? "b" : ""}`).sort().join(), changes: window.__changes };
        if (washes.length && !window.__watching) {
          window.__watching = true;
          window.__changeWatch.observe(ed.view.dom, { subtree: true, childList: true, attributes: true, characterData: true });
          out.fades = washes.map((el) => (window.__fades.get(el) ?? []).filter((a) => a.playState !== "idle").map((a) => ({   // idle: cancelled
             of: [...new Set(a.effect.getKeyframes().flatMap((k) => Object.keys(k)))].filter((p) => !["offset", "computedOffset", "easing", "composite"].includes(p)).join(), ms: a.effect.getTiming().duration, from: a.startTime - window.__hit })));
        }
        return out;
      });
      const frames = [];
      for (let i = 0; i < Math.ceil(FADE / FRAME) + 4; i++) { await fp.clock.runFor(FRAME); frames.push(await look()); }
      await fctx.close();
      const lit = frames.filter((f) => f.at < FADE), out = frames.filter((f) => f.at >= FADE + FRAME);
      const first = frames.find((f) => f.fades), lastLit = lit.at(-1);
      const fadesRight = !!first && first.fades.length === 2 && first.fades.every((f) => f.length === 1 && f[0].of === "opacity" && f[0].ms === FADE && f[0].from === 0);
      check("how a flash lights and fades, on a clock of its own: a loop's header and its end (one shape) and its sound lit together from the first frame, each shape faded once over Flash fade from its sound, lit on every frame until then and gone by the next, nothing in the editor changing meanwhile",
        frames[0] === first && fadesRight && lit.every((f) => f.washed === "1b,2") && out.length > 0 && out.every((f) => f.washed === "") && lastLit.changes === 0,
        JSON.stringify({ first, lastLit, firstOut: out[0], frames: frames.map((f) => `${f.at}:${f.washed}`).join(" ") }));
    }
    // Run on the next beat (main.js runOnBeat, run-prefix.js), the web's own and a plugin's: off, as it starts, a
    // buffer's run starts at once, wherever that is in the beat; on, it starts on the session's next beat, as `link 1`
    // at the top of its code would. Measured against the beats of a loop whose own code opens with `link 1`, half a
    // second apart at the page's 120 (main.js START_BPM): by now the session has had other runs, and a loop run at
    // any old moment is not on its count's beats. The loop's first sound is left out: a run with nothing playing waits
    // for what its first sound needs (live-core.js #gate), and that sound's record keeps the time it had before the
    // wait.
    // Nothing here waits an amount of time, or needs a run to land anywhere in the beat. The loop is waited for by its
    // own lines, five times round. Each run prints its thread's time after its note (vt: 0 where it started), and the
    // next run waits for that line. Off, a run waited for nothing: its vt is 0, and the session was given its code
    // with no `link 1; ` before it (run-prefix.js). On, it was given it with one, its vt is how long it waited, less
    // than a beat, and its note is on a beat of the loop's.
    {
      const codeWas = await page.evaluate(() => window.sonicPi.editor.getCode());
      await prefTab(page, "run");
      const beatSwitch = page.locator("#prefs-pane button.switch", { hasText: "Run on next beat" });
      const hasBeatSwitch = (await beatSwitch.count()) === 1 && (await beatSwitch.getAttribute("aria-checked")) === "false";
      // the code each Run gives the session, as given (main.js run: the switch's prefix on line 1 with it)
      await page.evaluate(() => {
        const s = window.sonicPi.session, run = s.run;
        window.__ranCode = [];
        s.run = function (code, ...rest) { window.__ranCode.push(code); return run.call(this, code, ...rest); };
        window.__ranCodeOff = () => { s.run = run; return window.__ranCode; };
      });
      const ran = {};   // note → its vt, as its run printed it
      const runAndHear = async (n) => {
        await setCode(`play ${n}, amp: 0.05, release: 0.05\nputs "ran ${n} #{vt}"`);
        await page.click("#btn-run");
        ran[n] = Number(/^ran \d+ (\S+)$/.exec(await programSaid(new RegExp(`^ran ${n} \\S+$`)) ?? "")?.[1] ?? NaN);
        await page.evaluate(() => window.sonicPi.flight.mark("check", "run on the beat"));
      };
      await page.evaluate(() => window.sonicPi.flight.mark("check", "run on the beat"));
      await setCode("link 1\nlive_loop :check_beat do\n  play 60, amp: 0.05, release: 0.05\n  puts \"check_beat #{tick}\"\n  sleep 1\nend");
      await page.click("#btn-run");
      await programSaid(/^check_beat 4$/);   // five times round: its link, then its beats
      await page.evaluate(() => window.sonicPi.flight.mark("check", "run on the beat"));
      const offNotes = [101, 102, 103], onNotes = [104, 105, 106];
      for (const n of offNotes) await runAndHear(n);
      if (hasBeatSwitch) {
        await beatSwitch.click();
        for (const n of onNotes) await runAndHear(n);
        await beatSwitch.click();   // back off, as it was
      }
      const heardAt = await page.evaluate(() => {
        const f = window.sonicPi.flight;
        f.mark("check", "run on the beat");
        const by = {};
        for (const r of f.report().records) if (r.kind === "synth" && r.name === "live_loop_check_beat" && r.note === 60) (by.beat ??= []).push(r.time);   // its notes, not its scope
          else if (r.kind === "synth" && r.note >= 101 && r.note <= 106) (by[r.note] ??= []).push(r.time);
        return by;
      });
      const given = await page.evaluate(() => window.__ranCodeOff());
      await page.click("#btn-stop");
      await setCode(codeWas);
      const prefixed = (n) => { const c = given.find((g) => g.includes(`play ${n},`)); return c == null ? null : c.includes("link 1; "); };
      const loopBeats = (heardAt.beat ?? []).slice(1);
      const BEAT = 0.5;   // seconds, at the page's 120
      const fromBeat = (t) => { const p = (((t - loopBeats.at(-1)) % BEAT) + BEAT) % BEAT; return Math.min(p, BEAT - p); };
      const offs = offNotes.map((n) => (heardAt[n] ?? []).map(fromBeat)), ons = onNotes.map((n) => (heardAt[n] ?? []).map(fromBeat));
      check("Run on the next beat: off, a buffer's run starts at once; on, it starts on the session's next beat",
        hasBeatSwitch && loopBeats.length >= 4 && loopBeats.every((t) => fromBeat(t) < 0.002)
          && offs.every((l) => l.length === 1) && offNotes.every((n) => ran[n] === 0 && prefixed(n) === false)
          && ons.every((l) => l.length === 1 && l[0] < 0.002) && onNotes.every((n) => ran[n] >= 0 && ran[n] <= 1 && prefixed(n) === true),
        JSON.stringify({ hasBeatSwitch, loopBeats: loopBeats.length, vt: ran, linked: Object.fromEntries([...offNotes, ...onNotes].map((n) => [n, prefixed(n)])),
          secondsFromABeat: { off: offs.flat().map((x) => +x.toFixed(4)), on: ons.flat().map((x) => +x.toFixed(4)) } }));
    }
    // Reduce animations keeps the code still, as native's: no line lights as it plays, and a Run lights nothing. The
    // same Run without it lights all three, and the same program lights its lines once it is turned off again, so the
    // watches are seen to see them. Its lines are none the program before lit: a flash of that one, sent before its
    // Stop, may land after it, and is not this run's
    await prefTab(page, "animate");
    const motionSwitch = prefIn(page, "Motion").locator("button.switch", { hasText: "Reduce animations" });
    const hasMotion = (await motionSwitch.count()) === 1;
    const stillLines = [6, 7, 9];
    let runMoving = null, runStill = null, playStill = null, playMoving = null;
    if (hasMotion) {
      runMoving = await runLit(page, () => page.click("#btn-run"));
      await page.click("#btn-stop");
      await flashQuiet(page);
      await setCode("# 1\n# 2\n# 3\n# 4\n# 5\nlive_loop :still do\n  play 60\n  sleep 0.5\nend");
      await motionSwitch.click();
      // with it on: the Run, then SOUNDS sounds played, no flash queued or drawn; turned off as the loop plays, its
      // next three times round light their lines
      runStill = await runLit(page, () => page.click("#btn-run"));
      playStill = await flashWatch(page, "editor", { sounds: SOUNDS });
      await motionSwitch.click();
      playMoving = await flashWatch(page, "editor");
      await page.click("#btn-stop");
      await page.evaluate(() => localStorage.removeItem("sp-reduce-motion"));   // following the system's setting again, as before
    }
    check("Reduce animations, as native's: no line lights as it plays, and a Run lights nothing (without it, the gutter, the code and the Run button)",
      hasMotion && runMoving === "code,gutter,run button" && runStill === "" && !playStill?.hung && !playStill?.queued && playStill?.moments.length === 0
        && !stillLines.some((n) => playStill?.washed.includes(n))
        && !playMoving?.hung && stillLines.every((n) => playMoving?.washed.includes(n)), JSON.stringify({ hasMotion, runMoving, runStill, playStill, playMoving }));
    // live lines, the threads view, and more of the runtime's verbs
    await setCode("live_loop :kick do\n  sample :bd_haus\n  sleep 0.5\nend\nlive_loop :bass do\n  use_synth :tb303; use_sched_ahead_time 1\n  play rrand_i(40, 52), attack: 0, release: 0.2\n  sleep 0.25\nend");   // the bass a second ahead: notes on the roll still to sound when Stop is pressed (the default lead is too short to be sure of one)
    await page.click("#btn-run");
    // Debug, as native's: the engine's metrics, and under them what went to SuperSonic (the runtime's bundles too) and
    // what came back. The logs listen from the engine's boot, held in memory while the pane is closed: opened now, with
    // the kick and bass playing since before, they already show what went (the bass's s_new) and what came back (the
    // synthdefs' loads answered) before anyone was looking — a refusal from scsynth is heard first and looked for after
    await openPane("debug");
    // shown() draws what waited on the next frame: both lists have lines once it has
    await page.waitForFunction(() => { const s = [...document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelectorAll(".logs-source")]; return s.length === 2 && s.every((l) => l.querySelector(".logs-line")); }, null, { timeout: HANG }).catch(timedOut);
    const debugBefore = await page.evaluate(() => [...document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelectorAll(".logs-source")].map((s) => s.querySelectorAll(".logs-line").length));
    check("the Debug pane opened after a program started shows the OSC that went before it was opened, both ways", debugBefore.length === 2 && debugBefore[0] > 0 && debugBefore[1] > 0, JSON.stringify(debugBefore));
    // a synth not heard yet: its synthdef loads, and the engine's answer to that comes back
    await setCode("use_synth :zawa\nplay 60, release: 0.1");
    await page.click("#btn-run");
    await page.waitForFunction(() => { const [to, from] = document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelectorAll(".logs-source"); return to?.textContent.includes("/s_new") && from?.querySelector(".logs-line"); }, null, { timeout: HANG }).catch(timedOut);
    const osc = await page.evaluate(() => [...document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelectorAll(".logs-source")].map((s) => ({ title: s.querySelector(".logs-title").textContent, lines: s.querySelectorAll(".logs-line").length, s_new: /\+\d+\.\d+s \/s_new "sonic-pi-/.test(s.textContent) })));
    check("the Debug pane logs the OSC to SuperSonic (the runtime's bundles, when each is due) and from it", osc.length === 2 && osc[0].s_new && osc[1].lines > 0, JSON.stringify(osc));
    // The engine's reports about each node are in the From SuperSonic log, as they are in the plugin's: /n_go as a
    // node starts and /n_end as it ends, each once. Where the runtime's worker reads the engine's messages (shared
    // memory), it gives each report to the runtime and passes it on to the page, and the page sends none back to the
    // worker: the runtime would hear that report twice. Elsewhere the page reads them and sends each to the worker.
    await page.evaluate(() => {
      const real = Worker.prototype.postMessage;
      window.__nodePosts = 0;
      Worker.prototype.postMessage = function (m, ...rest) { if (m?.type === "node") window.__nodePosts++; return real.call(this, m, ...rest); };
      window.__nodePostsOff = () => { Worker.prototype.postMessage = real; };
    });
    await page.click("#btn-run");
    await page.waitForFunction(() => window.sonicPi.oscLogs.recent("From SuperSonic", 5000).filter((l) => l.includes("/n_end ")).length >= 2, null, { timeout: HANG }).catch(timedOut);
    // the lines and the posts read in one task: each report is posted to the worker as the engine's message comes
    // (web/sonic_pi.js, in:osc), in the task that gives the log its line, so every report the log has was posted by
    // then, wherever it was going to be. The lines are read with oscLogs.recent(), not from the DOM: the DOM has only
    // the rows near the scroll position (line-window.js), so a node's /n_go row may be gone before its /n_end arrives
    const { reports, nodePosts } = await page.evaluate(() => {
      const reports = window.sonicPi.oscLogs.recent("From SuperSonic", 5000);
      window.__nodePostsOff();
      return { reports, nodePosts: { posts: window.__nodePosts, shared: globalThis.crossOriginIsolated } };
    });
    const idsOf = (address) => reports.map((l) => l.match(new RegExp(`${address} (\\d+)`))?.[1]).filter(Boolean);
    const [went, ended] = [idsOf("/n_go"), idsOf("/n_end")];
    check("the From SuperSonic log has the engine's /n_go and /n_end for each node, each once",
      went.length >= 2 && ended.length >= 2 && new Set(went).size === went.length && new Set(ended).size === ended.length && ended.every((id) => went.includes(id)), JSON.stringify({ went, ended }));
    check("a node's report reaches the runtime's worker by one way: read there with shared memory, sent on by the page without",
      nodePosts.shared ? nodePosts.posts === 0 : nodePosts.posts >= went.length + ended.length, JSON.stringify(nodePosts));
    // each timed bundle marked with how far ahead of the engine's now it arrived, on the engine's clock (logs.js
    // oscText): "+0.045s", or "-0.010s" when it came after its time, the sign written once
    const marks = await page.evaluate(() => { const to = document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelector(".logs-source"); const text = [...to.querySelectorAll(".logs-line")].map((l) => l.textContent).join("\n"); return { marked: (text.match(/[+-]\d+\.\d{3}s \//g) ?? []).length, doubled: text.includes("+-") }; });
    check("each timed bundle to SuperSonic is marked with how far ahead it arrived, its sign written once", marks.marked > 0 && !marks.doubled, JSON.stringify(marks));
    // Each OSC log follows its newest line, and still does after another pane was shown in the Debug pane's place and
    // the Debug pane shown again. The kick and the bass are still playing, so lines keep arriving. WebKit keeps a
    // hidden log's scroll position and puts it back when the pane is shown, short of the end by the height of the
    // log's horizontal scrollbar, with a scroll event: logs.js must not take that event for the reader scrolling back.
    // (lines: counts().added - counts().waiting, the number of lines the log has drawn since the page loaded. The
    // DOM row count can't be used: it stops at the window size, line-window.js)
    const oscTails = () => page.evaluate(() => [...document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelectorAll(".logs-body")].map((b, i) => ({
      lines: ((c) => c.added - c.waiting)(Object.values(window.sonicPi.oscLogs.counts())[i]), top: Math.round(b.scrollTop), client: b.clientHeight, height: b.scrollHeight, atEnd: b.scrollTop + b.clientHeight >= b.scrollHeight - 4 })));
    await page.waitForFunction(() => { const b = document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelector(".logs-body"); return b.scrollHeight > b.clientHeight + 40; }, null, { timeout: HANG }).catch(timedOut);
    // The metrics above the logs load after the pane opens and take room from them, at no fixed time: the
    // checks start once that is over and both logs are at their end.
    await page.waitForFunction(() => [...document.querySelector("#debug-pane .debug-logs").shadowRoot.querySelectorAll(".logs-body")].every((b) => b.scrollTop + b.clientHeight >= b.scrollHeight - 4), null, { timeout: HANG }).catch(timedOut);
    // A log made shorter stays on its newest line, with no new line needed to move it there (From SuperSonic gets
    // few): the logs' box is made shorter here, and two frames later both logs are at their end.
    const tailsTall = await oscTails();
    await page.evaluate(() => { const box = document.querySelector("#debug-pane .debug-logs"); box.style.minHeight = "0"; box.style.maxHeight = "90px"; });
    await twoFrames(page);
    const tailsShort = await oscTails();
    await page.evaluate(() => { const box = document.querySelector("#debug-pane .debug-logs"); box.style.minHeight = ""; box.style.maxHeight = ""; });
    await twoFrames(page);
    check("an OSC log made shorter stays on its newest line", tailsTall.length === 2 && tailsShort.length === 2 && tailsShort.every((t, i) => t.client < tailsTall[i].client - 20 && t.height > t.client && t.atEnd), JSON.stringify({ tailsTall, tailsShort }));
    const tailsBefore = await oscTails();
    await openPane("logs");
    await twoFrames(page);
    await openPane("debug");
    await page.waitForFunction((n) => ((c) => c.added - c.waiting)(window.sonicPi.oscLogs.counts()["To SuperSonic"]) > n, tailsBefore[0]?.lines ?? 0, { timeout: HANG }).catch(timedOut);
    await twoFrames(page);
    const tailsAfter = await oscTails();
    check("the Debug pane's OSC logs still follow their newest line after another pane was shown and the Debug pane shown again",
      tailsBefore.length === 2 && tailsBefore[0].height > tailsBefore[0].client + 40 && tailsBefore.every((t) => t.atEnd)
        && tailsAfter.length === 2 && tailsAfter[0].lines > tailsBefore[0].lines && tailsAfter.every((t) => t.atEnd), JSON.stringify({ tailsBefore, tailsAfter }));
    // Scrolling a log back with the wheel and back to its end is checked in logScrollChecks, with no program playing
    await openPane("insight");
    await page.waitForFunction(() => window.sonicPi.processTree().length > 0, null, { timeout: HANG }).catch(timedOut);
    await settled(page);
    const heardThreads = await stillness(page);
    check("the page stays still as a program plays with the Threads pane open", still(heardThreads), JSON.stringify(heardThreads));
    const tree = await page.evaluate(() => window.sonicPi.processTree());
    const labelOf = (uid) => tree.find((n) => n.uid === uid)?.label;
    // threads stopped by the last Stop linger a moment, fading: look at the live ones
    const loops = tree.filter((n) => /^live_loop :(kick|bass)$/.test(n.label) && n.state <= 2);
    check("the process tree hangs each live loop from its run's main thread", loops.length === 2 && loops.every((n) => labelOf(n.parent) === "main" && /^run \d+$/.test(labelOf(tree.find((m) => m.uid === n.parent)?.parent))), tree.map((n) => `${n.label}<${labelOf(n.parent) ?? "-"}`).join(" "));
    check("the process tree shows sleeping loops", loops.every((n) => n.state === 1 || n.state === 0), loops.map((n) => n.state).join(","));
    // a node the program has just made is in the tree before the next layout has placed it, and a snapshot taken
    // in between catches it without coordinates: the wait is for the drawing to catch up, not for the check to pass.
    // Every live one (state under 3): one that has ended lingers in the table while it fades, and once faded out is
    // not drawn, so has none (process-tree.js drawFrame), however long the wait
    const drawn = await page.waitForFunction(() => {
      const t = window.sonicPi.processTree();
      return t.length >= 4 && t.every((n) => n.x != null || n.state >= 3) ? t.length : false;
    }, null, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
    const unplaced = drawn != null ? [] : await page.evaluate(() => window.sonicPi.processTree().filter((n) => n.x == null && n.state < 3).map((n) => `${n.label} (state ${n.state})`));
    check("the process tree draws its nodes", drawn != null, drawn != null ? `${drawn} nodes` : `live and unplaced: ${unplaced.join(", ")}`);
    // on a wide window its counts are a row above it (a phone's are a box over it: below, on the phone)
    const countsRow = await page.evaluate(() => {
      const root = document.getElementById("insight-pane").shadowRoot, c = root.querySelector(".ptree-head").getBoundingClientRect(), t = root.querySelector(".ptree-canvas canvas").getBoundingClientRect();
      return { above: c.bottom <= t.top + 1, width: Math.round(c.width), tree: Math.round(t.width) };
    });
    check("on a wide window the process tree's counts are a row above it, across it", countsRow.above && countsRow.width >= countsRow.tree - 2, JSON.stringify(countsRow));
    // A thread waking is a ring growing out of it, and reduce motion keeps the tree still: the system's setting, or
    // the app's own Reduce animations (body.reduce-motion). The loops wake several times a second; a ring lasts 0.35 s.
    // The tree's nodes are read on each frame. With motion, until a ring shows (null at HANG: none did); kept still,
    // while the loops play SOUNDS more sounds (session.bridge.sent), each sent by a thread that woke to play it, and
    // the rings seen in that time counted: none, for a still tree.
    const pulses = (kept) => page.evaluate(({ kept, sounds, hang }) => new Promise((resolve) => {
      const sent = () => window.sonicPi.session.bridge.sent, upTo = sent() + sounds;
      let seen = 0, hung = false;
      const guard = setTimeout(() => { hung = true; resolve(kept ? -1 : null); }, hang);   // the hang guard: -1, never still
      const look = () => {
        if (hung) return;
        seen += window.sonicPi.processTree().filter((n) => n.pulse != null).length;
        if (kept ? sent() >= upTo : seen > 0) { clearTimeout(guard); resolve(seen); } else requestAnimationFrame(look);
      };
      requestAnimationFrame(look);
    }), { kept, sounds: SOUNDS, hang: HANG });
    // Each switch is waited on: main.js mirrors the system's setting onto body.reduce-motion when it hears the change
    // (setReduceMotion), which comes a moment after emulateMedia; and the snapshot is the last frame drawn, so a frame
    // is let draw before sampling.
    const reduceClass = (on) => page.waitForFunction((v) => document.body.classList.contains("reduce-motion") === v, on, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    const pulsing = await pulses(false);
    await page.emulateMedia({ reducedMotion: "reduce" });
    const heardOs = await reduceClass(true);
    await twoFrames(page);   // the snapshot is the last frame drawn: let one draw with the setting on
    const stillOs = await pulses(true);
    await page.emulateMedia({ reducedMotion: "no-preference" });
    const heardOff = await reduceClass(false);
    await page.evaluate(() => document.body.classList.add("reduce-motion"));   // the app's Reduce animations, as setReduceMotion sets it
    await twoFrames(page);
    const stillApp = await pulses(true);
    const appHeld = await page.evaluate(() => document.body.classList.contains("reduce-motion"));
    await page.evaluate(() => document.body.classList.remove("reduce-motion"));
    check("a thread waking pulses in the process tree, and reduce motion (the system's or the app's) keeps it still", pulsing != null && pulsing > 0 && heardOs && stillOs === 0 && heardOff && appHeld && stillApp === 0, JSON.stringify({ pulsing, heardOs, stillOs, heardOff, appHeld, stillApp }));
    // The Threads view is for looking and for finding a line, never for changing what plays: a shift-click on a node
    // (what once stopped it, and everything under it) is a click like any other, and the loop plays on
    const kickNode = await page.evaluate(() => {
      const n = window.sonicPi.processTree().find((x) => x.label === "live_loop :kick" && x.state <= 2 && x.x != null);
      const c = document.getElementById("insight-pane").shadowRoot?.querySelector("canvas") ?? document.querySelector("#insight-pane canvas");
      const r = c?.getBoundingClientRect();
      return n && r ? { x: r.left + n.x, y: r.top + n.y } : null;
    });
    if (kickNode) { await page.keyboard.down("Shift"); await page.mouse.click(kickNode.x, kickNode.y); await page.keyboard.up("Shift"); }
    // had the click stopped the kick, it would play no more: the kick itself is waited on to play twice more after
    // the click, by its count of what it has played (the runtime's process table, web/runtime.js PROCESS_FIELDS: 15
    // to a row, its uid first and its events the 11th)
    await page.evaluate(() => {
      window.__kickPlays = () => {
        const uid = window.sonicPi.processTree().find((x) => x.label === "live_loop :kick" && x.state <= 2)?.uid, t = window.sonicPi.session.processTable();
        for (let i = 0; uid != null && i + 15 <= t.length; i += 15) if (t[i] === uid) return t[i + 10];
        return null;
      };
    });
    const kickFrom = await page.evaluate(() => window.__kickPlays());
    const kickPlayed = await page.waitForFunction((from) => window.__kickPlays() >= from + 2, kickFrom, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    const kickAfter = await page.evaluate(() => ({ named: window.sonicPi.session.status().named, tree: window.sonicPi.processTree().filter((x) => x.label === "live_loop :kick").map((x) => x.state), plays: window.__kickPlays() }));
    check("a shift-click on a node of the Threads view stops nothing: the view changes no state",
      kickNode != null && kickFrom != null && kickPlayed && kickAfter.named.includes("live_loop_kick") && kickAfter.tree.some((st) => st <= 2), JSON.stringify({ node: kickNode, from: kickFrom, after: kickAfter }));
    // a loop held on a sync says so in its scope
    await setCode("live_loop :kick do\n  sample :bd_haus\n  sleep 0.5\nend\nlive_loop :held do\n  sync :never_cued\n  play 60\nend");
    await page.click("#btn-run");
    const held = await page.waitForSelector("#editor-mount .sp-wait", { timeout: HANG }).then((h) => h.evaluate((el) => `${el.title} @ line ${[...el.closest(".cm-content").querySelectorAll(".cm-line")].indexOf(el.closest(".cm-line")) + 1}`), (e) => { timedOut(e); return null; });
    check("a thread held on a sync is marked at its sync line", held != null && /waiting on sync :never_cued @ line 6$/.test(held), String(held));
    await page.click(".insight-views button[data-view='timeline']");
    // The table is redrawn on a 500 ms interval, so poll for the rows the check needs, then let the canvas render.
    await until(async () => { const rows = await page.locator(".insight-table tbody tr").allTextContents(); return rows.some((t) => t.includes(":kick") && /sleeping/.test(t)) && rows.some((t) => t.includes(":bass")); }, page);
    await twoFrames(page);
    const threadRows = await page.locator(".insight-table tbody tr").allTextContents();
    check("the Threads view has a row per thread with its state", threadRows.some((t) => t.includes(":kick") && /sleeping/.test(t)) && threadRows.some((t) => t.includes(":bass")), threadRows.slice(0, 3).join(" | "));
    const painted = await page.evaluate(() => {
      const c = document.getElementById("insight-pane").shadowRoot.querySelector(".insight-canvas canvas");   // in the Threads pane's shadow root
      const d = c.getContext("2d").getImageData(0, 0, c.width, c.height).data;
      const seen = new Set();
      for (let i = 0; i < d.length; i += 97 * 4) seen.add(`${d[i]},${d[i + 1]},${d[i + 2]}`);
      return seen.size;
    });
    check("the Threads timeline draws", painted > 3, `${painted} colours`);
    // the piano roll: paused, so what it drew holds still to be read and pointed at
    await page.click(".insight-views button[data-view='roll']");
    // Wait only for the bass notes to be in the roll (pianoRoll() is null before its first frame), then pause at
    // once. The roll must already be drawn at the range its notes need: it used to start at 48-72 and slide in over
    // about two seconds, so pausing straight after opening left notes 40 and 41 off the bottom of the view.
    await page.waitForFunction(() => (window.sonicPi.pianoRoll()?.notes ?? []).filter((n) => n.label === ":bass" && n.start <= n.end).length >= 3, null, { timeout: HANG }).catch(timedOut);
    // Pause is the head's own button, beside the view picker, and holds every view — the tree, the timeline and the roll
    const pause = page.locator(".insight-pause");
    await pause.click();
    await twoFrames(page);
    const roll = await page.evaluate(() => window.sonicPi.pianoRoll());
    const bass = roll.notes.filter((n) => n.label === ":bass" && n.start <= n.end);
    const sorted = [...bass].sort((a, b) => a.note - b.note);
    check("the piano roll draws the bass line's notes on their rows, higher notes higher", bass.length >= 3 && bass.every((n) => n.note >= 40 && n.note <= 52 && n.x1 > n.x0) && bass.every((n) => roll.range[0] <= n.note && roll.range[1] >= n.note) && sorted.every((n, i) => i === 0 || n.note === sorted[i - 1].note || n.y < sorted[i - 1].y), `${bass.length} notes, rows ${roll.range}`);
    // the roll's lengths are seconds: the bass's release of 0.2 beats is 0.1 s at the page's 120 (main.js START_BPM)
    check("a note lasts the release it was given", bass.every((n) => Math.abs(n.end - n.start - 0.1) < 1e-6), bass.map((n) => (n.end - n.start).toFixed(3)).slice(0, 4).join(","));
    check("the piano roll gives samples a drum row", roll.rows.includes("bd_haus") && roll.hits.some((h) => h.sample === "bd_haus" && h.label === ":kick"), roll.rows.join(","));
    check("the piano roll's grid follows a thread's beats", roll.bpm === 120, String(roll.bpm));
    const target = bass.find((n) => n.x1 - n.x0 >= 4 && n.x0 > 60);
    const box = await page.locator(".roll-canvas canvas").boundingBox();
    if (target) await page.mouse.move(box.x + (target.x0 + target.x1) / 2, box.y + target.y);
    if (target) await until(async () => (await page.locator(".roll-tip:not([hidden])").count()) > 0, page);
    const tipText = (await page.locator(".roll-tip:not([hidden])").textContent().catch(() => "")) ?? "";
    check("pointing at a note names it, its synth and its line", /^[A-G][♯♭]?\d \(\d+\) · :tb303 · amp 1 · 0\.1 s · :bass · line 7$/.test(tipText), tipText);
    await page.mouse.move(0, 0);
    // Pause is a toggle: pressed while it holds, its name the same either way
    const pauseHeld = await pause.evaluate((b) => ({ pressed: b.getAttribute("aria-pressed"), text: b.textContent.trim() }));
    check("Pause is a toggle, pressed while it holds and named the same", pauseHeld.pressed === "true" && pauseHeld.text === "Pause", JSON.stringify(pauseHeld));
    await pause.click();
    // the roll has notes still to sound (the bass is a second ahead) once it has drawn again after the resume: waited
    // for, not a fixed pause, which a slow machine's drawing can outlast
    const aheadNow = () => { const now = window.sonicPi.session.clockNow(); return window.sonicPi.pianoRoll().notes.filter((n) => n.start > now).length; };
    await page.waitForFunction(aheadNow, null, { timeout: HANG }).catch(timedOut);
    const ahead = await page.evaluate(aheadNow);
    const stoppedAt = await page.evaluate(() => { document.getElementById("btn-stop").click(); return window.sonicPi.session.clockNow(); });
    await page.waitForFunction((at) => window.sonicPi.pianoRoll().notes.every((n) => n.start <= at), stoppedAt, { timeout: HANG }).catch(timedOut);
    const rollStopped = await page.evaluate(() => window.sonicPi.pianoRoll());
    // none ahead: say what the roll had, and when, for a machine where it fails
    const rollSaid = ahead > 0 ? "" : ` (stopped at ${stoppedAt}: the roll had ${rollStopped.notes.length} notes, the latest starting ${Math.max(...rollStopped.notes.map((n) => n.start))})`;
    check("Stop takes the notes that will now never sound off the piano roll", ahead > 0 && rollStopped.notes.every((n) => n.start <= stoppedAt && n.end <= stoppedAt + 1e-6) && rollStopped.hits.every((h) => h.time <= stoppedAt), `${ahead} ahead before, ${rollStopped.notes.filter((n) => n.start > stoppedAt).length} after the stop${rollSaid}`);
    // Clear drops the record on one press, like the log's and the cues' Clear
    {
      const clearBtn = page.locator(".insight-clear");
      const before = await page.locator(".insight-table tbody .insight-chip").count();   // a thread's row; not the empty table's line
      // the press and the count in one task: a record arriving a moment later is the next one's, not the cleared
      const after = await clearBtn.evaluate((b) => { b.click(); return b.getRootNode().querySelectorAll(".insight-table tbody .insight-chip").length; });
      check("Clear empties the Threads record on one press", before > 0 && after === 0, `rows ${before} → ${after}`);
    }
    await setCode("n = play 60, release: 2\nsleep 0.25\ncontrol n, note: 72\nset :answer, 42\nputs get(:answer)\nputs spread(3, 8)\nmidi_note_on 60\nputs chord_invert(chord(:c4, :major), 1)");
    await page.click("#btn-run");
    await page.waitForFunction(() => /\(ring 64, 67, 72\)/.test(document.getElementById("log").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
    const newVerbs = await logText();
    check("control, set and get, spread, MIDI and chord_invert run", /control node/.test(newVerbs) && /42/.test(newVerbs) && /\(ring true, false, false, true/.test(newVerbs) && /\(ring 64, 67, 72\)/.test(newVerbs), newVerbs.slice(-200));
    const refused = await page.evaluate(() => ({ failures: window.sonicPi.session.failures, said: window.__refused ?? [] }));
    // a refusal is reported with the check that had last been made when it came, so a failure says where in the run
    check("controls and samples all session long: scsynth has refused nothing", refused.failures === 0,
      refused.failures ? JSON.stringify({ failures: refused.failures, said: refused.said.map((r) => `${r.said} (after "${checkBefore(r.at)}")`) }) : "");
    const bent = (await page.evaluate(() => window.sonicPi.pianoRoll())).notes.filter((n) => n.notes[0] === 60);
    check("the piano roll bends a controlled note to its new pitch", bent.some((n) => n.notes.includes(72)), JSON.stringify(bent.map((n) => n.notes)));
    // and a refusal is seen, and counted: a control of a node scsynth never made. A synth with no synthdef is refused
    // as scsynth meets its /s_new (/fail, and SuperSonic's /supersonic/node/refused), and the control straight after
    // it is sent (the runtime stops sending to a node only NODE_END_DELAY after the report of its end, and this is
    // at the node's own time) and refused too, "Node not found", wherever and whenever it lands: there is no node,
    // so no timing decides it. scsynth answers in the order it does things, the /n_set's refusal after the /s_new's,
    // so once that one is heard every refusal of this program's has been, and the count is the page's for each.
    // (heard after the session has counted it: its listener went on at boot, this one after)
    const refusedBefore = await page.evaluate(() => {
      const heard = window.__refusals = [];
      window.__refusalsHeard = (m) => { if (m?.[0] === "/fail") heard.push(String(m[1])); };
      window.sonicPi.engine.on("in", window.__refusalsHeard);
      return window.sonicPi.session.failures;
    });
    await setCode("use_external_synths true\nn = synth :no_such_synth, note: 60\ncontrol n, note: 72");
    await page.click("#btn-run");
    await page.waitForFunction(() => window.__refusals.includes("/n_set"), null, { timeout: HANG }).catch(timedOut);
    const refusal = await page.evaluate((b) => {
      window.sonicPi.engine.off?.("in", window.__refusalsHeard);
      return { refused: [...window.__refusals], counted: window.sonicPi.session.failures - b };
    }, refusedBefore);
    check("a message scsynth refuses is counted: a control of a node it never made",
      refusal.refused.includes("/n_set") && refusal.counted === refusal.refused.length, JSON.stringify(refusal));
    // A control or a kill after the same note's sound_end is not sent (Scheduler#record_control and kill, like
    // Node#ctl and Node#kill in native Sonic Pi for a destroyed node), so scsynth has nothing to refuse and the count
    // of failures stays the same. The program looks until the note is over for it (live? false: its thread's time is
    // past the sound_end the engine's report of its end gave it, which is what those two read), then controls and
    // kills it. Then it plays a note of its own a moment later and waits for the engine's report that it started:
    // scsynth does what it is sent in the order of its times and answers in that order, so had the control or the
    // kill been sent, its refusal would have come first.
    const refusedAfterEarly = await page.evaluate(() => window.sonicPi.session.failures);
    await setCode('n = play 60, release: 0.05\nwhile n.live?\n  sleep 0.01\nend\ncontrol n, note: 72\nkill n\nsleep 0.01\nm = play 60, amp: 0.05, release: 0.05\nwhile m.engine_state == :pending\n  sleep 0.01\nend\nputs "controlled a node that has ended"');
    await page.click("#btn-run");
    await page.waitForFunction(() => /controlled a node that has ended/.test(document.getElementById("log").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
    const refusedAfterLate = await page.evaluate(() => window.sonicPi.session.failures);
    check("a control or a kill after a node's sound_end is not sent: scsynth refuses nothing", refusedAfterLate === refusedAfterEarly, `${refusedAfterLate - refusedAfterEarly} more failures`);
    // There is no synthdef named no_such_synth, so its load fails. The page still sends the /s_new, scsynth fails
    // it and sends /supersonic/node/refused with the node's id, and the page passes that to the runtime
    // (web/live-worker.js handleEgress, web/sonic_pi.js). The program waits for the engine's word on the node (its
    // engine_state no longer :pending) and prints it.
    await setCode('use_external_synths true\nn = synth :no_such_synth, note: 60\nwhile n.engine_state == :pending\n  sleep 0.01\nend\nputs "the node of a synth with no synthdef: #{n.engine_state}"');
    await page.click("#btn-run");
    await page.waitForFunction(() => /the node of a synth with no synthdef: \w+/.test(document.getElementById("log").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
    const noSynthdef = /the node of a synth with no synthdef: (\w+)/.exec(await logText())?.[1];
    check("the runtime records scsynth's /supersonic/node/refused on the node: its engine_state is :refused", noSynthdef === "refused", noSynthdef ?? "the program printed no line about its node");
    await setCode("load_example :haunted");
    await page.click("#btn-run");
    await page.waitForFunction(() => window.sonicPi.editor.getCode().startsWith("# Haunted"), null, { timeout: HANG }).catch(timedOut);
    check("load_example puts the example in the buffer", (await page.evaluate(() => window.sonicPi.editor.getCode())).startsWith("# Haunted"));
    await page.click("#btn-stop");

    // a user's synth with its metadata (app/test/fixtures/whoosh.json beside its .scsyndef): a standard synth from its
    // first note — played with external synths off, its opts checked, listed in the docs, its page's live synth its own
    // the fixture is the tree's, so only the dev server has it: a deployed site is checked without it
    const whoosh = new URL("../app/test/fixtures/whoosh.scsyndef", BASE).href;
    if (!(await page.evaluate((u) => fetch(u, { method: "HEAD" }).then((r) => r.ok, () => false), whoosh))) skip("a user's synth with its metadata is a standard synth", "no test fixtures at " + whoosh);
    else {
      await setCode(`load_synthdef "${whoosh}"\nsynth :whoosh, note: 64, release: 0.2`);
      await page.click("#btn-run");
      await page.waitForFunction(() => /synth :whoosh/.test(document.getElementById("log").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
      // the log gives a time in seconds: a release of 0.2 beats is 0.1 at the page's 120 (main.js START_BPM)
      const played = await page.evaluate(() => ({ log: /synth :whoosh, \{note: 64\.0, release: 0\.1\}/.test(document.getElementById("log").shadowRoot.textContent), err: !document.getElementById("error-pane").hidden }));
      await setCode("synth :whoosh, release: -1");
      await page.click("#btn-run");
      await page.waitForSelector("#error-pane:not([hidden])", { timeout: HANG }).catch(timedOut);
      const refused = /release/.test(await page.locator("#error-pane").textContent());
      await page.click("#btn-stop");
      await openPane("docs");
      await page.click(".docs-tabs button:has-text('Synths')");
      await page.waitForSelector("#docs-pane .docs-item[data-key='whoosh']", { timeout: HANG }).catch(timedOut);
      const listed = await page.evaluate(() => ({ group: document.querySelector("#docs-pane .docs-list > .docs-group")?.textContent, whoosh: !!document.querySelector("#docs-pane .docs-item[data-key='whoosh']") }));
      if (listed.whoosh) await page.click("#docs-pane .docs-item[data-key='whoosh']");
      const spare = await page.evaluate(() => [...document.querySelectorAll("#docs-pane .dial.pg-spare")].map((d) => d.getAttribute("aria-label")).join(","));
      check("a user's synth with its metadata is a standard synth: played, checked, in the docs, its Basic knobs its own",
        played.log && !played.err && refused && listed.group === "Your synths" && listed.whoosh && spare === "attack,sustain_level", JSON.stringify({ played, refused, listed, spare }));
    }

    // docs: an instrument page plays its program
    await openPane("docs");
    await page.click(".docs-tabs button:has-text('Synths')");
    await page.click(".docs-item[data-key='prophet']");
    const dials = await page.locator("#docs-pane .pg-face .dial").count();
    check("a synth page has dials for its opts", dials >= 8, `${dials} dials`);
    const cutoff = page.locator("#docs-pane .dial", { hasText: "cutoff" });
    await cutoff.focus();
    await page.keyboard.press("ArrowUp");
    const program = await page.locator("#docs-pane .pg-card .qs-card-body").innerText();   // the card's block: a line an element, so its text by line
    check("turning a dial writes the program", /use_synth :prophet\nplay \d+, cutoff: \d+/.test(program), program);
    // the page's demo runs on the quickstart card's transport (ui/card.js): Play is its first button, Stop the second
    await page.click("#docs-pane .pg-card .qs-card-foot .qs-run:not(.qs-stop)");
    await page.waitForFunction(() => /synth :prophet, \{note: 52\.0, cutoff: 115/.test(document.getElementById("log").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
    check("the instrument page plays its program", /synth :prophet, \{note: 52\.0, cutoff: 115/.test(await logText()));
    // A note played on the page's keyboard is the card's sound, as Play's is: the card plays while it sounds, and its
    // Stop stops it, well before the note's one-second release would end it (#3610: native's TutorialPane does the same).
    // Stop is pressed and the card read in one task: playing just before, and not straight after (the card is told
    // it has stopped as the press is handled, ui/deck.js stop), so it is the press that stopped it, not the release.
    const docsPlaying = () => page.evaluate(() => !!document.querySelector("#docs-pane .pg-card .qs-transport")?.classList.contains("playing"));
    await page.click("#docs-pane .pg-card .qs-transport .qs-stop").catch(() => {});
    await page.waitForFunction(() => !document.querySelector("#docs-pane .pg-card .qs-transport")?.classList.contains("playing"), null, { timeout: HANG }).catch(timedOut);
    await page.locator("#docs-pane .pg-piano [data-note]").nth(7).click();
    const keyPlays = await page.waitForFunction(() => document.querySelector("#docs-pane .pg-card .qs-transport")?.classList.contains("playing"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    const keyStop = await page.evaluate(() => {
      const t = document.querySelector("#docs-pane .pg-card .qs-transport"), before = !!t?.classList.contains("playing");
      t?.querySelector(".qs-stop")?.click();
      return { before, after: !!t?.classList.contains("playing") };
    });
    check("Stop on a synth page stops a note played on its keyboard", keyPlays && keyStop.before && !keyStop.after, JSON.stringify({ keyPlays, keyStop, playing: await docsPlaying() }));
    // an FX's live demo keeps its FX node in Time State for the knobs to steer (set :docs_fx, fx): a node is thread safe,
    // as native has it, so the demo runs with no error, and one that fails says so on its own card, not over the code
    await page.click(".docs-tabs button:has-text('FX')");
    await page.click("#docs-pane .docs-item[data-key='autotuner']");
    await page.locator("#docs-pane .pg-card .qs-card-foot .qs-transport button").first().click();
    // Wait for the demo itself, not for an amount of time: its card showing it plays, and its loop's scope drawn
    // with a moving trace. How long that takes depends on the machine (the FX and its sample have to load). The
    // timeouts only end a run where it never happens; the checks below then say what was missing.
    await page.waitForFunction(() => document.querySelector("#docs-pane .pg-card .qs-transport")?.classList.contains("playing"), null, { timeout: HANG }).catch(timedOut);
    await page.waitForFunction(() => {
      const c = document.querySelector("#docs-pane .pg-card .sp-loop-scope");
      if (!c) return false;
      const d = c.getContext("2d").getImageData(0, 0, c.width, c.height).data;
      let lit = 0;
      for (let i = 3; i < d.length; i += 4) if (d[i] > 8) lit++;
      return lit > c.width * 1.4;
    }, null, { timeout: HANG }).catch(timedOut);
    const heardDocs = await stillness(page);
    check("the page stays still as a docs card's live demo plays", still(heardDocs), JSON.stringify(heardDocs));
    const fxDemo = await page.evaluate(() => ({ pane: /thread safe|docs_fx/.test(document.getElementById("error-pane").hidden ? "" : document.getElementById("error-pane").textContent), card: document.querySelector("#docs-pane .pg-card.errored .qs-state")?.textContent ?? null }));   // the pane may hold an earlier check's error: only this demo's counts
    // and its loop's scope is fed while it plays: the canvas is placed from the records, so one drawn but starved
    // (the card not given scopeFrame) still looks like a scope — it is a flat line under a synth plainly playing.
    // Waited for until its trace shows (a positive wait: what it draws, not how soon); at HANG the last look is what
    // the check reports
    const loopLit = await page.waitForFunction(() => {
      const c = document.querySelector("#docs-pane .pg-card .sp-loop-scope");
      if (!c) return false;
      const d = c.getContext("2d").getImageData(0, 0, c.width, c.height).data;
      let lit = 0;
      for (let i = 3; i < d.length; i += 4) if (d[i] > 8) lit++;
      window.__demoScope = { w: c.width, lit };
      return lit > c.width * 1.4 && window.__demoScope;
    }, null, { timeout: HANG }).then((h) => h.jsonValue(), async (e) => { timedOut(e); return page.evaluate(() => window.__demoScope ?? null); });
    // a card is its runs (ui/deck.js): each Play a run in the cards' one group (2000), live while anything of it is,
    // and no group of the card's own to outlive it — fourteen plays of a card were fourteen groups in the Threads
    // pane for good. The groups in the runtime's table (kind 9, the group its 15th column) and the runs the status
    // calls live as the demo plays; then its Stop, which stops the card's runs, and the card at rest
    const cardNow = () => page.evaluate(() => {
      const t = window.sonicPi.session.processTable(), groups = [];
      for (let i = 0; i + 15 <= t.length; i += 15) if (t[i + 3] === 9) groups.push(t[i + 14]);
      return { groups: groups.sort((a, b) => a - b), runs: window.sonicPi.session.status().runs ?? null,
               playing: !!document.querySelector("#docs-pane .pg-card .qs-transport.playing") };
    });
    const cardPlaying = await cardNow();
    await page.locator("#docs-pane .pg-card .qs-card-foot .qs-transport button").nth(1).click();
    await page.waitForFunction(() => (window.sonicPi.session.status().runs ?? [0]).length === 0, null, { timeout: HANG }).catch(timedOut);
    const cardStopped = await cardNow();
    check("a card plays as a run in the cards' group with no group of its own, and its Stop stops that run",
      cardPlaying.playing && cardPlaying.groups.includes(2000) && !cardPlaying.groups.some((g) => g > 2000) && cardPlaying.runs?.length === 1
        && !cardStopped.playing && cardStopped.runs?.length === 0 && !cardStopped.groups.some((g) => g > 2000), JSON.stringify({ playing: cardPlaying, stopped: cardStopped }));
    check("an FX page's live demo runs, its FX node kept in Time State for its knobs", !fxDemo.pane && !fxDemo.card, JSON.stringify(fxDemo));
    check("the demo's live loop draws its scope, not a flat line", loopLit != null && loopLit.lit > loopLit.w * 1.4, JSON.stringify(loopLit));
    // the tutorial is the site's, a page a chapter (scripts/build-site.mjs): an old link into the docs pane's tutorial
    // lands on its chapter's page at that part, its programs runnable cards, the bar's Tutorial lit, the next chapter a click on.
    // The site's pages are built from site/ (scripts/build-site.mjs), not kept in the repository: where they have not
    // been built the site's checks have nothing to look at, and saying so is better than failing
    const siteBuilt = await page.evaluate(async () => (await fetch("learn.html").catch(() => ({ ok: false }))).ok);
    await page.evaluate(() => { location.hash = "#docs/tutorial/02.1-Your-First-Beeps"; });
    await page.waitForFunction(() => location.pathname.endsWith("tutorial-02.html") && document.querySelector(".site-body:not([hidden]) .tut-page .qs-card .qs-transport"), null, { timeout: HANG }).catch(timedOut);
    const tut = await page.evaluate(() => { const b = document.querySelector(".site-body:not([hidden]) .tut-page"); return { at: location.pathname.split("/").pop() + location.hash, cards: b?.querySelectorAll(".qs-card .qs-transport").length ?? 0, title: document.getElementById("tut-02-1-your-first-beeps")?.querySelector(".sec-title")?.textContent, book: document.querySelector('#site-nav .ic-tab[data-tab="tutorial"]')?.classList.contains("active"), inHelp: [...document.querySelectorAll("#docs-pane .docs-tabs button")].some((t) => /tutorial/i.test(t.textContent)), next: b?.querySelector(".tut-step.next")?.textContent }; });
    check("the tutorial is the site's, a page a chapter: an old link lands at its part, runnable cards, the Tutorial tab lit, the next chapter on, and none in the help pane", tut.at === "tutorial-02.html#tut-02-1-your-first-beeps" && tut.cards > 0 && tut.title === "2.1 Your First Beeps" && tut.book && !tut.inHelp && /3 Samples/.test(tut.next ?? ""), JSON.stringify(tut));
    await page.evaluate(() => { location.hash = "#app"; });
    await page.waitForFunction(() => document.getElementById("info-card").hidden, null, { timeout: HANG }).catch(timedOut);
    if (siteBuilt) {
      const sp = await page.context().newPage();
      sp.setDefaultTimeout(HANG);
      await sp.goto(BASE + "tutorial-09.html");
      const siteCard = sp.locator(".site-body:not([hidden]) .qs-card", { hasText: "live_loop" }).first();
      await siteCard.locator(".qs-transport button").first().click().catch(() => {});
      const sounding = await sp.waitForFunction(() => document.querySelector(".site-body:not([hidden]) .qs-card .qs-transport.playing"), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
      // what the run's start changes is done before the watch: its loop's scope put on its live_loop line and drawn once
      // (ui/card.js cardLoopScopes), the page sounding (main.js showJobs), as for the quickstart card below, and the
      // scopes, the page's and the loop's, saying they have sound, which each does in the first frame it has some to
      // show (loopscope.js sayHeard)
      await sp.waitForFunction(() => document.querySelector(".site-body:not([hidden]) .qs-card .sp-loop-scope[data-painted][data-sound=on]") && document.body.classList.contains("sounding")
        && (document.getElementById("scope-canvas")?.dataset.sound ?? "on") === "on", null, { timeout: HANG }).catch(timedOut);
      const heardSite = await stillness(sp);
      // edited as it plays, its loop's scope stays on its live_loop line, as in the still code: the page's rule for its own
      // pictures (site.css .tut-part) must not reach the img CodeMirror puts beside a widget
      await siteCard.getByRole("button", { name: "Edit", exact: true }).click().catch(() => {});
      await siteCard.locator("[contenteditable=true] .sp-loop-scope").first().waitFor().catch(timedOut);
      const scopeLine = await siteCard.evaluate((card) => {
        const scope = card.querySelector("[contenteditable=true] .sp-loop-scope"), head = scope?.closest(".cm-line");
        const row = [...card.querySelectorAll("[contenteditable=true] .cm-line")].find((l) => l !== head && l.textContent.trim())?.getBoundingClientRect().height;
        if (!head || !row) return null;
        const h = head.getBoundingClientRect(), s = scope.getBoundingClientRect();
        return { loop: /^\s*live_loop\b/.test(head.textContent), row: Math.round(row), line: Math.round(h.height), scopeAt: Math.round(s.top - h.top) };
      }).catch(() => null);
      await siteCard.locator(".qs-transport button").nth(1).click().catch(() => {});
      await sp.close();
      check("the page stays still as a site page's card plays its live loop", sounding && still(heardSite), JSON.stringify({ sounding, heard: heardSite }));
      check("a site page's card, edited as it plays, keeps its loop's scope on the live_loop line, as in its still code", !!scopeLine?.loop && scopeLine.line < 1.5 * scopeLine.row && scopeLine.scopeAt < scopeLine.row, JSON.stringify(scopeLine));
      // The tutorial is a page of its own (site.css .tut-page), out of the old site stylesheet's reach (landing.css, whose
      // inline code was 0.6em and each coloured part of it 1.2em of that: the tutorial's code, put back to its words' size,
      // had its coloured parts a fifth bigger than its plain ones). A link and a highlighted word are the site's, as on
      // every page of it
      const words = await (async () => {
        const tp = await page.context().newPage();
        tp.setDefaultTimeout(HANG);
        await tp.goto(BASE + "tutorial-a.html");
        await tp.waitForSelector(".site-body:not([hidden]) .tut-part p > code span", { timeout: HANG }).catch(timedOut);
        const got = await tp.evaluate(() => {
          const body = document.querySelector(".site-body:not([hidden])");
          const size = (e) => getComputedStyle(e).fontSize;
          const spans = [...body.querySelectorAll(".tut-part :is(p, li) > code span")], off = spans.filter((s) => size(s) !== size(s.closest("code")));
          const colour = (v) => { const d = document.createElement("span"); d.style.color = `var(${v})`; body.append(d); const c = getComputedStyle(d).color; d.remove(); return c; };
          const a = body.querySelector(".tut-part p > a"), strong = body.querySelector(".tut-part p > strong");
          return { spans: spans.length, off: off.length, sizes: [...new Set(off.map((s) => `${size(s)} in ${size(s.closest("code"))}`))], link: !!a && getComputedStyle(a).color === colour("--Link"), strong: !!strong && getComputedStyle(strong).color === colour("--second") };
        }).catch(() => null);
        await tp.close();
        return got;
      })();
      check("a tutorial's inline code is one size, its coloured parts its words' as its plain ones are; its links and highlighted words the site's colours", words?.spans > 0 && words.off === 0 && words.link && words.strong, JSON.stringify(words));
      // The tutorial in a wide reading area is bigger (site.css: the whole of it, 19 of 15) and its column wider, and in a
      // narrower one neither; its cards' Play and Stop smaller than a quickstart card's, with no words
      // beside them; and a click in a zoomed card's code lands where it is made (CodeMirror allows for the zoom)
      const tutAt = async (width, height) => {
        const ctx = await browser.newContext({ ...HTTPS, viewport: { width, height } });
        ctx.setDefaultTimeout(HANG);
        const tp = await ctx.newPage();
        await tp.goto(BASE + "tutorial-02.html");
        await tp.waitForSelector(".site-body:not([hidden]) .tut-page .qs-card .qs-transport", { timeout: HANG }).catch(timedOut);
        const got = await tp.evaluate(() => {
          const card = [...document.querySelectorAll(".tut-part .qs-card")].find((c) => c.querySelector(".qs-card-title")?.textContent === "Release Phase");
          if (!card) return null;
          card.id = "tut-probe";
          card.scrollIntoView({ block: "center", behavior: "instant" });
          const part = card.closest(".tut-part"), area = card.closest(".tut-page").getBoundingClientRect();
          return { zoom: Number(getComputedStyle(part).zoom), column: Math.round(part.getBoundingClientRect().width), area: Math.round(area.width), ring: parseFloat(getComputedStyle(card.querySelector(".qs-transport")).getPropertyValue("--qs-scope")) };
        });
        return { ctx, tp, got };
      };
      const wide = await tutAt(1480, 790);
      let typed = null;
      if (wide.got) {
        await wide.tp.locator("#tut-probe .qs-card-action").first().click().catch(() => {});
        const at = await wide.tp.waitForFunction(() => {
          const content = document.querySelector("#tut-probe .cm-content"), walk = content && document.createTreeWalker(content, NodeFilter.SHOW_TEXT);
          for (let n = walk?.nextNode(); n; n = walk.nextNode()) {
            const i = n.data.indexOf("70");
            if (i >= 0) { const r = document.createRange(); r.setStart(n, i); r.setEnd(n, i + 1); const b = r.getBoundingClientRect(); return { x: b.left + 1, y: b.top + b.height / 2 }; }
          }
          return false;
        }, null, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
        if (at) {
          await wide.tp.mouse.click(at.x, at.y);
          await wide.tp.keyboard.type("X");
          typed = await wide.tp.evaluate(() => document.querySelector("#tut-probe .cm-content").textContent);
        }
      }
      await wide.ctx.close();
      const narrow = await tutAt(860, 720);   // under site.css's 880px
      await narrow.ctx.close();
      check("the tutorial in a wide reading area is bigger and its column half as wide again as in a narrower one; its Play and Stop smaller than a quickstart card's; a click in a zoomed card's code lands where it is made",
        Math.abs((wide.got?.zoom ?? 0) - 19 / 15) < 0.01 && narrow.got?.zoom === 1 && wide.got.column >= 1.5 * narrow.got.column && wide.got.column < wide.got.area && wide.got.ring === 52 && typed === "play X70",
        JSON.stringify({ wide: wide.got, narrow: narrow.got, typed }));
      // A short side column (a laptop with the Debug panel open): the scope gives up its height first,
      // to its least (40px) and no more than is needed, so that the log and the cues have a head and five lines each where the room allows, and
      // share what is left where it does not; in a column too short even for their heads at that, the scope gives up the
      // rest, and nothing is cut off at the foot. With the room, the scope is the height it always was.
      const side = async (width, height, debug) => {
        const ctx = await browser.newContext({ ...HTTPS, viewport: { width, height } });
        ctx.setDefaultTimeout(HANG);
        const sp = await ctx.newPage();
        await sp.goto(BASE + "code.html");
        await sp.waitForSelector("#log-section", { timeout: HANG });
        await settled(sp);
        if (debug) { await sp.evaluate(() => document.querySelector('[data-drawer="debug"]')?.click()); await settled(sp); }
        const got = await sp.evaluate(() => {
          const h = (id) => Math.round(document.getElementById(id).getBoundingClientRect().height);
          const col = document.getElementById("sidebar").getBoundingClientRect(), link = document.getElementById("link-section").getBoundingClientRect();
          const line = parseFloat(getComputedStyle(document.getElementById("log")).lineHeight);
          return { column: Math.round(col.height), scope: h("scope-container"), log: h("log-section"), cues: h("cue-section"), floor: Math.floor(30 + 14 + 5 * line), cut: Math.round(link.bottom - col.bottom) };
        });
        await ctx.close();
        return got;
      };
      const roomy = await side(1440, 900, false), laptop = await side(1440, 900, true), tiny = await side(817, 566, true);
      check("a short side column gives the log its five lines before the scope its height, a tiny one cuts nothing off, and a tall one is as it was",
        roomy.scope === 198 && roomy.log > roomy.floor && roomy.cues > roomy.floor
          && laptop.scope >= 40 && laptop.scope < roomy.scope && (laptop.scope === 40 || Math.abs(laptop.log + laptop.cues - 2 * laptop.floor) <= 3) && laptop.log >= laptop.floor && laptop.cues > 30 && laptop.cut <= 0
          && tiny.scope <= 40 && tiny.log >= 30 && tiny.cues >= 30 && tiny.cut <= 0,
        JSON.stringify({ roomy, laptop, tiny }));
      // A tip waits for the pointer to come to rest on its control (tooltip.js). Crossing the control's own parts on the
      // way (the lines of its icon: a pointer drifting on a trackpad) keeps the wait going rather than starting it again;
      // a click puts the tip away, and the pointer still resting there has it back after the wait, as native re-arms on
      // release (sonicpitooltip.cpp) — though not on a control whose menu the click opened, the menu being what is read
      const tips = await browser.newContext({ ...HTTPS, viewport: { width: 1440, height: 900 } });
      tips.setDefaultTimeout(HANG);
      const tp = await tips.newPage();
      await tp.goto(BASE + "tutorial-02.html");
      await tp.waitForSelector(".tut-part section.qs-card:not(.sp-card) .qs-card-head button", { timeout: HANG }).catch(timedOut);
      const tipUp = () => tp.evaluate(() => [...document.querySelectorAll(".sp-tip")].some((t) => !t.hidden));
      const edit = tp.locator(".tut-part section.qs-card:not(.sp-card)").first().getByRole("button", { name: "Edit", exact: true });
      await edit.scrollIntoViewIfNeeded().catch(() => {});
      // two points in the button: on a line of its icon (the path itself under the pointer), and beside the icon. Whole
      // pixels, 2 px inside the edges: WebKit on Linux moves the pointer to whole pixels, so a point 1 px inside the
      // corner found at a fraction of a pixel landed on the card head, outside the button's rounded corner
      const spots = await edit.evaluate((b) => {
        const r = b.getBoundingClientRect(), hit = (want) => {
          for (let x = Math.ceil(r.left) + 2; x < r.right - 2; x++) for (let y = Math.ceil(r.top) + 2; y < r.bottom - 2; y++) if (want(document.elementFromPoint(x, y))) return [x, y];
          return null;
        };
        return { on: hit((e) => e?.tagName === "path"), off: hit((e) => e === b) };
      }).catch(() => null);
      const tipCase = { spots: !!(spots?.on && spots?.off), drifting: null, afterClick: null, menuOpened: null };
      // From here this page runs on Playwright's fake clock. The tooltip's timers (tooltip.js: 1500 ms hover delay,
      // 300 ms warm window, setTimeout and performance.now) only advance when the test calls tp.clock.runFor(ms), so
      // each step below is an exact number of milliseconds on any machine. Do not use waitForFunction on this page
      // after this point: it polls on requestAnimationFrame, which is also on the fake clock.
      const t0 = Date.now();
      await tp.clock.install({ time: t0 });
      await tp.clock.pauseAt(t0 + 1000);
      if (tipCase.spots) {
        await tp.mouse.move(5, 5); await tp.clock.runFor(400);   // past the warm window, with no tip pending
        tipCase.drifting = false;
        // 20 moves 90 ms apart inside the button: 1800 ms in all, so the 1500 ms delay must run out on the way
        for (let i = 0; i < 20 && !tipCase.drifting; i++) { const [x, y] = i % 2 ? spots.on : spots.off; await tp.mouse.move(x, y); await tp.clock.runFor(90); tipCase.drifting = await tipUp(); }
        await tp.mouse.down(); await tp.mouse.up();   // Edit: the card's editor
        const hiddenByClick = !(await tipUp());
        await tp.clock.runFor(1600);                   // the pointer still rests there: the tip is back after the delay
        tipCase.afterClick = hiddenByClick && await tipUp();
        await tp.mouse.down(); await tp.mouse.up();   // and back to its code
      }
      // Moving off a button before its tooltip shows and back onto it starts the 1500 ms wait again. tooltip.js used to
      // leave `pending` set when pointerout cleared the timer, so arm() skipped the button and the tooltip never showed
      let cameBack = null;
      if (tipCase.spots) {
        const away = await edit.evaluate((b) => {   // a point left of the button with no tooltip under it
          const r = b.getBoundingClientRect();
          for (let dx = 40; dx < 400; dx += 10) {
            const x = Math.round(r.left - dx), y = Math.round(r.top + r.height / 2), e = document.elementFromPoint(x, y);
            if (x > 0 && e && !e.closest("button, a, [data-tip], [title]")) return [x, y];
          }
          return null;
        });
        if (away) {
          await tp.mouse.move(...away); await tp.clock.runFor(400);
          await tp.mouse.move(...spots.off); await tp.clock.runFor(1200);   // on the button for 1200 ms: under the 1500 ms delay
          const early = await tipUp();
          await tp.mouse.move(...away); await tp.clock.runFor(150);
          await tp.mouse.move(...spots.off);
          await tp.clock.runFor(1499);
          const before = await tipUp();                                    // 1 ms short of the delay: still no tip
          await tp.clock.runFor(20);
          cameBack = !early && !before && await tipUp();
        }
      }
      const palette = tp.locator("#site-nav .sn-theme");
      if (await palette.count()) {
        await tp.mouse.move(5, 5); await tp.clock.runFor(400);
        const pb = await palette.boundingBox();
        await tp.mouse.move(pb.x + pb.width / 2, pb.y + pb.height / 2);
        await tp.mouse.down(); await tp.mouse.up();   // its menu opens
        await tp.clock.runFor(2000);
        tipCase.menuOpened = await tp.evaluate(() => ({ open: document.querySelector("#site-nav .sn-theme").getAttribute("aria-expanded"), tip: [...document.querySelectorAll(".sp-tip")].some((t) => !t.hidden) }));
      }
      await tips.close();
      check("a tip comes to a pointer drifting over its control's icon, comes back to one resting there after a click, and stays off a menu the click opened",
        tipCase.drifting === true && tipCase.afterClick === true && tipCase.menuOpened?.open === "true" && tipCase.menuOpened.tip === false, JSON.stringify(tipCase));
      check("tooltip shows after moving off its button and back before the wait ends",
        cameBack === true, JSON.stringify({ cameBack }));
      // A card's Edit, pressed with the card at the window's foot and its code out of view below, leaves the page where
      // it is. On Safari 26 and later CodeMirror focuses without preventScroll and puts back by hand what the focus
      // scrolled (@codemirror/view 6.38.5): a scroller whose CSS scrolls smoothly glides back, the page lurching down
      // and up again under the pointer. What scrolls on purpose says how (info.js toSection), so no scroller does.
      // Watched from the press until the card's editor has taken the focus (ui/card.js setEditing) and two frames more:
      // with no scroller that scrolls smoothly, whatever the focus scrolls, and any putting back, is instant and seen by
      // then. That no scroller the card is in scrolls smoothly is read, not timed: it is what a glide would need
      const pressed = await (async () => {
        const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1728, height: 900 } });
        ctx.setDefaultTimeout(HANG);
        const ep = await ctx.newPage();
        await ep.goto(BASE + "tutorial-02.html");
        await ep.waitForSelector(".tut-part section.qs-card:not(.sp-card) .qs-card-head button", { timeout: HANG }).catch(timedOut);
        const card = ep.locator(".tut-part section.qs-card:not(.sp-card)").first();
        const at = await card.evaluate((c) => {
          const s = c.closest(".ic-main");
          s.scrollTo({ top: s.scrollTop + c.getBoundingClientRect().top - (innerHeight - 140), behavior: "instant" });
          return { head: Math.round(c.getBoundingClientRect().top), scrollTop: Math.round(s.scrollTop) };
        }).catch(() => null);
        const box = at && await card.getByRole("button", { name: "Edit", exact: true }).boundingBox().catch(() => null);
        if (!box) { await ctx.close(); return { at, box: null }; }
        await ep.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
        // armed before the press, in the page: every scroll of the card's scroller heard, until the focus and two frames
        await ep.evaluate((hang) => {
          const c = document.querySelector(".tut-part section.qs-card:not(.sp-card)"), s = c.closest(".ic-main"), from = s.scrollTop;
          let moved = 0;
          const look = () => { moved = Math.max(moved, Math.abs(s.scrollTop - from)); };
          s.addEventListener("scroll", look, { passive: true });
          window.__pressWatch = new Promise((resolve) => {
            const guard = setTimeout(() => resolve({ moved: Math.round(moved), hung: "the card's editor did not take the focus" }), hang);
            // the editor's focus, not the button's (a press may focus Edit itself first)
            const focused = (ev) => {
              if (!ev.target.closest?.(".cm-editor")) return;
              c.removeEventListener("focusin", focused);
              requestAnimationFrame(() => requestAnimationFrame(() => {
                clearTimeout(guard);
                look();
                s.removeEventListener("scroll", look);
                const smooth = [];
                for (let e = s; e; e = e.parentElement) if (getComputedStyle(e).scrollBehavior === "smooth") smooth.push(e.id || String(e.className) || e.tagName);
                resolve({ moved: Math.round(moved), smooth });
              }));
            };
            c.addEventListener("focusin", focused);
          });
        }, HANG);
        await ep.mouse.down(); await ep.mouse.up();
        const watched = await ep.evaluate(() => window.__pressWatch);
        const focused = await card.evaluate((c) => !!document.activeElement?.closest(".cm-content") && c.contains(document.activeElement));
        await ctx.close();
        return { at, ...watched, focused };
      })();
      check("a tutorial card's Edit, pressed with its code below the window, leaves the page where it is as its editor takes the focus",
        !pressed.hung && pressed.moved === 0 && pressed.smooth?.length === 0 && pressed.focused === true, JSON.stringify(pressed));
      // A scroll puts a tip away when it moves the control the tip is for, and not when it comes back to where it was in
      // one go, as CodeMirror's focus does on Safari 26 and later (tooltip.js): there and back again in one task, the
      // scroll event a browser fires for it finds the control where it was
      const scrolled = await (async () => {
        const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1728, height: 900 } });
        ctx.setDefaultTimeout(HANG);
        const sp2 = await ctx.newPage();
        await sp2.goto(BASE + "tutorial-02.html");
        await sp2.waitForSelector(".tut-part section.qs-card:not(.sp-card) .qs-card-head button", { timeout: HANG }).catch(timedOut);
        const edit = sp2.locator(".tut-part section.qs-card:not(.sp-card)").first().getByRole("button", { name: "Edit", exact: true });
        await edit.scrollIntoViewIfNeeded().catch(() => {});
        const box = await edit.boundingBox().catch(() => null);
        if (!box) { await ctx.close(); return { box: null }; }
        await sp2.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
        const r = { shown: await sp2.waitForFunction(() => [...document.querySelectorAll(".sp-tip")].some((t) => !t.hidden), null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; }) };
        const after = (move) => sp2.evaluate((move) => new Promise((done) => {
          const s = document.querySelector(".tut-part section.qs-card:not(.sp-card)").closest(".ic-main"), was = s.scrollTop;
          s.scrollTo({ top: was + 300, behavior: "instant" });
          if (!move) s.scrollTo({ top: was, behavior: "instant" });
          requestAnimationFrame(() => requestAnimationFrame(() => done([...document.querySelectorAll(".sp-tip")].some((t) => !t.hidden))));
        }), move);
        r.upAfterThereAndBack = await after(false);
        r.upAfterAMove = await after(true);
        await ctx.close();
        return r;
      })();
      check("a scroll puts a tip away when it moves the tip's control, and leaves it when it comes back to where it was in one go",
        scrolled.shown === true && scrolled.upAfterThereAndBack === true && scrolled.upAfterAMove === false, JSON.stringify(scrolled));
    }

    // quickstart cards
    await openPane("quickstart");
    await page.waitForSelector("#quickstart-pane .qs-card", { timeout: HANG });
    // The pane settles first: the cards are dealt again a frame after it opens (main.js setPanel) and again as its room
    // takes its size (quickstart.js, a ResizeObserver), each time a new intro card and Start, and a Start focused before
    // that loses its focus. Those come on frames and with the drawer's own motion, which settled() waits out
    await settled(page);
    // a deck opens on its intro card, its words and Start (quickstart.js introCard): Start deals the first card
    const intro = await page.evaluate(() => ({ words: document.querySelector("#quickstart-pane .qs-intro .qs-desc-lead")?.textContent ?? "", start: !!document.querySelector("#quickstart-pane .qs-start") }));
    // from the keyboard, as a screen reader user would: focus goes to the card dealt, not back to the page
    if (intro.start) await page.locator("#quickstart-pane .qs-start").press("Enter");
    await page.waitForSelector("#quickstart-pane .qs-card .qs-run", { timeout: HANG }).catch(timedOut);
    check("a deck opens on its intro card, its words and Start, which deals the first card", intro.words.length > 0 && intro.start && (await page.locator("#quickstart-pane .qs-card .qs-run").count()) > 0, JSON.stringify(intro));
    const dealtFocus = await page.evaluate(() => { const a = document.activeElement, id = a?.getAttribute("aria-labelledby"); return { group: a?.getAttribute("role"), name: id ? document.getElementById(id)?.textContent : null, first: document.querySelector("#quickstart-pane .qs-card:not(.qs-intro) .qs-card-title")?.textContent }; });
    check("Start keeps focus in the cards: on the card it dealt, a group named by its title", dealtFocus.group === "group" && dealtFocus.name && dealtFocus.name === dealtFocus.first, JSON.stringify(dealtFocus));
    await page.locator("#quickstart-pane .qs-card .qs-run:not(.qs-stop)").first().click();
    // through the boot if this is the first sound, then the card's own run, which is short. Play and Stop are a pair of
    // icon buttons (ui/card.js createTransport): the transport wears "playing" and Stop comes live while it sounds
    const playing = () => page.evaluate(() => {
      const t = document.querySelector("#quickstart-pane .qs-card .qs-transport");
      return `${t.classList.contains("playing")}/${!t.querySelector(".qs-stop").disabled}`;
    });
    const isPlaying = (want) => page.waitForFunction((w) => document.querySelector("#quickstart-pane .qs-card .qs-transport")?.classList.contains("playing") === w, want, { timeout: HANG }).catch(timedOut);
    const cardStates = [];
    await isPlaying(true);
    cardStates.push(await playing());
    await isPlaying(false);
    cardStates.push(await playing());
    check("a quickstart card plays and returns to Play when done", cardStates[0] === "true/true" && cardStates[1] === "false/false", cardStates.join(" → "));
    await page.locator("#quickstart-pane .qs-card .qs-card-insert").first().click();
    check("a card inserts at the cursor", (await page.evaluate(() => window.sonicPi.editor.getCode())).includes("play 60"));
    // a card's live loops have their scopes, as the editor's do (ui/card.js cardLoopScopes): the Live Loops deck's first
    // card, played, draws its loop's sound on its live_loop line. A page of its own, the deck reached (its tab shows
    // only then), as a learner coming back to it has it
    await page.evaluate(() => { localStorage.setItem("sp-quickstart-deck", "3"); localStorage.setItem("sp-quickstart-reached", "3"); localStorage.setItem("sp-quickstart-shown", JSON.stringify({ 3: 1 })); });
    const qp = await page.context().newPage();
    qp.setDefaultTimeout(HANG);
    await qp.goto(BASE + "#app");
    await qp.waitForFunction(() => /ready|Error/.test(document.getElementById("status-engine")?.textContent ?? ""), null, { timeout: HANG });
    if (!(await qp.evaluate(() => document.body.dataset.drawer))) await qp.click("#btn-help");
    if ((await qp.evaluate(() => document.body.dataset.drawer)) !== "quickstart") await qp.click("#drawer-rail button[data-drawer='quickstart']");
    // the deck's cards dealt and settled (as above), then its Continue, which the intro has on the deck's first page
    await qp.waitForSelector("#quickstart-pane .qs-card", { timeout: HANG }).catch(timedOut);
    await settled(qp);
    if (await qp.locator("#quickstart-pane .qs-start").count()) await qp.locator("#quickstart-pane .qs-start").click().catch(() => {});
    const loopCard = qp.locator("#quickstart-pane .qs-card:not(.qs-intro)", { hasText: "live_loop" }).first();
    await loopCard.locator(".qs-transport button").first().click().catch(() => {});
    const loopScope = await qp.waitForFunction(() => document.querySelector("#quickstart-pane .qs-card:not(.qs-intro) .sp-loop-scope[data-painted]")?.closest(".cm-line")?.textContent.trim() ?? false, null, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
    // the pointer moves on from Play, onto the card's code: one left resting on a control has its tip back after the
    // wait, by design (tooltip.js), and what is watched here is the page as the loop plays
    const cardCode = await loopCard.locator(".cm-content").first().boundingBox();
    if (cardCode) await qp.mouse.move(cardCode.x + cardCode.width - 4, cardCode.y + cardCode.height - 4);
    // its flashes before its stillness: the first sound heard adds the card's flash shapes and sizes its rings, once, and
    // its scope can be painted before that
    const cardLit = await flashWatch(qp, "card");   // the Kick: live_loop :kick do / sample :bd_haus / sleep 1 / end
    const heardCard = await stillness(qp);
    // and opened to edit as it plays: its lines flash in its editor now, not over its block (ui/card.js flash)
    const editBtn = loopCard.locator(".qs-card-edit");
    const editing = (await editBtn.count()) > 0 && await editBtn.click().then(() => true).catch(() => false);
    // The card's editor is mounted and its loop scope has painted once (ui/card.js setEditing), before stillness().
    if (editing) await qp.waitForFunction(() => document.querySelector("[contenteditable=true] .sp-loop-scope[data-painted]") || [...document.querySelectorAll("*")].some((e) => e.shadowRoot?.querySelector("[contenteditable=true] .sp-loop-scope[data-painted]")), null, { timeout: HANG }).catch(timedOut);
    const editedLit = await flashWatch(qp, "card");
    const heardEdited = await stillness(qp);
    await loopCard.locator(".qs-transport button").nth(1).click().catch(() => {});
    await qp.close();
    check("a quickstart card's live loop has its scope on its line while it plays", /^live_loop :\w+ do/.test(loopScope ?? ""), String(loopScope));
    // In the Clockwork style a playing loop's lines are held lit (alive-lines.js), and a hit on a held line ticks its
    // edge and leaves its brightness where it rests: a watch can go by with no fade started at all. Any that is
    // started is Flash fade long; how a lit line fades over time is the editor's fake-clock check's, by the same code
    // (flash-fade.js flashCore).
    const cardFades = [...(cardLit.holds ?? []), ...(editedLit.holds ?? [])];
    check("a quickstart card lights its loop's header, its sound and its end together, round just their code, as the editor does, any fade over Flash fade, and so it does as it is edited",
      litAsNative(cardLit, 4) && litAsNative(editedLit, 4) && cardFades.every((d) => d === FLASH_FADE.ms), JSON.stringify({ cardLit, editedLit }));
    check("the page stays still as a quickstart card's live loop plays, and as it is edited playing", still(heardCard) && editing && still(heardEdited), JSON.stringify({ heard: heardCard, editing, heardEdited }));

    // themes: the bar's palette, not the preferences
    const themePrefsShut = await openPrefs(page);
    check("the preferences leave the colour theme to the bar's palette", !themePrefsShut && await page.evaluate(() => ![...document.querySelectorAll("#prefs-pane h3")].some((h) => /theme/i.test(h.textContent)) && !document.querySelector("#prefs-pane .scheme-btn")), JSON.stringify(themePrefsShut ?? ""));
    await page.click("#site-nav .sn-theme");
    await page.waitForSelector("#theme-menu:not([hidden]) .scheme-btn", { timeout: HANG });
    // the theme follows the OS until a scheme is picked (theme.js), and headless is a light OS: the scheme to click is
    // any one painted in a Background that is not the one already on the page
    const ground = () => page.evaluate(() => getComputedStyle(document.body, "::before").backgroundColor);   // the page's; the body's own is the bars' grey, for Safari (ui/second-bar.css)
    const before = await ground();
    const other = await page.evaluate((bg) => [...document.querySelectorAll(".scheme-btn")].findIndex((b) => getComputedStyle(b).backgroundColor !== bg), before);
    if (other >= 0) await page.locator(".scheme-btn").nth(other).click();
    const after = await ground();
    check("choosing a native scheme in the bar's palette repaints the page", other >= 0 && before !== after, `${before} → ${after}`);
    // a keyboard's keys stand out in every scheme: the instrument pages' and the completion popup's. Each key a tile
    // (style.css .sp-key: a black key drawn by its ::before, a white key's fill by its ::after over its edge), its black
    // keys at WCAG's 3:1 against its white keys, for what tells
    // one control from the next, and the darker of the two, as on a piano: in a dark scheme they had been the lighter,
    // and the keyboard read inverted (Sam, 13 Dec 2026)
    const unseenKeys = await page.evaluate(() => {
      const t = window.sonicPi.theme, was = t.settings().scheme;
      const host = document.createElement("div");
      host.innerHTML = '<div class="sp-piano sp-piano-large"><button class="sp-key sp-key-white"><span class="sp-key-label">a</span></button><button class="sp-key sp-key-black"><span class="sp-key-label">w</span></button></div>'
        + '<div class="sp-cpiano"><div class="sp-piano"><button class="sp-key sp-key-white"></button><button class="sp-key sp-key-black"></button></div></div>';
      document.body.append(host);
      const out = [], fill = (k) => t.parseColour(getComputedStyle(k, k.classList.contains("sp-key-white") ? "::after" : "::before").backgroundColor), BLACK = { r: 0, g: 0, b: 0, a: 1 };
      for (const { id } of t.schemes()) {
        t.set({ scheme: id });
        for (const [name, sel] of [["instrument", ".sp-piano-large"], ["popup", ".sp-cpiano"]]) {
          const white = fill(host.querySelector(`${sel} .sp-key-white`)), blackFill = fill(host.querySelector(`${sel} .sp-key-black`));
          const black = t.contrastRatio(blackFill, white), darker = t.contrastRatio(blackFill, BLACK) < t.contrastRatio(white, BLACK);
          if (black < 3 || !darker) out.push(`${id} ${name}: black keys ${black.toFixed(2)} from the white${darker ? "" : ", and the lighter"}`);
          // the instrument's keys carry the QWERTY letters that play them: text, so 4.5:1 on their key
          const labels = [...host.querySelectorAll(`${sel} .sp-key-label`)].map((l) => t.contrastRatio(t.parseColour(getComputedStyle(l).color), fill(l.parentElement)));
          if (labels.some((r) => r < 4.5)) out.push(`${id} ${name}: letters ${labels.map((r) => r.toFixed(2)).join(", ")}`);
        }
      }
      host.remove();
      t.set({ scheme: was });
      return out;
    });
    check("a keyboard's keys can be seen in every colour scheme, on the instrument pages and in the completion popup, the black keys the darker", unseenKeys.length === 0, unseenKeys.join(" | "));
    // A control's outline (--Button: every chip and tab, every popup's border, the home page's App and Plugin) can be
    // seen in every scheme: WCAG's 3:1 for what tells a control apart, on every ground it sits on, the page's bands
    // and a popup's. Native colours Signal's and Phosphor's buttons as their ground, so taken as it is the outline
    // vanished there, and the home page's ways stopped looking like buttons (28 November 2026). Measured on a border
    // drawn as a popup's is (--pop-border: 2px solid var(--Button)), which must be there to measure; not on a chip,
    // whose border fades over 0.15s from one scheme's colour to the next and would be read mid-fade.
    const unseenOutlines = await page.evaluate(() => {
      const t = window.sonicPi.theme, was = t.settings().scheme;
      const host = document.createElement("div");
      host.innerHTML = '<div class="outline-probe" style="border: var(--pop-border); width: 40px; height: 20px"></div>';
      document.body.append(host);
      const out = [];
      for (const { id } of t.schemes()) {
        t.set({ scheme: id });
        const drawn = getComputedStyle(host.querySelector(".outline-probe"));
        if (drawn.borderTopStyle === "none" || parseFloat(drawn.borderTopWidth) < 1) { out.push(`${id}: no outline drawn to measure`); continue; }
        const edge = t.parseColour(drawn.borderTopColor);
        for (const ground of ["PaneBackground", "surface1", "surface2", "Background"]) {
          const r = t.contrastRatio(edge, t.parseColour(getComputedStyle(document.documentElement).getPropertyValue(`--${ground}`)));
          if (r < 3) out.push(`${id} on ${ground}: ${r.toFixed(2)}`);
        }
      }
      host.remove();
      t.set({ scheme: was });
      return out;
    });
    check("a control's outline can be seen in every colour scheme: 3:1 on every ground it sits on", unseenOutlines.length === 0, unseenOutlines.join(" | "));
    await page.keyboard.press("Escape");
    check("Escape puts the palette's menu away, the focus back on its button", await page.evaluate(() => document.getElementById("theme-menu").hidden && document.activeElement?.classList.contains("sn-theme")));

    // share
    await setCode("live_loop :shared do\n  play 72\n  sleep 1\nend");
    await page.context().grantPermissions(["clipboard-read", "clipboard-write"]).catch(() => {});
    await page.click("#btn-share");
    await page.waitForFunction(() => location.hash.startsWith("#code="), null, { timeout: HANG }).catch(timedOut);
    // Save and Share, as native's: a buffer is its name and nothing else; the link's two ways side by side, then its
    // QR code, then its file; and Show link only shows it, nothing selected, Copy link being the copy
    const panelSays = await page.evaluate(() => ({
      step: document.querySelector("#link-menu .sm-step")?.textContent,
      label: document.getElementById("link-menu").getAttribute("aria-label"),
      name: !!document.querySelector("#link-menu #sm-name"),
      acts: [...document.querySelectorAll("#link-menu .sm-act")].map((b) => b.dataset.act).join(" "),
    }));
    check("the panel is Save and Share: a buffer's name, the link's two ways side by side",
      panelSays.step === "Save and Share" && panelSays.label === "Save and Share" && panelSays.name && panelSays.acts === "copy show qr file", JSON.stringify(panelSays));
    await page.click("#link-menu .sm-act[data-act=show]");
    const shown = await page.evaluate(() => { const f = document.querySelector("#link-menu .sm-url"); return f ? { focused: document.activeElement === f, selected: f.selectionEnd - f.selectionStart } : null; });
    check("Show link shows the link, focused and nothing in it selected", shown?.focused && shown.selected === 0, JSON.stringify(shown));
    await page.click("#link-menu .sm-act[data-act=show]");   // pressed again: what it is, back
    const url = await page.evaluate(() => location.href);
    const page2 = await browser.newPage(HTTPS);
    page2.setDefaultTimeout(HANG);
    await page2.goto(url);
    await page2.waitForFunction(() => window.sonicPi?.editor.getCode().includes(":shared"), null, { timeout: HANG }).catch(timedOut);
    check("the share link restores the program", (await page2.evaluate(() => window.sonicPi?.editor.getCode() ?? "")).includes("live_loop :shared"));
    await page2.close();
    // another buffer shown while the panel is open closes it, as native's: what it shows, and what its name field names,
    // is the buffer it opened on; the focus stays with the code the buffer is shown in
    const shareOpen = () => page.evaluate(() => !document.getElementById("link-menu").hidden);
    const wasOpen = await shareOpen();
    const from = await page.evaluate(() => window.sonicPi.workspace.active);
    await page.evaluate((i) => window.sonicPi.workspace.showBuffer((i + 1) % window.sonicPi.workspace.size), from);
    check("another buffer shown closes the Share panel, the focus left in the code", wasOpen && !(await shareOpen())
      && await page.evaluate(() => window.sonicPi.editor.view.hasFocus), `open before: ${wasOpen}`);
    await page.evaluate((i) => window.sonicPi.workspace.showBuffer(i), from);

    // ── the page does not grow, Run after Run ──
    // A page of its own with its panel closed, and one program run 110 times. By the 70th Run every list that holds
    // its last so many is full (the log keeps 150 lines in the document), so 40 more Runs must leave the page with
    // the elements it had: every element counted by what it is and where, through the shadow roots. What a screen
    // reader is told is left out: a line a Run, taken out by its age (announce.js), so its count follows the pace.
    // The log's lines are counted as lines, whatever each says: a Run's "=>" line holds one more element than a
    // sound's line, and which of the two the oldest line kept happens to be follows the pace too (seen in WebKit:
    // the same 150 lines, one "=>" line fewer and one sound's line more).
    // Found by a ten hour soak: the Logs pane drew a line a Run while closed, up to its 5000 lines a source.
    {
      const gp = await browser.newPage({ ...HTTPS, viewport: { width: 1400, height: 900 } });
      gp.setDefaultTimeout(HANG);
      await gp.addInitScript(() => { try { localStorage.clear(); localStorage.setItem("sp-help-seen", "true"); } catch {} });
      await gp.goto(BASE + "#app");
      await gp.waitForFunction(() => /ready|Error/.test(document.getElementById("status-engine").textContent), null, { timeout: HANG });
      const drawer = () => gp.evaluate(() => document.body.dataset.drawer);
      const showing = await drawer();
      if (showing) await gp.click(`#drawer-rail button[data-drawer='${showing}']`);   // a pane's rail button closes it
      const census = () => gp.evaluate(() => {
        const one = (e) => e.tagName.toLowerCase() + (e.id ? "#" + e.id : "") + (typeof e.className === "string" && e.className ? "." + e.className.trim().split(/\s+/).join(".") : "");
        const where = (el) => { const up = []; for (let e = el, i = 0; e?.nodeType === 1 && i < 4; e = e.parentElement ?? e.getRootNode().host, i++) up.unshift(one(e)); return up.join(" > "); };
        const counts = {};
        const walk = (root) => { for (const el of root.querySelectorAll("*")) { if (el.closest(".sr-news")) continue; const said = el.closest("#log .shadow-pane > *"); if (said && said !== el) continue; const w = said ? "a line of the log" : where(el); counts[w] = (counts[w] ?? 0) + 1; if (el.shadowRoot) walk(el.shadowRoot); } };
        walk(document);
        return counts;
      });
      // a Run is done with when its sound has gone to the engine: a count, not a wait
      const runs = async (n) => {
        for (let i = 0; i < n; i++) {
          const sent = await gp.evaluate(() => window.sonicPi.session?.bridge?.sent ?? 0);
          await gp.click("#btn-run");
          await gp.waitForFunction((before) => (window.sonicPi.session?.bridge?.sent ?? 0) > before, sent, { timeout: HANG }).catch(timedOut);
        }
      };
      const logLines = () => gp.evaluate(() => document.getElementById("logs-pane").shadowRoot.querySelectorAll(".logs-line").length);
      await gp.evaluate(() => window.sonicPi.editor.setCode("play 60, release: 0.05, amp: 0"));
      await runs(70);
      // A Run leaves marks that pass: the editor's flash (a line's wash and dot while it is lit, flash-fade.js), the
      // gutter's (sp-run-flash, editor.js flash), and a tip that comes up under a resting pointer; and the body's
      // `sounding`, a second past the last sound and changed only when the status is next read (main.js showJobs,
      // refreshJobs), and a status bar message until its timer clears it. A count taken among them holds whichever were
      // showing, so the page is counted at rest: the pointer away, each of them waited out by its own state, and the
      // runs ended. Counted again two frames later, a page at rest counts the same: a difference is a mark not named
      // here, said in the check. (The Run button keeps the class of its last flash, run-flash-a or -b by turns, main.js
      // flashRunButton: both counts come after an even number of Runs, 70 and 110, so it is the same in both.)
      const changes = (from, to) => [...new Set([...Object.keys(from), ...Object.keys(to)])].filter((w) => (to[w] ?? 0) !== (from[w] ?? 0)).map((w) => `${(to[w] ?? 0) - (from[w] ?? 0) > 0 ? "+" : ""}${(to[w] ?? 0) - (from[w] ?? 0)} ${w}`);
      const atRest = async () => {
        await gp.mouse.move(5, 5);
        await flashQuiet(gp);
        await gp.waitForFunction(() => {
          const cm = document.querySelector("#editor-mount").shadowRoot.querySelector(".cm-editor");
          return !cm.classList.contains("sp-run-flash") && !window.sonicPi.statusMessageShowing
            && !document.querySelector(".sp-tip:not([hidden])") && !(window.sonicPi.session.status().runs ?? []).length;
        }, null, { timeout: HANG }).catch(timedOut);
        const first = await census();
        await twoFrames(gp);
        const counts = await census();
        return { counts, moving: changes(first, counts) };
      };
      const full = await atRest(), drawnClosed = await logLines();
      await runs(40);
      const after = await atRest();
      const grew = changes(full.counts, after.counts), moving = [...full.moving, ...after.moving];
      const total = (c) => Object.values(c).reduce((a, b) => a + b, 0);
      check("40 more Runs of a program leave the page with the elements it had", (await drawer()) === "" && grew.length === 0 && moving.length === 0,
        `${total(full.counts)} elements, then ${total(after.counts)}${grew.length ? `: ${grew.slice(0, 6).join("; ")}` : ""}${moving.length ? `; not at rest when counted: ${moving.slice(0, 6).join("; ")}` : ""}`);
      // the Threads pane: its table lists the threads of the last few seconds, so drawn while closed it holds a row
      // or two more or fewer by the moment it is counted; closed, it draws none of them
      const threadRows = (c) => Object.entries(c).filter(([w]) => /insight-table[^>]* > table > tbody > tr\.jump$/.test(w)).reduce((n, [, k]) => n + k, 0);   // a thread's row; the empty table's one line is not
      check("the Threads pane draws no rows while it is closed", threadRows(full.counts) === 0 && threadRows(after.counts) === 0, `${threadRows(full.counts)} rows after 70 Runs, ${threadRows(after.counts)} after 110`);
      // the Logs pane: nothing drawn while it is closed, and all of it there when it is opened
      check("the Logs pane draws nothing while it is closed", drawnClosed === 0 && (await logLines()) === 0, `${drawnClosed} lines drawn after 70 Runs, ${await logLines()} after 110`);
      await gp.click("#btn-help");   // the pane last shown, its rail with it
      if ((await drawer()) !== "logs") await gp.click("#drawer-rail button[data-drawer='logs']");
      await gp.waitForFunction(() => document.getElementById("logs-pane").shadowRoot.querySelectorAll(".logs-line").length >= 110, null, { timeout: HANG }).catch(timedOut);
      const drawnOpen = await logLines();
      check("opened, the Logs pane shows what was said while it was closed", drawnOpen >= 110, `${drawnOpen} lines for 110 Runs`);
      await gp.click("#drawer-rail button[data-drawer='logs']");
      await runs(10);
      const kept = await gp.evaluate(() => ["GUI", "Runtime", "Host", "SuperSonic"].reduce((n, source) => n + window.sonicPi.logs.recent(source, 5000).length, 0));
      check("closed again, it draws no more and still keeps what is said", (await drawer()) === "" && (await logLines()) === drawnOpen && kept >= drawnOpen + 10,
        `${await logLines()} lines drawn where ${drawnOpen} were, ${kept} kept for 10 more Runs`);
      await gp.close();
    }

    // ── files: loaded and dropped, as native's (set-bundle.js isSet, workspace.js, editor.js) ──
    // A fresh page of its own: what arrives makes sets, which the checks above don't want. Its storage is cleared once,
    // not on the reload below, which is the point of that check.
    const fp = await browser.newPage(HTTPS);
    fp.setDefaultTimeout(HANG);
    const fileErrors = [];
    fp.on("pageerror", (e) => fileErrors.push(e.message));
    await fp.addInitScript(() => { try { if (!sessionStorage.getItem("sp-check-cleared")) { localStorage.clear(); localStorage.setItem("sp-help-seen", "true"); sessionStorage.setItem("sp-check-cleared", "1"); } } catch {} });
    await fp.goto(BASE + "#app");
    await fp.waitForFunction(() => window.sonicPi?.workspace, null, { timeout: HANG });
    const ws = () => fp.evaluate(() => { const w = window.sonicPi.workspace; return { set: w.set().name, sets: w.sets().length, active: w.active, name: w.bufferName(w.active), texts: Array.from({ length: w.size }, (_, i) => w.text(i)) }; });
    // A file picked to Load: the page reads it, then it arrives (main.js: Load, arrive). Waited for by what it does,
    // `arrived(arg)` in the page: the state the check after it reads
    const load = async (file, text, arrived, arg) => {
      await fp.setInputFiles("#load-file", { name: file, mimeType: "text/plain", buffer: Buffer.from(text) });
      await fp.waitForFunction(arrived, arg, { timeout: HANG }).catch(timedOut);
    };
    // The slot a drag shows taken away (drop-preview.js): once a drop has been read and acted on, whatever it did (the
    // code put in, a set opened, or nothing), the slot goes with it
    const slotGone = () => fp.waitForFunction(() => !window.sonicPi.editor.view.contentDOM.querySelector(".sp-drop-slot"), null, { timeout: HANG }).catch(timedOut);
    // a file dropped on the code, as the desktop drops one: dragged in where the code starts (a slot shows where it will
    // land), let go there, and the slot waited out. True when the slot showed before the drop: one that never came
    // would be gone at once, and the wait for it to go would wait for nothing
    const drop = async (file, bytes) => {
      const shown = await fp.evaluate(({ file, bytes }) => {
        const view = window.sonicPi.editor.view, dt = new DataTransfer();
        dt.items.add(new File([new Uint8Array(bytes)], file));
        const r = view.contentDOM.getBoundingClientRect();
        const send = (kind) => view.contentDOM.dispatchEvent(new DragEvent(kind, { dataTransfer: dt, clientX: r.left + 2, clientY: r.top + 2, bubbles: true, cancelable: true, composed: true }));
        send("dragenter"); send("dragover");
        const shown = !!view.contentDOM.querySelector(".sp-drop-slot");
        send("drop");
        return shown;
      }, { file, bytes: [...bytes] });
      await slotGone();
      return shown;
    };
    const DRUMS = "sample :bd_haus\nsleep 0.5\n";
    await load("drums.rb", DRUMS, (text) => { const w = window.sonicPi.workspace; return w.text(w.active) === text; }, DRUMS);   // its name comes with it (workspace.js openProgram)
    let w = await ws();
    check("a file of code loads into a free buffer, named after the file", w.texts[w.active] === DRUMS && w.name === "drums", JSON.stringify({ active: w.active, name: w.name }));
    // Loaded again with another buffer showing, so that showing its buffer is something the page does, and is waited for
    // (workspace.js openProgram); then the copies counted
    const drumsAt = w.active;
    await fp.evaluate((i) => { const w = window.sonicPi.workspace; w.showBuffer((i + 1) % w.size); }, drumsAt);
    await load("drums.rb", DRUMS, (i) => window.sonicPi.workspace.active === i, drumsAt);
    w = await ws();
    check("the same file loaded again shows its buffer: no second copy", w.active === drumsAt && w.texts.filter((t) => t.startsWith("sample :bd_haus")).length === 1, JSON.stringify({ active: w.active, drumsAt }));
    const setNamed = (name) => window.sonicPi.workspace.set().name === name;
    await load("hand made.sonicpi", "#-- buffer 2\r\nplay 62\r\n", setNamed, "hand made");
    w = await ws();
    check("a .sonicpi file opens as a set, header or not, as native opens it", w.set === "hand made" && w.texts[2] === "play 62", JSON.stringify({ set: w.set, b2: w.texts[2] }));
    await load("gig.txt", "#-- Sonic Pi Set v1\n#-- meta {\"current\":1,\"zooms\":[2,2,2,2,2,2,2,2,2,2]}\n#-- buffer 1\nplay 70\n", setNamed, "gig");
    w = await ws();
    check("a set saved under another name opens as a set, told by its header", w.set === "gig" && w.texts[1] === "play 70" && w.active === 1, JSON.stringify({ set: w.set, active: w.active }));
    await load("blank.sonicpi", "#-- Sonic Pi Set v1\n#-- meta {\"current\":0,\"name\":\"Blank Slate\",\"zooms\":[2,2,2,2,2,2,2,2,2,2]}\n", setNamed, "Blank Slate");
    w = await ws();
    check("a set whose buffers are all empty opens", w.set === "Blank Slate", w.set);
    const setsBefore = w.sets;
    // refused: what is waited for is the refusal said in the Host log (main.js arrive), after which nothing more comes of it
    await load("newer.sonicpi", "#-- Sonic Pi Set v9\n#-- buffer 0\nplay 1\n", (file) => window.sonicPi.logs.recent("Host", 20).some((l) => l.includes(`${file} could not be opened`)), "newer.sonicpi");
    w = await ws();
    check("a set from a newer Sonic Pi is refused as a set, not loaded as code", w.sets === setsBefore && !w.texts.some((t) => t.includes("Sonic Pi Set v9")), JSON.stringify({ sets: w.sets }));

    await fp.evaluate(() => window.sonicPi.editor.setCode("play 60\n"));
    const riffShown = await drop("riff.rb", Buffer.from("play 72\n"));
    check("a file of code dropped on the code goes in where it is dropped", riffShown && (await fp.evaluate(() => window.sonicPi.editor.getCode())) === "play 72\nplay 60\n", JSON.stringify(await fp.evaluate(() => window.sonicPi.editor.getCode())));
    await fp.evaluate(() => window.sonicPi.editor.setCode("play 60\n"));
    const kickShown = await drop("kick.wav", Buffer.from([0x52, 0x49, 0x46, 0x46, 0, 0, 0, 0, 0x57, 0x41, 0x56, 0x45, 1, 2, 3, 4]));
    check("a file that isn't text dropped on the code puts nothing in", kickShown && (await fp.evaluate(() => window.sonicPi.editor.getCode())) === "play 60\n", `slot shown before the drop: ${kickShown}`);
    // ── a drag shown where it will land (drop-preview.js) ──
    // The events a drag makes over the code with the pointer at height `y`. They carry one file, or nothing when it is
    // a card of the page's own that is carried (the editor knows a card by ui/card.js's word, not by the drag's data).
    const WAV = [0x52, 0x49, 0x46, 0x46, 0, 0, 0, 0, 0x57, 0x41, 0x56, 0x45, 1, 2, 3, 4];
    const dragAt = (kinds, y, file = "kick 01.wav", bytes = WAV, type = "") => fp.evaluate(({ kinds, y, file, bytes, type }) => {
      const view = window.sonicPi.editor.view, dt = new DataTransfer();
      if (file) dt.items.add(new File([new Uint8Array(bytes)], file, { type }));   // its kind, as the system says it of a real file ("" where it knows none)
      const x = view.contentDOM.getBoundingClientRect().left + 80;
      for (const kind of kinds) view.contentDOM.dispatchEvent(new DragEvent(kind, { dataTransfer: dt, clientX: x, clientY: y, bubbles: true, cancelable: true, composed: true }));
      // whether the code set off to make room, seen at once: by the time it is next looked at it may have arrived
      window.__gliding = [...view.contentDOM.children, ...view.dom.querySelectorAll(".cm-gutterElement")].some((part) => part.getAnimations().length > 0);
    }, { kinds, y, file, bytes, type });
    // The slot: its name, its code, the line it stands before (by its number, one past the last for the end, and by its
    // text), whether that line's number stands level with it, whether the code is on its way to make room, and how far
    // the slot's middle is from height `y` once everything has arrived.
    const slotNow = (y = 0) => fp.evaluate((y) => {
      const view = window.sonicPi.editor.view, el = view.contentDOM.querySelector(".sp-drop-slot");
      if (!el) return null;
      const next = el.nextElementSibling, title = el.querySelector(".sp-drop-title");
      const line = next ? view.state.doc.lineAt(view.posAtDOM(next)).number : view.state.doc.lines + 1;
      const number = next && [...view.dom.querySelectorAll(".cm-lineNumbers .cm-gutterElement")].find((g) => g.textContent === String(line));
      const parts = [...view.contentDOM.children, ...view.dom.querySelectorAll(".cm-gutterElement")];
      const gliding = window.__gliding === true;
      const level = !number || Math.abs(number.getBoundingClientRect().top - next.getBoundingClientRect().top) < 2;
      for (const part of parts) for (const a of part.getAnimations()) a.finish();
      const box = el.querySelector(".sp-drop").getBoundingClientRect();
      return { title: title?.textContent ?? "", cut: !!title && title.scrollWidth > title.clientWidth, code: [...el.querySelectorAll(".sp-drop-line")].map((l) => l.textContent).join("\n"), line, before: next?.textContent ?? null, level, gliding, off: Math.abs((box.top + box.bottom) / 2 - y) };
    }, y);
    const lineHeight = () => fp.evaluate(() => window.sonicPi.editor.view.defaultLineHeight);
    // The pointer brought to where the slot stands before line `n`: put near it, then moved by as many lines as the
    // slot is out, since a line of pointer travel is one gap. The height the pointer ends at.
    const dragTo = async (n, { enter = false, file = "kick 01.wav", bytes = WAV, type = "" } = {}) => {
      let y = await fp.evaluate((n) => { const v = window.sonicPi.editor.view; return v.documentTop + v.lineBlockAt(v.state.doc.line(Math.min(n, v.state.doc.lines)).from).top; }, n);
      await dragAt(enter ? ["dragenter", "dragover"] : ["dragover"], y, file, bytes, type);
      const at = (await slotNow())?.line;
      if (at != null && at !== n) { y += (n - at) * await lineHeight(); await dragAt(["dragover"], y, file, bytes, type); }
      return y;
    };
    const LOOPS = "use_bpm 120\n\nlive_loop :drums do\n  sample :bd_haus\n  sleep 0.5\nend\n";
    const codeNow = () => fp.evaluate(() => window.sonicPi.editor.getCode());
    await fp.evaluate((code) => window.sonicPi.editor.setCode(code), LOOPS);
    // In the plugin, which tells the page the paths of what is dragged over it and dropped on it (bridge.js): a
    // stand-in gives them here, and is gone afterwards.
    await fp.evaluate(() => { window.__sonicPiPlugin = { dragging: ["/Users/me/samples/kick 01.wav"], droppedPaths: async (files) => files.map((f) => `/Users/me/samples/${f.name}`) }; });
    let at = await dragTo(6, { enter: true });   // before "end": inside the loop, after "  sleep 0.5"
    let slot = await slotNow(at);
    check("in the plugin, a sample dragged over the code is shown where it will land: named, as the line it will make, indented to the loop it is in, the code untouched",
      slot?.title === "kick 01.wav" && !slot.cut && slot.code === "  sample \"/Users/me/samples/kick 01.wav\"" && slot.before === "end" && (await codeNow()) === LOOPS, JSON.stringify(slot));
    check("the slot is held by its middle, under the pointer, and the line below it keeps its number level with it", slot?.off <= (await lineHeight()) * 0.75 && slot.level, JSON.stringify(slot));
    at = await dragTo(1);
    slot = await slotNow(at);
    check("the slot follows the pointer to another gap, and takes that gap's indentation", slot?.code === "sample \"/Users/me/samples/kick 01.wav\"" && slot.before === "use_bpm 120" && slot.level, JSON.stringify(slot));
    at = await dragTo(5);                         // before "  sleep 0.5": after "  sample :bd_haus"
    await dragAt(["drop"], at);
    await slotGone();   // the paths are asked for (the plugin's droppedPaths), then the line goes in and the slot with it
    const landedCode = await codeNow();
    const caretAtEnd = await fp.evaluate(() => { const s = window.sonicPi.editor.view.state, l = s.doc.lineAt(s.selection.main.head); return s.selection.main.empty && s.selection.main.head === l.to && l.text.endsWith("kick 01.wav\""); });
    check("let go, the sample goes in on a line of its own where it was shown, the caret at its end, and the slot is gone",
      landedCode === LOOPS.replace("  sample :bd_haus\n", "  sample :bd_haus\n  sample \"/Users/me/samples/kick 01.wav\"\n") && caretAtEnd && (await slotNow()) === null, JSON.stringify(landedCode));
    await fp.keyboard.press(process.platform === "darwin" ? "Meta+z" : "Control+z");
    check("one undo takes out what a drag put in", (await codeNow()) === LOOPS, JSON.stringify(await codeNow()));
    at = await dragTo(3, { enter: true });
    const shownAgain = (await slotNow()) !== null;
    await dragAt(["dragleave"], at);
    check("a drag that leaves the editor leaves nothing shown and the code as it was", shownAgain && (await slotNow()) === null && (await codeNow()) === LOOPS);

    // The slot follows the pointer like water: a line of travel is a gap, down and back up, from the first step,
    // however tall what is carried, and the code glides out of its way. (Told by its own box, a slot that lands under
    // the pointer would not move again until the pointer had crossed all of it: the taller the card, the further.)
    await fp.evaluate(() => window.sonicPi.editor.setCode(Array.from({ length: 24 }, (_, i) => `play ${60 + i}`).join("\n") + "\n"));
    for (const [what, paths] of [["a sample", ["/s/kick.wav"]], ["six samples at once", ["/s/a.wav", "/s/b.wav", "/s/c.wav", "/s/d.wav", "/s/e.wav", "/s/f.wav"]]]) {
      await fp.evaluate((paths) => { window.__sonicPiPlugin = { dragging: paths }; }, paths);
      const step = await lineHeight();
      let y = await dragTo(6, { enter: true });
      // the walk starts with the pointer on the slot's middle, where the slot is held (drop-preview.js landingAt): from
      // there each line of travel lands on a gap, half a line from the edges between gaps, whatever the slot's height.
      // From a line's top, the slot's height decided how near an edge the pointer started: six samples' slot started it
      // 0.43px past one, within STICK, where the slot rightly holds for a step, and every step after landed the same
      await slotNow(y);   // the code's glide finished: the slot stands where it stays
      y = await fp.evaluate(() => { const r = window.sonicPi.editor.view.contentDOM.querySelector(".sp-drop-slot").getBoundingClientRect(); return (r.top + r.bottom) / 2; });
      await dragAt(["dragover"], y);
      const trail = [(await slotNow(y))];
      for (const way of [1, -1]) for (let i = 0; i < 10; i++) { y += way * step; await dragAt(["dragover"], y); trail.push(await slotNow(y)); }
      const moves = trail.slice(1).map((s, i) => s.line - trail[i].line);
      check(`dragging ${what}, every line the pointer travels moves the slot one gap, down and back up, with no stretch where it will not move`,
        moves.slice(0, 10).every((m) => m === 1) && moves.slice(10).every((m) => m === -1), JSON.stringify(moves));
      check(`dragging ${what}, the slot stays under the pointer, its numbers level, and the code glides out of its way`,
        trail.every((s) => s.off <= step * 0.75 && s.level) && trail.slice(1).every((s) => s.gliding), JSON.stringify(trail.map((s) => [Math.round(s.off), s.level, s.gliding])));
      await dragAt(["dragleave"], y);
    }
    // The plugin on Windows is told the paths only with the drop (bridge.js: WebView2 hands the files over then), so
    // while they hover the page knows how many files there are and each one's kind, no more: a sound is shown as the
    // line it will make, its path still to come (drop.js draggedKinds)
    await fp.evaluate((code) => window.sonicPi.editor.setCode(code), LOOPS);
    await fp.evaluate(() => { window.__sonicPiPlugin = { droppedPaths: async (files) => files.map((f) => `C:\\samples\\${f.name}`) }; });
    const sound = { type: "audio/wav" };
    at = await dragTo(6, { enter: true, ...sound });
    slot = await slotNow(at);
    check("drop preview, plugin with no paths while hovering (Windows): an audio file shows \"1 sound\" and an indented sample \"…\" line",
      slot?.title === "1 sound" && slot.code === "  sample \"…\"" && slot.before === "end" && slot.level && (await codeNow()) === LOOPS, JSON.stringify(slot));
    await dragAt(["drop"], at, "kick 01.wav", WAV, sound.type);
    await slotGone();
    check("drop preview, plugin with no paths while hovering (Windows): the drop inserts sample \"C:/samples/kick 01.wav\" at the previewed line",
      (await codeNow()) === LOOPS.replace("  sleep 0.5\n", "  sleep 0.5\n  sample \"C:/samples/kick 01.wav\"\n") && (await slotNow()) === null, JSON.stringify(await codeNow()));
    await fp.evaluate(() => { delete window.__sonicPiPlugin; });
    await fp.evaluate((code) => window.sonicPi.editor.setCode(code), LOOPS);

    // In a browser the page is told of a file being dragged only that it is one, and its kind: the slot says how many
    // there are and stands where they will land. A sound is called one, and is shown no line, as it will put none in
    at = await dragTo(3, { enter: true, ...sound });
    slot = await slotNow(at);
    check("drop preview, browser: an audio file shows \"1 sound\" and no code line", slot?.title === "1 sound" && slot.code === "" && slot.before === "live_loop :drums do" && slot.level, JSON.stringify(slot));
    await dragAt(["drop"], at, "kick 01.wav", WAV, sound.type);
    await slotGone();   // taken away once the file has been read and found to put nothing in: the code is then as it stays
    check("drop preview, browser: dropping an audio file inserts nothing and removes the preview", (await codeNow()) === LOOPS && (await slotNow()) === null, JSON.stringify(await codeNow()));
    const riff = { file: "riff.rb", bytes: [...Buffer.from("play 72\n")] };
    at = await dragTo(3, { enter: true, ...riff });
    slot = await slotNow(at);
    check("drop preview, browser: a file shows \"1 file\" at the line where it will be inserted", slot?.title === "1 file" && slot.code === "" && slot.before === "live_loop :drums do" && slot.level, JSON.stringify(slot));
    await dragAt(["drop"], at, riff.file, riff.bytes);
    await slotGone();
    check("a file of code dropped there goes in on lines of its own, as it is", (await codeNow()) === LOOPS.replace("live_loop :drums do", "play 72\nlive_loop :drums do"), JSON.stringify(await codeNow()));

    // A QuickStart card dragged by its handle is shown the same way, by its name and as its code (ui/card.js carries
    // it: a page is shown nothing of a drag's data before the drop, its own drags included).
    await fp.evaluate((code) => window.sonicPi.editor.setCode(code), LOOPS);
    if (!(await fp.evaluate(() => document.body.dataset.drawer))) await fp.click("#btn-help");
    if ((await fp.evaluate(() => document.body.dataset.drawer)) !== "quickstart") await fp.click("#drawer-rail button[data-drawer='quickstart']");
    await fp.waitForSelector("#quickstart-pane .qs-card", { timeout: HANG });
    await settled(fp);   // the cards dealt again as the pane opens and takes its room, as for the app page's deck above
    if (await fp.locator("#quickstart-pane .qs-start").count()) await fp.locator("#quickstart-pane .qs-start").press("Enter");
    await fp.waitForSelector("#quickstart-pane .qs-card .qs-card-drag", { timeout: HANG }).catch(timedOut);
    await settled(fp);   // and the card dealt in (its qs-deal animation, style.css), by the animation's own end
    // the handle's own dragstart and dragend: what it is carrying, by its name and as text
    const handle = (kind) => fp.evaluate((kind) => {
      const h = document.querySelector("#quickstart-pane .qs-card .qs-card-drag"), dt = new DataTransfer();
      h.dispatchEvent(new DragEvent(kind, { dataTransfer: dt, bubbles: true, cancelable: true, composed: true }));
      return { title: h.closest(".qs-card").dataset.title, text: dt.getData("text/plain") };
    }, kind);
    const card = { file: null };
    const dealt = await handle("dragstart");
    at = await dragTo(7, { enter: true, ...card });   // before the empty last line: after the loop
    slot = await slotNow(at);
    check("a card dragged over the code is shown where it will land, by its whole name, as its code", dealt.title.length > 0 && slot?.title === dealt.title && !slot.cut && `${slot.code}\n` === dealt.text && slot.level, JSON.stringify({ slot, dealt }).slice(0, 300));
    await dragAt(["drop"], at, null);   // a card's code goes in as the drop is handled (drop-preview.js): nothing to wait for
    await handle("dragend");
    check("let go, the card's code goes in on lines of its own, and the slot is gone", (await codeNow()) === LOOPS + dealt.text && (await slotNow()) === null, JSON.stringify(await codeNow()).slice(0, 200));
    await handle("dragstart");
    await dragTo(1, { enter: true, ...card });
    const cardShown = (await slotNow()) !== null;
    await handle("dragend");
    check("a card let go anywhere but the code leaves nothing shown and the code as it was", cardShown && (await slotNow()) === null && (await codeNow()) === LOOPS + dealt.text);
    await fp.click("#drawer-rail button[data-drawer='quickstart']");   // the pane shut again, as the checks below found it
    await drop("dropped.sonicpi", Buffer.from("#-- Sonic Pi Set v1\n#-- buffer 0\nplay 80\n"));
    await fp.waitForFunction(setNamed, "dropped", { timeout: HANG }).catch(timedOut);   // opened as the read file arrives (main.js onSetDropped, arrive)
    w = await ws();
    check("a set dropped on the code opens as a set, nothing put in the code", w.set === "dropped" && w.texts[0] === "play 80", JSON.stringify({ set: w.set, b0: w.texts[0] }));

    // the share panel puts the link in the address bar: the page reloaded there shows the code once, not twice
    await fp.evaluate(() => window.sonicPi.editor.setCode("live_loop :once do\n  play 66\n  sleep 1\nend\n"));
    await fp.click("#btn-share");
    await fp.waitForFunction(() => location.hash.startsWith("#code="), null, { timeout: HANG }).catch(timedOut);
    await fp.reload();
    await fp.waitForFunction(() => window.sonicPi?.workspace, null, { timeout: HANG });
    // loadFromHash removes "#code=" from the address once it has taken the program in (main.js)
    await fp.waitForFunction(() => !location.hash.startsWith("#code="), null, { timeout: HANG }).catch(timedOut);
    w = await ws();
    check("a shared link's page reloaded shows its code once", w.texts.filter((t) => t.includes(":once")).length === 1, `${w.texts.filter((t) => t.includes(":once")).length} buffers have it`);
    // links: the codec is native's own (app/sharelink, here as wasm from runtime/), so the links native writes open
    // here, and the ones the web wrote before it (on fflate) still do. Each from a page opened on it, as a chat's link
    // opens one; then one dropped on the code, from another page.
    const opened = async (link, pred) => {
      await fp.goto(new URL(`code.html#code=${link}`, BASE).href);
      return fp.waitForFunction(pred, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    };
    check("a link the web wrote before the codec was native's (fflate) opens", await opened("1QypHIFdtQYsQAA",
      () => { const w = window.sonicPi?.workspace; return w && Array.from({ length: w.size }, (_, i) => w.text(i)).includes("live_loop :drums do\n  sample :bd_haus, amp: 2\n  sleep 0.5\nend\n"); }));
    check("a set's link native wrote opens as a set", await opened("1I9YdRhBrQZYpVSjFIqw2xWt1B2iIB9neOhABOuMmuxIoafzgAQA",
      () => { const w = window.sonicPi?.workspace; return w && w.text(2) === "#-- tricky\nplay 3\n" && w.active === 2; }));
    await fp.evaluate(() => {
      const view = window.sonicPi.editor.view, dt = new DataTransfer();
      dt.setData("text/uri-list", "https://sonic-pi.net/code.html#code=1Y2ZkZmJmVqhQqAcA");
      const r = view.contentDOM.getBoundingClientRect();
      view.contentDOM.dispatchEvent(new DragEvent("drop", { dataTransfer: dt, clientX: r.left + 2, clientY: r.top + 2, bubbles: true, cancelable: true, composed: true }));
    });
    const droppedLink = await fp.waitForFunction(() => { const w = window.sonicPi.workspace; return Array.from({ length: w.size }, (_, i) => w.text(i)).includes("\u0001\u0002\u0003 x \u007f"); }, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
    check("a Sonic Pi link dropped on the code opens, its URL not put in", droppedLink && !(await fp.evaluate(() => window.sonicPi.editor.getCode().includes("#code="))));
    // the Share panel's QR code, read off the page by a decoder of its own (as a phone's camera would): the link in
    // it opens the buffer's code
    const shared = "live_loop :scanned do\n  play 64\n  sleep 0.5\nend\n";
    await fp.evaluate((c) => window.sonicPi.editor.setCode(c), shared);
    await fp.click("#btn-share");
    await fp.click(".sm-act[data-act=qr]");
    const pixels = await fp.waitForSelector("canvas.sm-qr", { timeout: HANG }).then(() => fp.evaluate(() => {
      const c = document.querySelector("canvas.sm-qr"), d = c.getContext("2d").getImageData(0, 0, c.width, c.height);
      return { w: c.width, h: c.height, data: Array.from(d.data) };
    }), (e) => { timedOut(e); return null; });
    const scannedUrl = pixels && jsQR(Uint8ClampedArray.from(pixels.data), pixels.w, pixels.h)?.data;
    let scannedCode = null;
    try { scannedCode = scannedUrl && decodeCode(scannedUrl); } catch {}
    check("the Share panel's QR code scans as the buffer's link", scannedCode === shared, String(scannedUrl).slice(0, 80));
    await fp.keyboard.press("Escape");
    check("no uncaught errors loading and dropping files", fileErrors.filter((m) => !/ResizeObserver loop/.test(m)).length === 0, fileErrors.slice(0, 3).join(" | "));
    await fp.close();

    // the flight recorder: samples every clock, marks moments, reports. A report holds the programs running and the
    // records within three seconds of a mark, so a program is run here and its sounds waited for. Whatever an
    // earlier check happened to leave playing is not relied on. Its samples are counted as they are taken (its own
    // listeners, flight.js on), from before the Run until there are enough, with the engine's and the runtime's
    // readings in them as the program plays: how many the report holds would be how long the page had been open.
    await setCode("live_loop :flight do\n  play 60, amp: 0.1\n  sleep 0.25\nend");
    await page.evaluate(() => {
      const n = window.__flightSamples = { all: 0, engine: 0, runtime: 0 };
      window.__flightOff = window.sonicPi.flight.on((e) => {
        if (e.type !== "sample") return;
        n.all++;
        if (e.sample.engine && !e.sample.engine.error) n.engine++;
        if (e.sample.runtime?.ticks > 0) n.runtime++;
      });
    });
    const sentBeforeFlight = await page.evaluate(() => window.sonicPi.session.bridge.sent);
    await page.click("#btn-run");
    await page.waitForFunction((b) => window.sonicPi.session.bridge.sent >= b + 3, sentBeforeFlight, { timeout: HANG }).catch(timedOut);
    await page.waitForFunction(() => { const n = window.__flightSamples; return n.all > 50 && n.engine > 10 && n.runtime > 10; }, null, { timeout: HANG }).catch(timedOut);
    const flight = await page.evaluate(() => {
      const f = window.sonicPi.flight, n = window.__flightSamples;
      window.__flightOff();
      f.mark("heard", "check");
      const r = f.report();
      return { samples: n.all, withEngine: n.engine, withRuntime: n.runtime, kept: r.samples.length,
        heard: r.marks.some((m) => m.kind === "heard"), errors: r.marks.filter((m) => m.kind === "recorder-error").length, programs: r.programs.length, records: r.records.length,
        sounds: f.summary(0).sounds };
    });
    check("the flight recorder samples the engine, the runtime and the page", flight.samples > 50 && flight.kept >= flight.samples && flight.withEngine > 10 && flight.withRuntime > 10 && flight.errors === 0 && flight.sounds > 0, JSON.stringify(flight));
    check("a flight report carries the marks, the programs and the records", flight.heard && flight.programs > 0 && flight.records > 0, JSON.stringify(flight));
    await page.click("#btn-stop");
    // keyboard shortcuts: native's keymaps, pressed, and its shortcut editor
    const keymap = await page.evaluate(() => ({ platform: window.sonicPi.keys.platform, mode: window.sonicPi.keys.mode }));
    const meta = keymap.platform === "mac" ? "Meta" : "Alt";     // native's Meta: Cmd on a Mac, Alt elsewhere
    check("the keymap is native's own for the platform", keymap.mode === (keymap.platform === "mac" ? "mac" : "win"), JSON.stringify(keymap));
    await setCode("play 60");
    await caretToEnd();
    await page.keyboard.press(`${meta}+/`);
    check("native's Comment key comments the line", (await page.evaluate(() => window.sonicPi.editor.getCode())) === "# play 60");
    await page.evaluate(() => window.sonicPi.keys.setMode("emacs"));
    await setCode("hello world");
    await page.evaluate(() => { const v = window.sonicPi.editor.view; v.focus(); v.dispatch({ selection: { anchor: 3 } }); });
    await page.keyboard.press("Control+e");
    check("Emacs Live's Ctrl+E goes to the end of the line", (await page.evaluate(() => window.sonicPi.editor.view.state.selection.main.head)) === 11);
    await page.evaluate(() => window.sonicPi.shortcuts.open());
    await page.click(".sc-row[data-id='Run'] .sc-key");
    await page.click("[data-role='customise']");
    await page.keyboard.press(`${meta}+k`);
    await page.click(".sc-row[data-id='Stop'] .sc-key");
    await page.keyboard.press(`${meta}+k`);
    await page.waitForSelector(".sc-clash", { timeout: HANG }).catch(timedOut);
    const clashChoices = await page.locator(".sc-clash button").allTextContents();
    await page.click("[data-role='reassign']").catch(() => {});
    const custom = await page.evaluate(() => ({ mode: window.sonicPi.keys.mode, ...window.sonicPi.keys.custom }));
    check("the shortcut editor records a key, and a key in use offers Reassign, Keep both or Cancel",
      clashChoices.length === 3 && custom.mode === "custom" && custom.base === "emacs" && custom.keys.Stop === "Meta+K" && custom.keys.Run === "" && Object.keys(custom.keys).length === 2, JSON.stringify(custom));
    const [download] = await Promise.all([page.waitForEvent("download"), page.click(".sc-foot button:has-text('Export')")]);
    const ini = await (await import("node:fs/promises")).readFile(await download.path(), "utf8");
    check("the shortcut editor exports native's .ini", ini === "[General]\nbase=emacs\nRun=\nStop=Meta+K\n", JSON.stringify(ini));
    await page.setInputFiles(".sc-foot input[type=file]", { name: "v5-keyboard-shortcuts.ini", mimeType: "text/plain", buffer: Buffer.from("[General]\nbase=win\nScope=CtrlShift+O\n") });
    await page.waitForFunction(() => window.sonicPi.keys.custom.base === "win", null, { timeout: HANG }).catch(timedOut);
    check("the shortcut editor imports native's .ini", (await page.evaluate(() => window.sonicPi.keys.custom.keys.Scope)) === "CtrlShift+O");
    await page.keyboard.press("Escape");
    check("Escape closes the shortcut editor", !(await page.evaluate(() => window.sonicPi.shortcuts.isOpen)));
    await page.evaluate(() => { window.sonicPi.keys.setCustom({}); window.sonicPi.keys.setMode(window.sonicPi.keys.platform === "mac" ? "mac" : "win"); });

    // WebKit hands the page its own "ResizeObserver loop completed with undelivered notifications" as an uncaught
    // error, where Chromium keeps it to the console: it is the layout taking a second pass to settle (the site card
    // opening, main.js placeInfo), not a throw of ours. It is not counted, but it is always said, so it cannot hide.
    const settling = pageErrors.filter((m) => /ResizeObserver loop/.test(m)), thrown = pageErrors.filter((m) => !/ResizeObserver loop/.test(m));
    check("no uncaught errors on the app page", thrown.length === 0, [...thrown.slice(0, 3), ...(settling.length ? [`${settling.length} ResizeObserver loop notices, not counted`] : [])].join(" | "));
    await page.close();

    // ── the spec browser ──
    const specs = await browser.newPage(HTTPS);
    specs.setDefaultTimeout(HANG);
    const specErrors = [];
    specs.on("pageerror", (e) => specErrors.push(e.message));
    await specs.goto(new URL("specs.html", BASE).href);
    await specs.waitForFunction(() => /mruby|no in-browser/.test(document.getElementById("engineBadge").textContent), null, { timeout: HANG });
    await specs.click("#evalAll");
    // Every spec evaluated, however long the whole takes: the page says each one done ("Evaluated n/N", specs.html), and
    // the hang guard is on each next one, not on all of them, until it says All
    for (let done = 0; ;) {
      const now = await specs.waitForFunction((done) => {
        const s = document.getElementById("status").textContent, n = /^Evaluated (\d+)\//.exec(s)?.[1];
        return /^All /.test(s) ? "all" : n != null && Number(n) > done ? n : false;
      }, done, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
      if (now == null || now === "all") break;
      done = Number(now);
    }
    const all = await specs.locator("#status").textContent();
    check("the spec browser evaluates every spec on mruby", /pass/.test(all), all);
    check("no uncaught errors on the spec page", specErrors.length === 0, specErrors.slice(0, 3).join(" | "));

    // ── the site: every page a whole document that reads without a script; with one, a page to page in the one
    // document, the address following (scripts/build-site.mjs, app/src/info.js) ──
    if (siteBuilt) {
      const PAGES = ["index.html", "examples.html", "learn.html", "support.html"];
      const bare = await browser.newContext({ ...HTTPS, javaScriptEnabled: false, viewport: { width: 1280, height: 900 } });
      bare.setDefaultTimeout(HANG);
      const nb = await bare.newPage();
      const unread = [];
      for (const f of PAGES) {
        await nb.goto(BASE + f);
        const seen = await nb.evaluate(() => ({ title: document.title, sections: document.querySelectorAll(".ic-main article[id]").length, list: document.querySelectorAll(".ic-side a[href^='#']").length, text: document.querySelector("#info-body").innerText.length }));
        if (!seen.sections || !seen.list || seen.text < 500) unread.push(`${f} ${JSON.stringify(seen)}`);
      }
      check("every page of the site reads without a script: its sections, its list, its words", !unread.length, unread.join(" | ") || `${PAGES.length} pages`);
      await nb.goto(BASE + "learn.html#talks");
      // Polled from Node with until() and no page, because with JavaScript disabled the page runs no requestAnimationFrame
      // or setTimeout callbacks: each ask is the wait.
      const atTalks = () => nb.evaluate(() => { const t = document.getElementById("talks").getBoundingClientRect().top; return t >= -2 && t < innerHeight / 2; });
      const nativeAnchor = await until(atTalks);
      check("without a script an anchor is the browser's own: learn.html#talks opens at Talks", nativeAnchor);
      await bare.close();

      // the home page's live synth, under Code. Music. Live.: the docs pane's instrument, its keys fitted to their room
      const home = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
      home.setDefaultTimeout(HANG);
      await home.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
      await home.goto(BASE + "index.html#synths-to-code");
      await home.waitForSelector(".home-synth.live .sp-key", { timeout: HANG }).catch(timedOut);
      const synth = await home.evaluate(() => { const h = document.querySelector(".home-synth"), box = h?.querySelector(".pg-piano"); return { live: !!h?.classList.contains("live"), synth: /use_synth (:\w+)/.exec(h?.querySelector(".qs-card-body")?.innerText ?? "")?.[1], dials: h?.querySelectorAll(".dial").length ?? 0, fits: !!box && box.scrollWidth <= box.clientWidth + 1 }; });
      check("the home page has a live synth in its own section, Synths as Code: keys that fit, and its dials", synth.live && synth.synth === ":pluck" && synth.dials > 4 && synth.fits, JSON.stringify(synth));
      await home.close();

      {
        // The home page's picture, in Code. Music. Live. after the hero: the app in a frame, playing Blockgame with no
        // sound once it is scrolled to (kept in view while it starts: the page puts itself back at its top as it opens).
        // On a phone: homeDemoChecks
        const wide = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        wide.setDefaultTimeout(HANG);
        await wide.goto(BASE + "index.html");
        await wide.waitForFunction(() => { document.querySelector("#see-it-running .showcase")?.scrollIntoView({ block: "center" }); return document.querySelector("#see-it-running .showcase iframe")?.contentWindow?.document.getElementById("status-engine")?.textContent.trim().startsWith("running"); }, null, { timeout: HANG }).catch(timedOut);
        const shown = await wide.evaluate(() => {
          const w = document.querySelector("#see-it-running .showcase iframe")?.contentWindow;
          let code = null;
          for (const el of w?.document.getElementById("main")?.querySelectorAll("*") ?? []) { const cm = el.shadowRoot?.querySelector(".cm-content"); if (cm?.offsetParent) { code = cm.textContent.slice(0, 18); break; } }
          return { code, silent: !!w && !w.spAudioContext, statements: document.querySelectorAll("#for-whom .facet-list li").length };
        });
        check("the home page shows the app in a frame on a wide screen, once scrolled to, playing Blockgame with no press and no sound", shown.code === "# Coded by DJ_Dave" && shown.silent && shown.statements === 4, JSON.stringify(shown));
        // a view chosen, then Sound on: the piece starts again out loud in the view chosen, not the one it opened on (the
        // picture, its own data-view the view it opens on, was counted among its view buttons and pressed with Sound on)
        await wide.click('#see-it-running .showcase-views [data-view="processes"]');
        await wide.click("#see-it-running .showcase-sound");
        const kept = await wide.waitForFunction(() => { try { const w = document.querySelector("#see-it-running .showcase iframe")?.contentWindow, pane = w?.document.getElementById("insight-pane"), r = pane?.shadowRoot ?? pane; return w && w.spAudioContext && w.document.getElementById("status-engine")?.textContent.trim().startsWith("running") ? r?.querySelector("[data-view].active")?.dataset.view ?? false : false; } catch { return false; } }, null, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
        const host = await wide.evaluate(() => { const h = document.querySelector("#see-it-running .showcase"); return { pressed: h.getAttribute("aria-pressed"), active: h.classList.contains("active") }; });
        check("a view chosen, Sound on starts the piece out loud in that view; the picture is not one of its own view buttons", kept === "processes" && host.pressed == null && !host.active, JSON.stringify({ view: kept, ...host }));
        await wide.click("#see-it-running .showcase-sound").catch(() => {});
        await wide.close();
      }
      // A page on Playwright's fake clock from before it opens (on a page of its own: the clock cannot be taken off; and
      // no waitForFunction on it after, as that waits on frames, which the clock holds). onClock stops the clock before
      // the page is there. stepUntil steps it a frame (16 ms) at a time until `ready` holds in the page: whatever the page
      // waits on as it opens (frames, timers) is stepped, so a check times what follows from a moment the page itself
      // took, not from how far the clock moved meanwhile. openStepped opens the page and steps it so. Each gives up at
      // HANG and says false, for the check after it to report.
      const onClock = async (p) => { const t0 = Date.now(); await p.clock.install({ time: t0 }); await p.clock.pauseAt(t0 + 1000); };
      const stepUntil = async (p, ready) => !!(await until(async () => (await p.evaluate(ready).catch(() => false)) || void (await p.clock.runFor(16))));
      const openStepped = async (p, url, ready) => { await p.goto(BASE + url, { waitUntil: "domcontentloaded" }); return stepUntil(p, ready); };
      await homeChecks(browser);
      await heroScopeChecks(browser);
      await firstPaintChecks(browser);
      await fontChecks(browser);
      await studioChecks(browser);
      await headlineChecks(browser);
      await homeDemoChecks(browser);
      await learnChecks(browser);
      await prefsChecks(browser); await warpRowChecks(browser);
      await languageChecks(browser);
      await windowChecks(browser);

      {
        // The page a buyer lands on from Polar's checkout (plugin-thanks.html, app/src/thanks.js): their licence, its
        // download links and the address it was emailed to, asked of the shop by the checkout's id in the address. The
        // shop is stood in for: it says "not yet" (Polar's notice of a sale can come after the buyer does), then gives
        // the licence, each answer held until the check has looked at the page before it, so what is seen is the same
        // every run. The minute it asks for, and the seconds it shows the licence being made, are Playwright's clock,
        // stepped.
        const CHECKOUT = "3f2b8c1e-9d4a-4b7e-8f60-2a1c5d7e9b03";
        const LICENCE = { name: "Ada Lovelace", email: "lovelace@example.org", licence: "-----BEGIN SONIC PI LICENCE-----\nSPL1.eyJ2IjoxfQ.c2ln\n-----END SONIC PI LICENCE-----\n",
          mac: "https://sonic-pi.net/plugin/get/SP-AAAAA-BBBBB/sig/mac", windows: "https://sonic-pi.net/plugin/get/SP-AAAAA-BBBBB/sig/windows" };
        const MAKING = 3000, EVERY = 2000, TRIES = 30;   // thanks.js MAKING_MS, EVERY_MS, TRIES
        // answers: what the stand-in says to each ask in turn, the last said from then on; an answer with `held` waits
        // for that promise first. With `clock`, the page is on Playwright's clock from before it opens (onClock).
        // The page keeps its own counts in window.__shop: its asks of the shop as it makes them, with the moment of the
        // first (thanks.js takes the moment it began, which the making is timed from, in the same turn), the answers as
        // they reach it, and the licences it reads out of them (Response.json). What thanks.js does after an answer or a
        // read (sets its next wait) is done in the same turn as the count, so it is done by the time the count is seen
        // from here.
        const thanksPage = async (answers, { clock = false } = {}) => {
          const p = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
          p.setDefaultTimeout(HANG);
          const asked = [];
          await p.addInitScript(() => {
            Object.defineProperty(navigator, "clipboard", { value: { writeText: async (t) => { window.__copied = t; } } });
            const shop = window.__shop = { asks: 0, answers: 0, reads: 0, firstAskAt: null };
            const toShop = (u) => /\/plugin\/licence\?/.test(String(u?.url ?? u));
            const ask = window.fetch, json = Response.prototype.json;
            window.fetch = (u, o) => {
              if (!toShop(u)) return ask(u, o);
              shop.firstAskAt ??= Date.now();
              shop.asks++;
              return ask(u, o).finally(() => { shop.answers++; });
            };
            Response.prototype.json = function () { const mine = toShop(this.url); return json.call(this).finally(() => { if (mine) shop.reads++; }); };
          });
          await p.route(/\/plugin\/licence\?/, async (r) => {
            asked.push(new URL(r.request().url()).searchParams.get("checkout"));
            const a = answers.length > 1 ? answers.shift() : answers[0];
            await a.held;
            await r.fulfill({ status: a.status, contentType: "application/json", body: JSON.stringify(a.body ?? {}) }).catch(() => {});
          });
          if (clock) await onClock(p);
          return { p, asked };
        };
        // the page's own count of what the shop said, from here: on a page on the fake clock, asked again and again
        // (no frames to wait for there); at HANG, false
        const counted = async (p, what, n) => !!(await until(() => p.evaluate(([what, n]) => window.__shop[what] >= n, [what, n]).catch(() => false)));
        const read = (p) => p.evaluate(() => ({
          section: !document.querySelector(".thanks-licence").hidden, making: !document.querySelector(".thanks-making").hidden,
          ready: !document.querySelector(".thanks-ready").hidden, slow: !document.querySelector(".thanks-slow").hidden,
          licence: document.querySelector(".thanks-licence-text").textContent, address: document.querySelector(".thanks-address").textContent,
          mac: document.querySelector(".thanks-ready [data-os=mac]").href, windows: document.querySelector(".thanks-ready [data-os=windows]").href,
          inbox: [...document.querySelectorAll(".thanks-inbox")].map((e) => getComputedStyle(e).display !== "none"),
          // the headings, with the licence and without it, and the email's title as the licence service sends it
          titled: { licence: document.querySelector(".thanks-licence h3").textContent.trim() === "Your licence",
                    inbox: document.querySelector("h3.thanks-inbox").textContent.trim() === "Your licence is in your inbox" && /"Your Sonic Pi Plugin licence"/.test(document.querySelector("p.thanks-inbox").textContent) },
          // the Plugin Lounge's button, and the sentence about the email it is shown in place of (thanks.js)
          lounge: { button: getComputedStyle(document.querySelector(".thanks-lounge-join")).display !== "none", href: document.querySelector(".thanks-lounge-join a").href,
                    sentence: getComputedStyle(document.querySelector(".thanks-lounge-inbox")).display !== "none" },
          support: [...document.querySelectorAll('.thanks a[href="mailto:support@sonic-pi.net"]')].filter((a) => a.offsetParent).length }));

        let looked;
        const lookedAtWaiting = new Promise((r) => { looked = r; });
        const { p: thanks, asked } = await thanksPage([{ status: 202, body: { waiting: true } }, { status: 200, body: LICENCE, held: lookedAtWaiting }]);
        await thanks.goto(BASE + `plugin-thanks.html?checkout_id=${CHECKOUT}`);
        // asked, told "not yet", and asking again (its own count): the licence held until this has looked
        await thanks.waitForFunction(() => window.__shop.asks >= 2, null, { timeout: HANG }).catch(timedOut);
        const waiting = await read(thanks);
        looked();
        await thanks.waitForFunction(() => !document.querySelector(".thanks-ready").hidden, null, { timeout: HANG }).catch(timedOut);
        const shown = await read(thanks);
        check("the thank-you page shows the licence being made, then the buyer's licence, its downloads and the address it was emailed to, with where to write",
          waiting.making && waiting.titled.licence && !waiting.ready && shown.ready && !shown.making && shown.titled.licence && shown.licence === LICENCE.licence && shown.address === "lovelace@example.org" &&
          shown.mac === LICENCE.mac && shown.windows === LICENCE.windows && shown.inbox.every((v) => !v) && shown.support >= 2 && asked.length === 2 && asked.every((c) => c === CHECKOUT),
          JSON.stringify({ waiting, shown, asked }));
        await thanks.click(".thanks-copy");
        await thanks.waitForFunction(() => window.__copied, null, { timeout: HANG }).catch(timedOut);
        check("its Copy button copies the licence as it was given", (await thanks.evaluate(() => window.__copied)) === LICENCE.licence);
        check("a licence the shop sent with no invite to the Plugin Lounge: no button, and the sentence saying the invitation is in the email stays",
          !shown.lounge.button && shown.lounge.sentence, JSON.stringify(shown.lounge));
        await thanks.close();

        // the buyer's invite to the Plugin Lounge, when the shop sends one with the licence (door.rb's "lounge"): a
        // button to it, in place of the sentence saying it is in the email. Anything but an https link gets no button
        for (const [what, lounge, button] of [["an invite", "https://forum.example/invites/abc123", true], ["a link that is not https", "javascript:void(0)", false]]) {
          const { p } = await thanksPage([{ status: 200, body: { ...LICENCE, lounge } }]);
          await p.goto(BASE + `plugin-thanks.html?checkout_id=${CHECKOUT}`);
          await p.waitForFunction(() => !document.querySelector(".thanks-ready").hidden, null, { timeout: HANG }).catch(timedOut);
          const got = (await read(p)).lounge;
          check(`the thank-you page given ${what} to the Plugin Lounge ${button ? "shows a button to it, in place of the sentence about the email" : "shows no button, and keeps the sentence about the email"}`,
            button ? got.button && got.href === lounge && !got.sentence : !got.button && got.sentence, JSON.stringify(got));
          await p.close();
        }

        // a licence the shop has at once (Polar's notice came before the buyer, as it mostly does) is still shown being
        // made for a few seconds (thanks.js MAKING_MS: three), then shown. On Playwright's clock from before the page
        // opens, so the making is timed from a moment of that clock (the page's first ask, as it began) and stepped: its
        // last millisecond, it is being made; at three seconds, it is there
        const { p: quick, asked: quickAsked } = await thanksPage([{ status: 200, body: LICENCE }], { clock: true });
        const quickOpened = await openStepped(quick, `plugin-thanks.html?checkout_id=${CHECKOUT}`, () => window.__shop.asks >= 1);
        // the licence read out of the answer: the page's wait for the rest of the making is set in that turn
        const quickRead = quickOpened && await counted(quick, "reads", 1);
        const { askedAt, now } = await quick.evaluate(() => ({ askedAt: window.__shop.firstAskAt, now: Date.now() }));
        if (quickRead) await quick.clock.runFor(Math.max(0, askedAt + MAKING - 1 - now));
        const early = await read(quick);
        if (quickRead) await quick.clock.runFor(1);
        const later = await read(quick);
        check("a licence the shop has at once is still shown being made for a few seconds, then shown",
          quickRead && early.making && !early.ready && later.ready && !later.making && later.licence === LICENCE.licence && quickAsked.length === 1,
          JSON.stringify({ opened: quickOpened, read: quickRead, early: { making: early.making, ready: early.ready }, later: { making: later.making, ready: later.ready }, asked: quickAsked.length }));
        await quick.close();

        // no licence in a minute: it says one is coming by email, and where to write. On Playwright's clock from before
        // the page opens: each "not yet" reaching the page (its own count), then the clock stepped the two seconds it
        // waits before asking again, until it has asked thirty times and given up. Then twenty seconds more, and its own
        // count of asks: an ask is made in a timer the step runs, so it is counted when the step returns
        const { p: stuck, asked: stuckAsked } = await thanksPage([{ status: 202, body: { waiting: true } }], { clock: true });
        let stuckAnswered = await openStepped(stuck, `plugin-thanks.html?checkout_id=${CHECKOUT}`, () => window.__shop.asks >= 1);
        for (let k = 1; k <= TRIES && stuckAnswered; k++) {
          stuckAnswered = await counted(stuck, "answers", k);
          await stuck.clock.runFor(EVERY);
        }
        const late = await read(stuck);
        await stuck.clock.runFor(10 * EVERY);   // and asked no more
        const stuckAsks = await stuck.evaluate(() => window.__shop.asks);
        check("a licence the shop has not made in a minute is said to be coming by email, with where to write",
          stuckAnswered && late.slow && !late.making && !late.ready && late.inbox.every((v) => v) && stuckAsks === TRIES && stuckAsked.length === TRIES, JSON.stringify({ late, answered: stuckAnswered, asks: stuckAsks, asked: stuckAsked.length }));
        await stuck.close();

        // a day after the sale, or opened with no checkout at all: the page as it reads without its script
        for (const [what, url, answers] of [["a checkout the shop says is gone", `plugin-thanks.html?checkout_id=${CHECKOUT}`, [{ status: 410 }]], ["a visit with no checkout", "plugin-thanks.html", [{ status: 200, body: LICENCE }]]]) {
          const { p, asked: was } = await thanksPage(answers);
          await p.goto(BASE + url);
          await p.waitForFunction(() => window.sonicPi?.theme, null, { timeout: HANG }).catch(timedOut);
          // the shop's answer reaching the page (its own count), and the section hidden again in that turn
          if (url.includes("?")) await p.waitForFunction(() => window.__shop.answers >= 1 && document.querySelector(".thanks-licence").hidden, null, { timeout: HANG }).catch(timedOut);
          const as = await read(p);
          const asks = await p.evaluate(() => window.__shop.asks);
          check(`${what}: the thank-you page reads as it does with no script, its inbox section (the licence, by email) and where to write`, !as.section && as.inbox.every((v) => v) && as.titled.inbox && as.support >= 1 && (url.includes("?") ? was.length === 1 && asks === 1 : was.length === 0 && asks === 0), JSON.stringify({ as, asked: was.length, asks }));
          await p.close();
        }
      }

      {
        // The page a buyer asks for their licence email again on (plugin-licence.html, app/src/again.js), with the shop
        // stood in for: what the page posts, that it says the same for an address the shop would know and one it would
        // not (the shop answers both alike) with the address typed said back, that another address can be tried, and
        // what it says when the shop is down, at fault or asked too often.
        const againPage = async (answer) => {
          const p = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
          p.setDefaultTimeout(HANG);
          const asked = [];
          await p.route(/\/plugin\/licence\/again$/, async (r) => {
            const req = r.request();
            asked.push({ method: req.method(), type: req.headers()["content-type"], body: req.postData() });
            if (answer === "down") return r.abort("connectionrefused").catch(() => {});
            await r.fulfill({ status: answer, body: "" }).catch(() => {});
          });
          await p.goto(BASE + "plugin-licence.html");
          await p.waitForSelector(".again-form:not([hidden])", { timeout: HANG }).catch(timedOut);
          return { p, asked };
        };
        const againState = (p) => p.evaluate(() => ({ form: !document.querySelector(".again-form").hidden, sent: !document.querySelector(".again-sent").hidden,
          intro: !document.querySelector(".again-intro").hidden, address: document.querySelector(".again-address").textContent, typed: document.querySelector(".again-email").value,
          said: document.querySelector(".again-said").textContent, sentWords: document.querySelector(".again-sent").textContent.replace(/\s+/g, " ").trim(), sendOff: document.querySelector(".again-send").disabled }));
        const sendAgain = async (p, typed) => { await p.fill(".again-email", typed); await p.click(".again-send"); };

        const told = [];
        for (const typed of ["  Ada@Example.COM ", "nobody@example.com"]) {
          const { p, asked } = await againPage(204);
          await sendAgain(p, typed);
          await p.waitForSelector(".again-sent:not([hidden])", { timeout: HANG }).catch(timedOut);
          const after = await againState(p);
          // and another address can be tried: the form again, with the one typed still in it
          await p.click(".again-other");
          told.push({ ...after, asked, wanted: typed.trim(), other: await againState(p) });
          await p.close();
        }
        check("the licence page posts the address typed to the shop as a form, and says the same for any address, with that address said back: its letter is on its way, in an email it names",
          told.every((t) => t.sent && !t.form && !t.intro && t.address === t.wanted && t.asked.length === 1 && t.asked[0].method === "POST" && t.asked[0].type === "application/x-www-form-urlencoded") &&
          told[0].asked[0].body === "email=Ada%40Example.COM" && told[1].asked[0].body === "email=nobody%40example.com" &&
          told[0].sentWords.replace(told[0].wanted, "") === told[1].sentWords.replace(told[1].wanted, "") && /"Your Sonic Pi Plugin licence"/.test(told[0].sentWords) && /please contact us/.test(told[0].sentWords), JSON.stringify(told));
        check("the licence page's Try another address brings the form back, with the address typed still in it",
          told.every((t) => t.other.form && !t.other.sent && t.other.intro && t.other.typed.trim() === t.wanted), JSON.stringify(told.map((t) => t.other)));

        {
          const { p, asked } = await againPage(204);
          await sendAgain(p, "ada");
          const s = await againState(p);
          check("the licence page asks the shop nothing for what is not an address, and says what it needs", s.form && !s.sent && asked.length === 0 && s.said === "Please enter your email address", JSON.stringify({ s, asked }));
          await p.close();
        }

        for (const [what, answer, words] of [["the shop down", "down", /^Sorry, there was an issue\. Please try again or email support@sonic-pi\.net$/],
          ["the shop at fault", 502, /^Sorry, there was an issue\. Please try again or email support@sonic-pi\.net$/], ["asked too often", 429, /Please wait a minute and try again/]]) {
          const { p, asked } = await againPage(answer);
          await sendAgain(p, "ada@example.com");
          await p.waitForFunction(() => { const said = document.querySelector(".again-said").textContent; return said && said !== "Sending…"; }, null, { timeout: HANG }).catch(timedOut);
          const s = await againState(p);
          check(`the licence page, ${what}: says so, and keeps the form for another try`, s.form && !s.sent && !s.sendOff && words.test(s.said) && asked.length === 1, JSON.stringify({ s, asked: asked.length }));
          await p.close();
        }

        // plugin-news.html (app/src/news.js), with p.route() answering POST /plugin/news in place of the shop. Checks the
        // first POST, that the fragment is removed from the address, ticking and unticking the checkbox, the redirect
        // to the home page with no valid link, and the error messages when the first request fails.
        const NEWS_LINK = "n=SP-ABCDE-12345&s=" + "sZ8_w-".repeat(7) + "Q";
        const newsPage = async (hash, answers) => {
          const p = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
          p.setDefaultTimeout(HANG);
          const posts = [];
          await p.route(/\/plugin\/news$/, async (r) => {
            const req = r.request();
            posts.push({ method: req.method(), type: req.headers()["content-type"], body: req.postData() });
            const answer = answers[Math.min(posts.length, answers.length) - 1];
            await r.fulfill({ status: answer.status, contentType: "application/json", body: JSON.stringify(answer.body ?? {}) }).catch(() => {});
          });
          await p.goto(BASE + "plugin-news.html" + hash);
          return { p, posts };
        };
        const newsState = (p) => p.evaluate(() => {
          const shown = (sel) => { const e = document.querySelector(sel); return !!e && e.getClientRects().length > 0; };
          return { choice: shown(".news-choice"), box: shown(".news-box"), greeting: shown(".news-greeting"), checked: document.querySelector(".news-box").checked, status: document.querySelector(".news-status").textContent,
            labelText: document.querySelector(".news-question").textContent.replace(/\s+/g, " ").trim(), address: location.pathname.split("/").pop() + location.search + location.hash };
        });
        const statusIs = (p, text) => p.waitForFunction((t) => document.querySelector(".news-status").textContent === t, text, { timeout: HANG }).catch(timedOut);
        {
          const { p, posts } = await newsPage("#" + NEWS_LINK, [{ status: 200, body: { wants: false } }, { status: 200, body: { wants: true } }, { status: 200, body: { wants: false } }]);
          await p.waitForSelector(".news-box", { state: "visible", timeout: HANG }).catch(timedOut);
          const opened = await newsState(p), postsOnLoad = posts.length;
          await p.check(".news-box");
          await statusIs(p, "Saved. We'll email you when a new version is released.");
          const ticked = await newsState(p);
          await p.uncheck(".news-box");
          await statusIs(p, "Saved. We won't email you about new versions.");
          const unticked = await newsState(p);
          const encoded = encodeURIComponent(opened.labelText);
          check("plugin-news.html with a valid link and no name from the shop: one POST with only n and s, the checkbox is shown unticked with no greeting, and the fragment is removed from the address",
            postsOnLoad === 1 && posts[0].method === "POST" && posts[0].type === "application/x-www-form-urlencoded" && posts[0].body === NEWS_LINK &&
            opened.choice && opened.box && !opened.checked && !opened.greeting && opened.status === "" && opened.address === "plugin-news.html", JSON.stringify({ opened, posts: posts.slice(0, 1) }));
          check("plugin-news.html: ticking the checkbox POSTs wants=yes with the label text, unticking POSTs wants=no, and the status line confirms each",
            posts.length === 3 && opened.labelText === "Notify me by email when new versions are released." && posts[1].body === `${NEWS_LINK}&wants=yes&asked=${encoded}` && posts[2].body === `${NEWS_LINK}&wants=no&asked=${encoded}` &&
            ticked.checked && !unticked.checked, JSON.stringify({ ticked, unticked, posts }));
          await p.close();
        }
        {
          const { p } = await newsPage("#" + NEWS_LINK, [{ status: 200, body: { wants: true, name: "Ada <b>Lovelace</b>" } }]);
          await p.waitForSelector(".news-box", { state: "visible", timeout: HANG }).catch(timedOut);
          const s = await newsState(p);
          const greeting = await p.evaluate(() => { const g = document.querySelector(".news-greeting"); return { shown: g.getClientRects().length > 0, text: g.textContent.replace(/\s+/g, " ").trim(), tags: g.querySelectorAll("b").length }; });
          check("plugin-news.html when the shop returns wants: true and a name: the checkbox is shown ticked, and the greeting shows the name as text", s.choice && s.box && s.checked && greeting.shown && greeting.text === "Hi Ada <b>Lovelace</b>," && greeting.tags === 0, JSON.stringify({ s, greeting }));
          await p.close();
        }
        for (const [what, hash, answers, expectedPosts] of [["with no link", "", [{ status: 200, body: { wants: false } }], 0], ["with a link the shop answers 404 to", "#" + NEWS_LINK, [{ status: 404 }], 1],
          ["with a malformed link", "#n=SP-ABCDE-12345&s=short", [{ status: 200, body: { wants: false } }], 0]]) {
          const { p, posts } = await newsPage(hash, answers);
          await p.waitForFunction(() => !/plugin-news/.test(location.pathname), null, { timeout: HANG }).catch(timedOut);
          const at = await p.evaluate(() => ({ file: location.pathname.split("/").pop(), hash: location.hash, news: !!document.querySelector("#news")?.getClientRects().length }));
          check(`plugin-news.html opened ${what}: redirects to the home page`, (at.file === "" || at.file === "index.html") && at.hash === "" && !at.news && posts.length === expectedPosts, JSON.stringify({ at, posts: posts.length }));
          await p.close();
        }
        for (const [what, status, words] of [["502", 502, /^Sorry, there was an issue\. Please open the link in your email again later, or email support@sonic-pi\.net$/], ["429", 429, /Please wait a minute and open the link in your email again\.$/]]) {
          const { p } = await newsPage("#" + NEWS_LINK, [{ status }]);
          await p.waitForFunction(() => document.querySelector(".news-status").textContent !== "", null, { timeout: HANG }).catch(timedOut);
          const s = await newsState(p);
          check(`plugin-news.html when the first request fails (${what}): shows the error message and no checkbox`, s.choice && words.test(s.status) && !s.box, JSON.stringify(s));
          await p.close();
        }

        // The plugin page's Support, for someone who has the plugin: the licence page, the forum and where to write.
        // The forum's link is its public Plugin section: the Plugin Lounge's own address is "not found" to anyone who
        // is not a member and logged in, so the Lounge is named and nothing on the page links to it.
        const sup = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        sup.setDefaultTimeout(HANG);
        await sup.goto(BASE + "plugin.html");
        await sup.waitForSelector("#plugin-support .support-card", { state: "attached", timeout: HANG }).catch(timedOut);
        const support = await sup.evaluate(() => ({
          cards: [...document.querySelectorAll("#plugin-support .support-card")].map((c) => ({ name: c.querySelector("h3").textContent, to: c.querySelector(".qs-card-foot a").getAttribute("href"), words: c.querySelector(".course-copy").textContent })),
          forum: [...document.querySelectorAll("a[href*='in-thread.sonic-pi.net']")].map((a) => a.getAttribute("href")),
          listed: [...document.querySelectorAll(".ic-side .docs-item")].some((a) => a.textContent.trim() === "Support") }));
        check("the plugin page's Support has a card each for the licence page, the forum and the support address, and names the Plugin Lounge without a link to it",
          support.cards.length === 3 && support.cards[0].to === "plugin-licence.html" && support.cards[1].to === "https://in-thread.sonic-pi.net/c/plugin/18" && support.cards[2].to === "mailto:support@sonic-pi.net" &&
          /Plugin Lounge/.test(support.cards[1].words) && support.forum.length >= 1 && support.forum.every((href) => !/lounge/i.test(href)) && support.listed, JSON.stringify(support));
        await sup.close();
      }

      {
        // A phone opening the plugin page stays at its top: the framed app takes no focus as it starts (main.js) and
        // scrolls only inside its frame (info.js showTab). Focus in the frame, and its tab bar's scrollIntoView, each
        // scrolled the page down to the frame (iOS Safari).
        const phone = await browser.newPage({ ...HTTPS, viewport: { width: 393, height: 659 } });
        phone.setDefaultTimeout(HANG);
        await phone.goto(BASE + "plugin.html");
        await phone.waitForFunction(() => document.querySelector(".showcase iframe")?.contentWindow?.document.getElementById("status-engine")?.textContent.trim().startsWith("running"));
        const opening = await phone.evaluate(() => ({ scrolled: Math.round(document.getElementById("info-body").scrollTop + document.scrollingElement.scrollTop), focus: document.activeElement?.tagName }));
        check("a phone opening the plugin page stays at its top as the showcase starts, and the showcase takes no focus", opening.scrolled === 0 && opening.focus !== "IFRAME", JSON.stringify(opening));
        await phone.close();
      }

      {
        // A visitor who once chose a bigger code size in the app. The page's saved colours (theme.js) used to hold it too,
        // so every page put it back, and the plugin page's showcase drew its code at that size, in a frame where it is
        // no one's to choose (11 December 2026). The showcase draws the app's own size, and the page saves colours only.
        const stale = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        stale.setDefaultTimeout(HANG);
        await stale.goto(BASE + "support.html");
        await stale.evaluate(() => {
          const kept = JSON.parse(localStorage.getItem("sp-theme-vars") ?? "null") ?? { scheme: "dark", colorScheme: "dark", vars: [] };
          localStorage.setItem("sp-theme-vars", JSON.stringify({ ...kept, vars: [...kept.vars, ["--editor-font-size", "31px"]] }));
        });
        await stale.goto(BASE + "plugin.html");
        await stale.waitForFunction(() => document.querySelector(".showcase iframe")?.contentWindow?.document.getElementById("status-engine")?.textContent.trim().startsWith("running"));
        const sized = await stale.evaluate(() => {
          const w = document.querySelector(".showcase iframe").contentWindow;
          let code = null;
          for (const el of w.document.getElementById("main")?.querySelectorAll("*") ?? []) { const cm = el.shadowRoot?.querySelector(".cm-content"); if (cm) { code = w.getComputedStyle(cm).fontSize; break; } }
          const saved = (JSON.parse(localStorage.getItem("sp-theme-vars") ?? "{}").vars ?? []).map(([k]) => k);
          return { code, saved: saved.length, size: saved.includes("--editor-font-size"), accent: saved.includes("--HighlightedBackground") };
        });
        check("a code size kept among the saved colours reaches no page: the plugin page's showcase draws its code at the app's own size, and the page saves its colours and nothing else",
          sized.code === "18px" && !sized.size && sized.accent, JSON.stringify(sized));
        await stale.close();
      }

      await openingChecks(browser);

      {
        // The plugin page's opening: the app itself in a frame, playing a piece to be looked at (showcase.js, site.js
        // mountShowcase). Silent, with no press; nothing a person does to it reaches it; nothing of it is kept; the
        // page's own buttons say what it shows and whether it is heard.
        const show = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        show.setDefaultTimeout(HANG);
        const showErrors = [];
        show.on("pageerror", (e) => showErrors.push(e.message));
        await show.goto(BASE + "plugin.html");
        // what the framed app is up to, read from the page that frames it
        const framed = (fn, arg) => show.evaluate(([src, a]) => { const w = document.querySelector(".showcase iframe")?.contentWindow; return w?.document.getElementById("statusbar") ? new Function("w", "a", `return (${src})(w, a)`)(w, a) : null; }, [fn.toString(), arg]);
        const state = () => framed((w) => {
          const pane = w.document.getElementById("insight-pane"), root = pane?.shadowRoot ?? pane;
          let code = null;
          for (const el of w.document.getElementById("main")?.querySelectorAll("*") ?? []) { const cm = el.shadowRoot?.querySelector(".cm-content"); if (cm?.offsetParent) { code = cm.textContent.slice(0, 18); break; } }
          return { running: w.document.getElementById("status-engine").textContent.trim().startsWith("running"), loops: Number((root?.textContent.match(/Live loops\s*(\d+)/) ?? [])[1] ?? 0), code, pane: w.document.body.dataset.drawer, view: root?.querySelector("[data-view].active")?.dataset.view ?? null,
            silent: !w.spAudioContext, own: !!w.spAudioContext && w.spAudioContext === w.frameElement.showcase.audio };
        });
        const playing = (extra = "true") => show.waitForFunction((cond) => { const w = document.querySelector(".showcase iframe")?.contentWindow, bar = w?.document.getElementById("status-engine"); return !!bar && bar.textContent.trim().startsWith("running") && new Function("w", `return ${cond}`)(w); }, extra, { timeout: HANG }).catch(timedOut);
        // The tree is drawn only while it can be seen (ui/shown.js), and it is at the frame's foot, which can be under the
        // first screen: the frame kept in view while it starts (the page puts itself back at its top as it opens)
        await playing("(() => { document.querySelector('.showcase').scrollIntoView({ block: 'center', behavior: 'instant' }); const p = w.document.getElementById('insight-pane'); return Number((((p && p.shadowRoot) || p || {}).textContent || '').match(/Live loops\\s*(\\d+)/)?.[1] ?? 0) === 3; })()");   // running, and its three loops in the tree
        const opened = await state();
        const page0 = await show.evaluate(() => ({ sounding: document.body.classList.contains("sounding"), context: !!window.spAudioContext, kept: Object.keys(localStorage).some((k) => (localStorage.getItem(k) ?? "").includes("Coded by Sam Aaron")) }));
        check("the plugin page opens on the app in a frame, playing Code Trap with no press and no sound", !!opened && opened.running && opened.loops === 3 && opened.code === "#Coded by Sam Aaro" && opened.silent && opened.pane === "insight" && opened.view === "processes", JSON.stringify(opened));
        check("the page around a showcase is untouched by it: not sounding, no audio context of its own, nothing of the piece in the visitor's storage", !page0.sounding && !page0.context && !page0.kept, JSON.stringify(page0));
        // At the page's top it is turned (live-wall.js): scrolled to, so it is flat, for what is measured and clicked below
        await show.evaluate(() => document.querySelector("#plugin .showcase-row").scrollIntoView({ block: "end", behavior: "instant" }));
        await show.waitForFunction(() => !document.querySelector("#plugin .showcase.lw-away"), null, { timeout: HANG }).catch(timedOut);
        // The frame fills its box, its window scaled to the box's width (site.js mountShowcase, --fit): measured there, as
        // Safari 26.6.1 on an iPad worked the scale out wrong in CSS (14 Dec 2026), -5, and showed the box black
        const fits = await show.evaluate(() => {
          const box = document.querySelector(".showcase"), f = box.querySelector("iframe"), b = box.getBoundingClientRect(), r = f.getBoundingClientRect(), cs = getComputedStyle(box);
          const inner = { x: b.x + parseFloat(cs.borderLeftWidth), y: b.y + parseFloat(cs.borderTopWidth), w: box.clientWidth, h: box.clientHeight };
          return { box: inner, frame: { x: r.x, y: r.y, w: r.width, h: r.height }, fit: box.style.getPropertyValue("--fit") };
        });
        // (its window and the box are both 16 by 10, the box with its border: the frame is a pixel or two taller than
        // the box's inside, and clipped)
        check("the plugin page's showcase draws the app's window to fill its box: its scale measured, not worked out in CSS",
          Math.abs(fits.frame.x - fits.box.x) < 1 && Math.abs(fits.frame.y - fits.box.y) < 1 && Math.abs(fits.frame.w - fits.box.w) < 1.5 && fits.frame.h >= fits.box.h - 0.5 && fits.frame.h - fits.box.h < 4, JSON.stringify(fits));
        // (that it makes no audio context, and keeps the page's time, is checked on a page of its own: below)
        // the page's buttons say what its panel shows
        const shown = [];
        for (const [name, pane, view] of [["timeline", "insight", "timeline"], ["roll", "insight", "roll"], ["processes", "insight", "processes"]]) {
          await show.click(`.showcase-views [data-view="${name}"]`);
          await show.waitForFunction(([p, v]) => { const w = document.querySelector(".showcase iframe").contentWindow, ip = w.document.getElementById("insight-pane"), r = ip?.shadowRoot ?? ip; return w.document.body.dataset.drawer === p && (!v || r?.querySelector("[data-view].active")?.dataset.view === v); }, [pane, view], { timeout: HANG }).catch(timedOut);
          const st = await state();
          shown.push(st.pane === pane && (!view || st.view === view) && (await show.getAttribute(`.showcase-views [data-view="${name}"]`, "aria-pressed")) === "true" && st.running);
        }
        check("a showcase's view buttons change what its panel shows, each lit while it does, the piece playing on", shown.every(Boolean), shown.join(" "));
        // a person's hands on the frame: a click where its Stop is, a click in its code, typing. (The frame takes no
        // pointer as the page has it: that is put aside here to reach it at all.)
        // Read after SOUNDS more sounds from the piece once the hands are done: what the hands did, had it reached the
        // app, would have been done by then (a Stop, a stopped run; typing, in the code), and the piece is still playing.
        await show.evaluate(() => { document.querySelector(".showcase iframe").style.pointerEvents = "auto"; document.querySelector(".showcase-sound").style.display = "none"; });
        const codeBefore = await framed((w) => w.sonicPi.editor.getCode());
        const box = await show.locator(".showcase").boundingBox();
        const [frameW, frameH] = await show.evaluate(() => { const f = document.querySelector(".showcase iframe"); return [f.offsetWidth, f.offsetHeight]; });
        await show.mouse.click(box.x + box.width * (118 / frameW), box.y + box.height * (105 / frameH));
        await show.mouse.click(box.x + box.width * 0.3, box.y + box.height * 0.3);
        await show.keyboard.type("hello");
        const sentFrom = await framed((w) => w.sonicPi.session.bridge.sent);
        await show.waitForFunction(([from, n]) => document.querySelector(".showcase iframe").contentWindow.sonicPi.session.bridge.sent >= from + n, [sentFrom, SOUNDS], { timeout: HANG }).catch(timedOut);
        const handled = await state();
        const codeAfter = await framed((w) => w.sonicPi.editor.getCode());
        await show.evaluate(() => { document.querySelector(".showcase iframe").style.pointerEvents = ""; document.querySelector(".showcase-sound").style.display = ""; });
        check("a showcase takes nothing a person does to it: a click on its Stop, a click in its code and typing leave it playing the same code", handled.running && handled.loops === 3 && handled.code === "#Coded by Sam Aaro" && codeAfter != null && codeAfter === codeBefore, JSON.stringify({ ...handled, codeKept: codeAfter != null && codeAfter === codeBefore }));
        // its one button: out loud on an audio context the page makes in the press, and silent again
        await show.click(".showcase-sound");
        await playing("w.spAudioContext === w.frameElement.showcase.audio && w.spAudioContext.state === 'running'");
        const loud = await state();
        const label = await show.textContent(".showcase-sound span");
        check("its sound button starts the piece again out loud, on an audio context the page made in the press", !!loud && loud.running && loud.own && !loud.silent && loud.code === "#Coded by Sam Aaro" && label === "Sound off", JSON.stringify({ ...loud, label }));
        // the page's own sound starts: the showcase goes silent
        await show.evaluate(() => document.body.classList.add("sounding"));
        await playing("!w.spAudioContext");
        const gaveWay = await state();
        await show.evaluate(() => document.body.classList.remove("sounding"));
        check("out loud, a showcase gives way to the page's own sound: it starts again silently", !!gaveWay && gaveWay.silent && gaveWay.running && (await show.textContent(".showcase-sound span")) === "Sound on", JSON.stringify(gaveWay));
        check("the showcase raised no errors", showErrors.length === 0, showErrors.join(" | "));
        await show.close();

        // A silent showcase has no engine and no audio context (showcase.js silentEngine): only its runtime runs, on the
        // page's clock. Checked on a page of its own, on Playwright's clock from before it opens (its frame too: the
        // clock is the context's). Every AudioContext and OfflineAudioContext made in any frame is counted from before
        // the frame's own script runs. One is allowed: an offline one a single sample long, which renders nothing and is
        // there to decode the recording its scope shows (showcase.js heardScope). Once the piece is running the clock is stepped 2048 ms: the session's clock must
        // have moved by exactly what the frame's performance.now did, and the piece must have made more sounds.
        {
          const quiet = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
          quiet.setDefaultTimeout(HANG);
          await quiet.addInitScript(() => {
            if ("spContextsMade" in window) return;   // WebKit runs this in a frame's blank page and again in its own, one window for both: counted once
            window.spContextsMade = 0;
            window.spDecodersMade = 0;
            for (const name of ["AudioContext", "webkitAudioContext", "OfflineAudioContext"]) {
              const Real = window[name];
              if (typeof Real !== "function") continue;
              window[name] = function (...args) { if (name === "OfflineAudioContext" && args[1] === 1) window.spDecodersMade++; else window.spContextsMade++; return new Real(...args); };
              window[name].prototype = Real.prototype;
            }
          });
          await onClock(quiet);
          const at = () => quiet.evaluate(() => {
            document.querySelector(".showcase")?.scrollIntoView({ block: "center", behavior: "instant" });
            try { const w = document.querySelector(".showcase iframe")?.contentWindow, s = w?.sonicPi?.session; return s ? { clock: s.clockNow(), perf: w.performance.now(), sent: s.bridge.sent, made: w.spContextsMade + window.spContextsMade, decoders: w.spDecodersMade + window.spDecodersMade, context: !!w.spAudioContext } : null; } catch { return null; }
          }).catch(() => null);
          const begun = await openStepped(quiet, "plugin.html", () => { try { return document.querySelector(".showcase iframe")?.contentWindow?.sonicPi?.session?.bridge.sent > 0; } catch { return false; } });
          const from = begun ? await at() : null;
          if (from) await quiet.clock.runFor(2048);
          const moved = from && await stepUntil(quiet, `(() => { try { return document.querySelector(".showcase iframe").contentWindow.sonicPi.session.bridge.sent > ${from.sent}; } catch { return false; } })()`);
          const to = moved ? await at() : null;
          const kept = to ? Math.abs((to.clock - from.clock) * 1000 - (to.perf - from.perf)) : null;
          check("a silent showcase makes no audio context but the one that decodes its scope's recording, and its piece plays on at the page's clock", !!to && to.made === 0 && to.decoders <= 1 && !to.context && to.perf - from.perf >= 2048 && kept < 0.01 && to.sent > from.sent,
            !begun ? "did not start" : !to ? "no more sounds after 2048 ms of the clock" : JSON.stringify({ contextsMade: to.made, decoders: to.decoders, context: to.context, clockMs: to.perf - from.perf, sessionClockOutByMs: kept, sounds: to.sent - from.sent }));
          await quiet.close();
        }

        // A page with a showcase, loaded again and again in quick succession, goes on starting it: five loads, each as
        // soon as the one before has its showcase running (or has refused to start it), as many as a visitor might.
        // Until 9 Dec 2026 a silent showcase rendered its engine into an offline audio context, and WebKit kept about
        // 130 MB of that for every load, out of memory at the 42nd. It now renders nothing: its one offline
        // context decodes 8 seconds of sound, about 3 MB, which WebKit does not go on adding up. The memory
        // of the browser's web content processes after each load is still in the report. The loads used to come
        // 700 ms apart, mid-boot on a slow machine and after it on a fast one; each is now a whole start.
        const again = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        again.setDefaultTimeout(HANG);
        again.on("dialog", (d) => d.accept().catch(() => {}));
        await again.goto(BASE + "plugin.html");
        const said = () => again.evaluate(() => {
          const w = document.querySelector(".showcase iframe")?.contentWindow;
          const text = w?.document.body?.innerText ?? "";
          return { refused: /Out of memory[^\n]*|BootError[^\n]*/.exec(text)?.[0] ?? null };
        }).catch(() => ({ refused: null }));
        // If the page's process crashes, the loop stops and the check fails with the load it crashed at. The memory of
        // the browser's web content processes after each load (lib/process-memory.mjs) and the machine's available
        // memory are in the check's report, pass or fail, to tell a process that ran out of memory from one that did not.
        // A load that does not come, or whose showcase neither runs nor refuses, stops the loop too, and fails the check
        // with its load.
        let refusedAt = null, refused = null, crashedAt = null, load = 0, cameNot = null, hungAt = null;
        const held = [];
        again.on("crash", () => { crashedAt ??= load; });
        for (load = 1; load <= 5 && refusedAt == null && crashedAt == null; load++) {
          const came = await again.reload({ waitUntil: "load", timeout: HANG }).then(() => true, (e) => { cameNot = `load ${load} did not come: ${String(e?.message ?? e).split("\n")[0].slice(0, 160)}`; return false; });
          const ranOrRefused = came && crashedAt == null && await again.waitForFunction(() => {
            try { const w = document.querySelector(".showcase iframe")?.contentWindow; return /Out of memory|BootError/.test(w?.document.body?.innerText ?? "") || !!w?.document.getElementById("status-engine")?.textContent.trim().startsWith("running"); } catch { return false; }
          }, null, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
          held.push(webProcessMB(engine));
          if (crashedAt != null) break;
          if (!came) break;
          const now = await said();
          if (now.refused) { refusedAt = load; refused = now.refused; }
          else if (!ranOrRefused) { hungAt = load; break; }
        }
        const free = availableMB();
        const memory = `web content processes, MB after each load: ${held.join(" ")}${free == null ? "" : `; available now ${free} MB`}`;
        const fine = refusedAt == null && crashedAt == null && cameNot == null && hungAt == null;
        const started = fine && (await again.waitForFunction(() => { try { return document.querySelector(".showcase iframe")?.contentWindow?.sonicPi?.session?.bridge.sent > 0; } catch { return false; } }, null, { timeout: HANG }).then(() => true, () => false));
        check("a page with a showcase, loaded 5 times in quick succession, still starts it: nothing is out of memory, nothing crashes", fine && started,
          crashedAt != null ? `the page's process crashed at load ${crashedAt}; ${memory}`
            : refusedAt != null ? `"${refused}" at load ${refusedAt}; ${memory}`
            : cameNot != null ? `${cameNot}; ${memory}`
            : hungAt != null ? `the showcase neither ran nor refused at load ${hungAt}; ${memory}`
            : started ? memory : `the showcase did not start after the last load; ${memory}`);
        await again.close().catch(() => {});
      }

      {
        // The plugin page's "MIDI out" card shows an idea (its section is marked data-no-midi): it asks the browser
        // for no MIDI devices and says nothing of a browser that has none. It did both for every note ("this browser
        // has no Web MIDI", over and over on a phone, 27 Nov 2026).
        const out = await browser.newPage({ ...HTTPS, viewport: { width: 390, height: 844 } });
        out.setDefaultTimeout(HANG);
        // The page's errors, its process crashing included, for the check to report when the card does not play.
        const outErrors = [];
        out.on("pageerror", (e) => outErrors.push(e.message));
        out.on("console", (m) => { if (m.type() === "error") outErrors.push(m.text()); });
        out.on("crash", () => outErrors.push("the page's process crashed"));
        await out.addInitScript(() => {
          window.__asked = 0;
          if (navigator.requestMIDIAccess) navigator.requestMIDIAccess = () => { window.__asked++; return Promise.reject(new DOMException("denied", "SecurityError")); };
          window.__said = 0;
          new MutationObserver(() => { if (/no Web MIDI|MIDI error/i.test((document.getElementById("toast")?.textContent ?? "") + (document.getElementById("status-engine")?.textContent ?? ""))) window.__said++; }).observe(document, { subtree: true, childList: true, characterData: true });
        });
        await out.goto(BASE + "plugin.html#midi");
        // The page is at #midi and still (info.js data-settled) before the card is pressed. Until then the app is
        // replacing the cards the page was written with (.sp-card) and scrolling to the section: a card found before
        // that and scrolled to after it was no longer in the page (CI, WebKit, 21 Dec 2026), and a press made while
        // the page still moved landed off its button. The click scrolls to the card.
        await out.waitForSelector("#info-body[data-settled]", { state: "attached", timeout: HANG });
        const card = out.locator('#midi .qs-card:not(.sp-card):has(.qs-card-title:text-is("MIDI out"))');
        await card.locator(".qs-run:not(.qs-stop)").click();
        const played = await out.locator('#midi .qs-card.playing:has(.qs-card-title:text-is("MIDI out"))').waitFor({ timeout: HANG }).then(() => true, () => false);
        // On failure, report the engine status, the card's error text and any "Out of memory" or BootError on the page.
        const why = played ? null : await card.evaluate((c) => ({
          engine: document.getElementById("status-engine")?.textContent ?? null,
          toast: document.getElementById("toast")?.textContent || null,
          card: c.querySelector(".qs-state")?.textContent || null,   // the card's error text (ui/card.js setError)
          errored: c.classList.contains("errored"),
          refused: /Out of memory[^\n]*|BootError[^\n]*/.exec(document.body.innerText)?.[0] ?? null,
        })).catch((e) => ({ unreadable: String(e.message).split("\n")[0] }));
        // Two whole turns of its loop: the loop cues /live_loop/bass as each turn begins (shown in the cue log), so by the
        // third cue the first turn's five notes, a whole turn (four beats) before it, have been through the page (main.js
        // midiSend), however far ahead the runtime schedules
        const turns = !played ? 0 : await out.waitForFunction(() => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-path")].filter((p) => p.textContent === "/live_loop/bass").length >= 3, null, { timeout: HANG })
          .then(() => 3, (e) => { timedOut(e); return out.evaluate(() => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-path")].filter((p) => p.textContent === "/live_loop/bass").length).catch(() => 0); });
        const heard = played ? await out.evaluate(() => ({ asked: window.__asked, said: window.__said })) : null;
        check("the plugin page's card that sends MIDI plays, asks the browser for no MIDI and says nothing of there being none", played && turns >= 3 && heard.asked === 0 && heard.said === 0,
          !played ? `the card did not play: ${JSON.stringify({ ...why, errors: outErrors.slice(0, 5) })}` : `${turns - 1} turns of its loop; asked ${heard.asked} times, said ${heard.said} times`);
        await out.close();
      }

      {
        // The plugin page's seed card (site.js mountSeedDial): a dial that sets the number after the chosen program's
        // use_random_seed. Turned, the code has the dial's number; a double-click puts the program's seed back; another
        // program chosen, the dial is at that program's seed; turned while the card plays, the code runs again (the
        // app's log has another run) and the card plays on.
        const sd = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        sd.setDefaultTimeout(HANG);
        await sd.goto(BASE + "plugin.html#randomisation");
        const seedCard = sd.locator("#randomisation .seed-dial.live");
        const seeded = { there: await seedCard.waitFor().then(() => true, () => false) };
        if (seeded.there) {
          await seedCard.scrollIntoViewIfNeeded();
          const seen = () => seedCard.evaluate((c) => ({ dial: Number(c.querySelector(".dial")?.getAttribute("aria-valuenow")), code: Number(/use_random_seed\s+(\d+)/.exec(c.querySelector(".qs-card").textContent)?.[1]), lit: c.querySelector(".sp-way.active")?.textContent, playing: c.querySelector(".qs-card").classList.contains("playing") }));
          const runs = () => sd.evaluate(() => new Set([...(document.getElementById("log").shadowRoot?.textContent ?? "").matchAll(/\{run: (\d+)/g)].map((m) => m[1])).size);
          seeded.opened = await seen();
          await seedCard.locator(".dial").focus();
          await sd.keyboard.press("Shift+ArrowUp");   // the dial's step: a hundred seeds on, past the numbers the last seed took
          seeded.turned = await seen();
          await seedCard.locator(".dial").dblclick();
          seeded.reset = await seen();
          await seedCard.locator(".sp-way").nth(1).click();
          seeded.second = await seen();
          await seedCard.locator(".qs-run:not(.qs-stop)").click();
          await sd.waitForFunction(() => document.querySelector("#randomisation .qs-card.playing") && /\{run: \d+/.test(document.getElementById("log").shadowRoot?.textContent ?? ""), null, { timeout: HANG }).catch(timedOut);
          const runsBefore = await runs();
          await seedCard.locator(".dial").focus();
          await sd.keyboard.press("Shift+ArrowUp");
          seeded.ranAgain = await sd.waitForFunction((n) => new Set([...(document.getElementById("log").shadowRoot?.textContent ?? "").matchAll(/\{run: (\d+)/g)].map((m) => m[1])).size > n, runsBefore, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
          seeded.playing = await seen();
        }
        const { opened: so, turned: st, reset: sr, second: s2, playing: sp } = seeded;
        check("the plugin page's seed dial sets the number after use_random_seed: turned, put back by a double-click, at each program's seed as it is chosen, and a turn while the card plays runs the code again",
          seeded.there && so.dial === so.code && st.dial === so.dial + 100 && st.code === st.dial && sr.dial === so.dial && sr.code === so.code &&
          s2.lit !== so.lit && s2.dial === s2.code && seeded.ranAgain && sp.playing && sp.dial === s2.dial + 100 && sp.code === sp.dial, JSON.stringify(seeded));
        await sd.close();
      }

      {
        // A card whose code wraps (card.css .flip): the rows after a wrapped line's first start under its call's first
        // argument (hang.js), its first row starts where an unwrapped line indented the same does, and no row ends at
        // an option's key with the value on the next, in the still block and in the editor alike. Ocean Waves at a
        // phone's width: "s = synth [", indented by four, wraps, its first argument ten characters on from its start,
        // with nine options after it; "sleep rrand(4, 8)", indented the same, does not. Played, that line's lit shape
        // follows its rows (card.js clockRows, flash-fade.js litShapes): on each row it stands off that row's first
        // character and its last as a shape stands off its code, and no further, so the room a hanging row leaves at
        // its left is unlit. At 320 wide an option is wider than the card and wraps inside itself (.sp-keep is one box
        // over those rows): the shape follows those rows too.
        const wr = await browser.newPage({ ...HTTPS, viewport: { width: 390, height: 844 } });
        wr.setDefaultTimeout(HANG);
        await wr.goto(BASE + "examples.html#example-ocean");
        const ocean = wr.locator(".qs-card.flip-front", { hasText: "live_loop :oceans" });
        const wrapped = { there: await ocean.waitFor().then(() => true, () => false) };
        // a line's rows: how many, where its code starts, how far right of that each later row starts, in characters,
        // how many rows end at an option's key, how many options are on more than one row, and which line it is
        const rowsOf = (line) => {
          const walker = document.createTreeWalker(line, NodeFilter.SHOW_TEXT), starts = new Map(), texts = new Map();   // a row's top -> its first character's left, and its text
          const kept = new Map();   // an option -> its rows' tops
          let first = null, code = null, indent = 0, node, row = null, along = 0, char = 0;   // char: a character's width, over the whole of the first row (WebKit places each on a whole pixel, half a character out over four spaces)
          while ((node = walker.nextNode())) {
            for (let i = 0; i < node.data.length; i++) {
              const range = document.createRange(); range.setStart(node, i); range.setEnd(node, i + 1);
              const box = range.getClientRects()[0];
              if (!box) continue;
              first ??= box.left;
              row ??= box.top;
              if (Math.abs(box.top - row) < 2) { if (along) char = (box.left - first) / along; along++; }
              if (code == null && node.data[i] === " ") { indent++; continue; }
              code ??= box.left;
              const top = Math.round(box.top);
              texts.set(top, (texts.get(top) ?? "") + node.data[i]);
              if (node.data[i] === " ") continue;
              starts.set(top, Math.min(starts.get(top) ?? Infinity, box.left));
              const option = node.parentElement.closest(".sp-keep");
              if (option) kept.set(option, (kept.get(option) ?? new Set()).add(top));
            }
          }
          const lefts = [...starts.entries()].sort((a, b) => a[0] - b[0]).map(([, left]) => left);
          const cut = [...texts.values()].filter((row) => /[A-Za-z_]\w*:$/.test(row.trim())).length;
          const split = [...kept.values()].filter((tops) => tops.size > 1).length, nth = [...line.parentElement.children].indexOf(line);
          return { rows: lefts.length, indent, left: +code.toFixed(2), char: +char.toFixed(2), hang: lefts.slice(1).map((left) => +((left - first) / char - indent).toFixed(2)), cut, split, nth };
        };
        // whether line nth's lit shape follows its rows, once it is lit: { rows, follows }. On each row of its code (its
        // characters but spaces, read one at a time), at the row's middle, the shape is filled just outside the row's
        // first character and its last, and not beyond where it stands off them (flash-fade.js PAD_X, scaled with the
        // line)
        const shapeOf = async (m) => wr.waitForFunction(([card, nth]) => {
          const line = card.querySelectorAll(".cm-content .cm-line")[nth];
          const svg = [...card.querySelectorAll(".qs-card-body > svg.sp-flash-wash")].find((w) => (w.sp_lines ?? []).includes(nth + 1) && +getComputedStyle(w).opacity > 0.01);
          if (!line || !svg) return null;
          const rows = [], walker = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
          for (let node; (node = walker.nextNode());) {
            for (let i = 0; i < node.data.length; i++) {
              if (node.data[i] === " ") continue;
              const range = document.createRange(); range.setStart(node, i); range.setEnd(node, i + 1);
              const b = range.getClientRects()[0];
              if (!b) continue;
              const row = rows.find((o) => b.top < o.bottom - 1 && b.bottom > o.top + 1);
              if (row) { row.left = Math.min(row.left, b.left); row.right = Math.max(row.right, b.right); } else rows.push({ left: b.left, right: b.right, top: b.top, bottom: b.bottom });
            }
          }
          const off = 11 * (parseFloat(getComputedStyle(line).lineHeight) / 36), body = svg.querySelector(".sp-flash-body"), to = svg.getScreenCTM().inverse();
          const filled = (x, y) => body.isPointInFill(new DOMPoint(x, y).matrixTransform(to));
          const follows = rows.every((r) => { const y = (r.top + r.bottom) / 2; return filled(r.left - off / 2, y) && !filled(r.left - off - 3, y) && filled(r.right + off / 2, y) && !filled(r.right + off + 3, y); });
          return { rows: rows.length, follows };
        }, [await ocean.elementHandle(), m.nth], { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
        if (wrapped.there) {
          const line = (within, text) => ocean.locator(`${within} .cm-line`, { hasText: text }).evaluate(rowsOf);
          wrapped.still = [await line(".qs-static", "s = synth"), await line(".qs-static", "sleep rrand")];
          await ocean.locator(".qs-card-edit").click();
          wrapped.editor = [await line(".cm-content[contenteditable=true]", "s = synth"), await line(".cm-content[contenteditable=true]", "sleep rrand")];
          await ocean.locator(".qs-run:not(.qs-stop)").click();
          wrapped.wash = await shapeOf(wrapped.editor[0]);
          // narrower: the line's shape, drawn again on the rows it has now (the card's body changed size)
          await wr.setViewportSize({ width: 320, height: 844 });
          wrapped.narrow = await line(".cm-content[contenteditable=true]", "s = synth");
          wrapped.narrowWash = await shapeOf(wrapped.narrow);
        }
        const cutToRows = ([m] = [], shape) => !!m && !!shape && shape.follows && shape.rows === m.rows;
        const hangs = ([m, beside] = []) => !!m && !!beside && m.rows > 1 && m.indent === 4 && m.hang.every((h) => Math.abs(h - 10) < 0.25) && m.cut === 0 && beside.rows === 1 && Math.abs(m.left - beside.left) < 0.5;
        check("a card's wrapped line starts where an unwrapped one does, carries on under its call's first argument and keeps each option with its value, as a block and while it is edited, and its lit shape follows its rows, an option's that wraps inside itself too",
          wrapped.there && hangs(wrapped.still) && hangs(wrapped.editor) && cutToRows(wrapped.editor, wrapped.wash) && wrapped.narrow?.split > 0 && cutToRows([wrapped.narrow], wrapped.narrowWash), JSON.stringify(wrapped));
        await wr.close();
      }

      {
        // A change of the page's width (the plugin's zoom: Cmd + and Cmd -) keeps the same example at the top of the
        // Examples column (flip.js). Going from 1100 wide (the plugin's window as it first opens, its list folded:
        // ui/submenu.css) to 733 (zoomed to 150%) makes every card narrower and its code wrap anew. WebKit then moves the column's scroll and sends a scroll event before the ResizeObserver's callback
        // runs: with that scroll taken as the user's, the column went from the seventh card to the ninth.
        // The page asks for reduced motion, so each ArrowDown turns the column at once and puts the new card at the
        // front in the key's own handler (flip.js place). A glide ran on the clock and ended on a 180 ms timer, and in
        // WebKit on Linux one lost the first step (CI, 13 Dec 2026). The width change is the same either way: the
        // ResizeObserver puts the card back without a glide.
        const zm = await browser.newPage({ ...HTTPS, viewport: { width: 1100, height: 608 }, reducedMotion: "reduce" });
        zm.setDefaultTimeout(HANG);
        await zm.goto(BASE + "code.html#examples");
        // the front card's place in the column once it is at the column's top, and the column's width then.
        // nth: wait for that card. not: wait for a width other than this one.
        const frontAtTop = ({ nth, not }) => {
          const t = document.querySelector(".qs-levels.flip"), c = t?.querySelector(".qs-card.flip-front");
          if (!c || t.clientWidth === not) return false;
          const cards = [...t.querySelectorAll(".qs-card")];
          if (nth !== undefined && cards.indexOf(c) !== nth) return false;
          const off = c.getBoundingClientRect().top - t.getBoundingClientRect().top - parseFloat(getComputedStyle(t).paddingTop);
          return Math.abs(off) < 2 && { nth: cards.indexOf(c), width: t.clientWidth };
        };
        const shown = (want) => zm.waitForFunction(frontAtTop, want, { timeout: HANG }).then((h) => h.jsonValue(), (e) => { timedOut(e); return null; });
        const listBeside = () => zm.evaluate(() => [...document.querySelectorAll(".ic-fold-bar > .ic-side")].some((side) => getComputedStyle(side).position === "static" && side.getBoundingClientRect().width > 0));
        const zoomed = { reduced: await zm.evaluate(() => matchMedia("(prefers-reduced-motion: reduce)").matches), start: await shown({ nth: 0 }), besideBefore: await listBeside() };
        await zm.locator(".qs-levels.flip").focus();
        for (let nth = 1; nth <= 6; nth++) { await zm.keyboard.press("ArrowDown"); zoomed.stepped = await shown({ nth }); }
        await zm.setViewportSize({ width: 733, height: 507 });
        zoomed.after = await shown({ not: zoomed.stepped?.width });
        zoomed.besideAfter = await listBeside();
        check("the Examples column keeps the same card at its top when the page's width changes, its list folded at both widths",
          zoomed.reduced && !zoomed.besideBefore && !zoomed.besideAfter && zoomed.stepped?.nth === 6 && zoomed.after?.nth === 6 && zoomed.after.width !== zoomed.stepped.width, JSON.stringify(zoomed));
        await zm.close();
      }

      {
        // A plugin's window opened again at an example (place.js) stays at it. The column's first width comes to it
        // from its ResizeObserver (flip.js), before or after the page has gone to the example, as the browser has it.
        // After, the column turned back to the first example (6.0.0 and 6.1.0; 11 of 24 opened so in WebKit, 17 Dec
        // 2026). That order is made here: what the column's observer says is held until the example is at the top.
        const ectx = await browser.newContext({ ...HTTPS, viewport: { width: 1400, height: 900 } });
        ectx.setDefaultTimeout(HANG);
        await asPlugin(ectx, "examples.html#example-snarefill");
        await ectx.addInitScript(() => {
          const Real = window.ResizeObserver, held = [];
          window.__held = held;
          window.__holding = true;
          window.ResizeObserver = class extends Real {
            constructor(fn) {
              super((entries, ro) => {
                if (window.__holding && entries.some((e) => e.target.matches(".qs-levels.flip"))) held.push(() => fn(entries, ro));
                else fn(entries, ro);
              });
            }
          };
          // whether the example is at the column's top, the page shown
          window.__there = () => {
            const c = document.getElementById("example-snarefill"), t = c?.closest(".qs-levels.flip");
            return !!t && document.body.classList.contains("info-open") && !document.documentElement.classList.contains("returning")
              && Math.abs(c.getBoundingClientRect().top - t.getBoundingClientRect().top - parseFloat(getComputedStyle(t).paddingTop)) < 4;
          };
        });
        const ep = await ectx.newPage();
        await ep.goto(BASE + "code.html");
        const opened = { came: await ep.waitForFunction(() => window.__there()).then(() => true, (e) => { timedOut(e); return false; }) };
        opened.told = await ep.evaluate(() => { window.__holding = false; const n = window.__held.length; for (const tell of window.__held.splice(0)) tell(); return n; });
        await twoFrames(ep);   // the column is placed in the frame after it is told its width
        await twoFrames(ep);
        Object.assign(opened, await ep.evaluate(() => ({ stays: window.__there(), front: document.querySelector(".qs-levels.flip .qs-card.flip-front")?.id ?? null })));
        check("in the plugin, a window opened again at an example stays at it when the column is told its width late",
          opened.came && opened.told > 0 && opened.stays && opened.front === "example-snarefill", JSON.stringify(opened));
        await ectx.close();
      }

      {
        // An example picked from the list (code.html#examples at 1728 x 900, the list beside the column, which flips): the list lights
        // the picked example and stays on it while the column glides there (flip.js). It lit the pick, then the card
        // the glide started from, then each card it passed, then the pick again (Sam, 12 Dec).
        const fp = await browser.newPage({ ...HTTPS, viewport: { width: 1728, height: 900 } });
        fp.setDefaultTimeout(HANG);
        await fp.goto(BASE + "code.html#examples");
        const at = (nth) => fp.waitForFunction((nth) => {
          const t = document.querySelector(".qs-levels.flip"), c = t?.querySelector(".qs-card.flip-front");
          if (!c || [...t.querySelectorAll(".qs-card")].indexOf(c) !== nth) return false;
          return Math.abs(c.getBoundingClientRect().top - t.getBoundingClientRect().top - parseFloat(getComputedStyle(t).paddingTop)) < 2;
        }, nth, { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
        const picked = { start: await at(0) };
        const item = fp.locator(".ic-side .docs-item[data-key]:visible").nth(12);
        picked.key = await item.getAttribute("data-key");
        // the lit item, every frame from just before the click until the card is at the column's top
        await fp.evaluate(() => {
          const lit = [];
          window.__lit = lit;
          const look = () => { const k = document.querySelector(".ic-side .docs-item.active")?.dataset.key ?? null; if (lit.at(-1) !== k) lit.push(k); if (!window.__litDone) requestAnimationFrame(look); };
          look();
        });
        await item.click();
        picked.landed = await at(12);
        picked.lit = await fp.evaluate(() => { window.__litDone = true; return window.__lit; });
        check("an example picked from the list is the one lit while the column goes to it",
          picked.start && picked.landed && picked.lit.length === 2 && picked.lit[1] === picked.key, JSON.stringify(picked));
        await fp.close();
      }

      if (name === "chromium") {   // the card plays its own code, which sounds: Chromium alone is muted
        // Cmd-. on a site page stops what plays wherever the focus is, as it does in the app (main.js: the app's keys
        // stand aside for the site's pages, but not Stop). A card played from its Run button kept playing: the focus was
        // on the button, and only a card's own code took the key (Sam, 12 Dec).
        const sp = await browser.newPage({ ...HTTPS, viewport: { width: 1440, height: 900 } });
        sp.setDefaultTimeout(HANG);
        await sp.goto(BASE + "examples.html");
        const card = sp.locator(".qs-card.flip-front");
        const stopped = {};
        for (const where of ["button", "page"]) {
          await card.locator(".qs-run:not(.qs-stop)").click();
          stopped[where] = { played: await sp.waitForFunction((c) => c.classList.contains("playing"), await card.elementHandle(), { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; }) };
          if (where === "page") await sp.evaluate(() => document.activeElement?.blur());   // a click on nothing in particular
          await sp.keyboard.press(process.platform === "darwin" ? "Meta+Period" : "Control+Period");   // Stop: Cmd-. on a Mac, Ctrl-. elsewhere (shortcuts.js Native+.)
          stopped[where].stopped = await sp.waitForFunction((c) => !c.classList.contains("playing"), await card.elementHandle(), { timeout: HANG }).then(() => true, (e) => { timedOut(e); return false; });
          if (!stopped[where].stopped) await card.locator(".qs-run:not(.qs-stop)").click();
        }
        check("Stop's key (Cmd-. on a Mac) on a site page stops a card played from its Run button, and with the focus on the page",
          stopped.button?.played && stopped.button.stopped && stopped.page?.played && stopped.page.stopped, JSON.stringify(stopped));
        await sp.close();
      }

      const site = await browser.newPage({ ...HTTPS, viewport: { width: 1728, height: 900 } });   // the list beside the page, whose column is then what scrolls
      site.setDefaultTimeout(HANG);
      const siteErrors = [];
      site.on("pageerror", (e) => siteErrors.push(`on ${site.url().split("/").pop()}: ${e.message}`));
      let loads = 0;
      site.on("load", () => loads++);
      const where = () => site.evaluate(() => ({ at: location.pathname.split("/").pop() + location.hash, lit: document.querySelector(".site-body:not([hidden]) .ic-side .docs-item.active")?.dataset.key }));
      // Waits until the site page is at `file` + `hash` and, if `lit` is given, that entry is the active one in the
      // side list. Used after navigation and Back instead of a fixed sleep.
      const arrived = (file, hash, lit = null) => site.waitForFunction(([f, h, l]) => location.pathname.endsWith(f) && location.hash === h
        && (l == null || document.querySelector(".site-body:not([hidden]) .ic-side .docs-item.active")?.dataset.key === l), [file, hash, lit], { timeout: HANG }).catch(timedOut);
      await site.goto(BASE + "learn.html#talks");
      await arrived("learn.html", "#talks", "talks");
      await twoFrames(site);
      let w = await where();
      check("a page opened at an anchor stays there, its address kept and its list lit", w.at === "learn.html#talks" && w.lit === "talks", JSON.stringify(w));
      const loadsBefore = loads;
      await site.click('#site-nav .ic-tab[data-tab="examples"]');
      await site.waitForFunction(() => location.pathname.endsWith("examples.html") && document.querySelector(".site-body:not([hidden]) #sp-live-cards .qs-card"), null, { timeout: HANG }).catch(timedOut);
      w = await where();
      check("a tab goes to its page in the same document: the address the page's, nothing reloaded", w.at === "examples.html" && loads === loadsBefore, `${JSON.stringify(w)}, ${loads - loadsBefore} loads`);
      await site.goBack();
      await arrived("learn.html", "#talks", "talks");
      w = await where();
      check("Back returns to the page before, at the section it was at", w.at === "learn.html#talks" && w.lit === "talks", JSON.stringify(w));
      // Code: the editor at its own address, in the same document, and Back the page again
      const loadsCode = loads;
      await site.click("#site-nav .ic-tab-code");   // Code, the word after the site's (a wide screen's)
      await site.waitForFunction(() => location.pathname.endsWith("code.html"), null, { timeout: HANG }).catch(timedOut);
      const shown = (sel) => `(() => { const e = document.querySelector("${sel}"); return !!e && e.offsetParent !== null; })()`;
      const ed = await site.evaluate(`({ at: location.pathname.split("/").pop() + location.hash, title: document.title, lit: document.querySelector('#site-nav [aria-current="page"]')?.dataset.tab,
        word: document.querySelector("#site-nav .ic-tab-code").classList.contains("active"), icon: ${shown("#site-nav .sn-code")}, fold: ${shown("#site-nav .sn-close")},
        card: !document.getElementById("info-card").hidden, inert: document.getElementById("main").inert })`);
      check("Code is the editor at its own address (code.html), nothing reloaded, the Code word lit and the code icon folded to ^", ed.at === "code.html" && ed.title === "Code · Sonic Pi" && ed.lit === "code" && ed.word && !ed.icon && ed.fold && !ed.card && !ed.inert && loads === loadsCode, `${JSON.stringify(ed)}, ${loads - loadsCode} loads`);
      await site.goBack();
      await arrived("learn.html", "#talks", "talks");
      await site.waitForFunction(() => !document.getElementById("info-card").hidden, null, { timeout: HANG }).catch(timedOut);
      w = await where();
      check("Back from the editor is the page again, where it was", w.at === "learn.html#talks" && w.lit === "talks" && (await site.evaluate(() => !document.getElementById("info-card").hidden)), JSON.stringify(w));
      // the bar's words in order, Support among them before Code, and the palette last
      await site.click('#site-nav .ic-tab[data-tab="support"]');
      await site.waitForFunction(() => location.pathname.endsWith("support.html"), null, { timeout: HANG }).catch(timedOut);
      const sup = await site.evaluate(() => ({ at: location.pathname.split("/").pop(), lit: document.querySelector('#site-nav [aria-current="page"]')?.dataset.tab, order: [...document.querySelectorAll("#site-nav .sn-brand, #site-nav .ic-tab, #site-nav .sn-code, #site-nav .sn-theme")].filter((e) => e.offsetParent).map((e) => (e.classList.contains("sn-code") ? "code-icon" : e.dataset.tab ?? (e.classList.contains("sn-brand") ? "brand" : "palette"))).join(" ") }));
      check("the bar reads Sonic Pi's icon (Home), Examples, Learn, Tutorial, Support, Plugin, Code, then the code icon and the palette; Support lit on its page", sup.at === "support.html" && sup.lit === "support" && sup.order === "about examples learn tutorial support plugin code code-icon palette", JSON.stringify(sup));
      // the code icon: the editor too, the way in at every width
      await site.click("#site-nav .sn-code");
      await site.waitForFunction(() => location.pathname.endsWith("code.html"), null, { timeout: HANG }).catch(timedOut);
      const byIcon = await site.evaluate(() => ({ at: location.pathname.split("/").pop(), word: document.querySelector("#site-nav .ic-tab-code").classList.contains("active") }));
      check("the code icon beside the palette is the editor too, the Code word lit", byIcon.at === "code.html" && byIcon.word, JSON.stringify(byIcon));
      await site.goBack();
      await arrived("support.html", "");
      await site.goBack();
      await arrived("learn.html", "#talks", "talks");
      // a page gone back to by its tab opens at its top, wherever it was left: WebKit keeps a hidden column's scroll
      // (a smooth scroll to the top is dropped), and Safari paints nothing there
      // No pause before switching tab: show() in info.js now stops any section correction (toSection's loop) still
      // running from the earlier visit, which is what used to scroll Learn back down when the tab was switched quickly.
      await site.evaluate(() => document.getElementById("teachers").scrollIntoView({ behavior: "instant" }));
      await site.click('#site-nav .ic-tab[data-tab="support"]');
      await site.waitForFunction(() => location.pathname.endsWith("support.html"), null, { timeout: HANG }).catch(timedOut);
      await site.click('#site-nav .ic-tab[data-tab="learn"]');
      await site.waitForFunction(() => location.pathname.endsWith("learn.html") && document.querySelector(".site-body:not([hidden]) .ic-main")?.scrollTop === 0, null, { timeout: HANG }).catch(timedOut);
      await twoFrames(site);
      const top = await site.evaluate(() => ({ at: location.pathname.split("/").pop() + location.hash, top: document.querySelector(".site-body:not([hidden]) .ic-main").scrollTop }));
      check("a page gone back to by its tab opens at its top", top.at === "learn.html" && top.top === 0, JSON.stringify(top));
      await site.evaluate(() => document.getElementById("community").scrollIntoView());
      await site.waitForFunction(() => location.hash === "#community", null, { timeout: HANG }).catch(timedOut);
      w = await where();
      check("the address follows the section being read", w.at === "learn.html#community", JSON.stringify(w));
      // Going to the editor while a page is still opening must leave the Code tab highlighted. learn.html#talks waits
      // up to 2 s for its pictures before scrolling to Talks again; we hold the picture requests so that wait never
      // ends on its own, and pause the page's clock so the test decides when it ends. Before, showInfo() in main.js
      // called focus() after the editor had opened, which highlighted Learn again.
      {
        const slow = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        slow.setDefaultTimeout(HANG);
        await slow.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
        await slow.route(/\/site\/media\//, () => {});   // never answer, so Learn's pictures never finish loading
        const t0 = Date.now();
        await slow.clock.install({ time: t0 });
        await slow.clock.pauseAt(t0 + 1);
        // the paused clock stepped a frame at a time until the page is there (stepUntil); the check says if it never was
        const opened = await openStepped(slow, "learn.html#talks", () => location.hash === "#talks" && document.querySelector(".site-body:not([hidden]) .ic-side .docs-item.active")?.dataset.key === "talks");
        await slow.click("#site-nav .sn-code");
        const toCode = await stepUntil(slow, () => location.pathname.endsWith("code.html"));
        await slow.clock.runFor(2100);   // past info.js's 2 s wait for the pictures
        await slow.clock.runFor(200);
        const lit = await slow.evaluate(() => ({ at: location.pathname.split("/").pop(),
          code: document.querySelector("#site-nav .ic-tab-code").classList.contains("active"),
          learn: document.querySelector('#site-nav .ic-tab[data-tab="learn"]').classList.contains("active") }));
        check("going to the editor while a page is still opening leaves the Code tab highlighted, not the page's",
          opened && toCode && lit.at === "code.html" && lit.code && !lit.learn, JSON.stringify({ ...lit, opened, toCode }));
        await slow.close();
      }
      // The bar folded (#3591): its fold stays on the strip, turned down, and brings the bar back over the editor,
      // where the wordmark would open the site's home page. Folded is kept across a reload. A wide screen and a phone.
      for (const width of [1280, 390]) {
        const fp = await browser.newPage({ ...HTTPS, viewport: { width, height: 800 } });
        fp.setDefaultTimeout(HANG);
        await fp.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
        const ready = async () => { await fp.waitForFunction(() => !!window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut); await twoFrames(fp); };
        const bar = () => fp.evaluate(() => {
          const nav = document.getElementById("site-nav"), fold = nav.querySelector(".sn-close");
          return { folded: nav.classList.contains("folded"), shown: fold.offsetParent !== null, expanded: fold.getAttribute("aria-expanded"), label: fold.getAttribute("aria-label"),
            at: location.pathname.split("/").pop() + location.hash, card: !document.getElementById("info-card").hidden };
        });
        await fp.goto(BASE + "code.html");
        await ready();
        await fp.click("#site-nav .sn-close");
        await twoFrames(fp);
        const folded = await bar();
        await fp.reload();
        await ready();
        const reloaded = await bar();
        if (reloaded.shown) await fp.click("#site-nav .sn-close");
        await twoFrames(fp);
        const back = await bar();
        const isFolded = (s) => s.folded && s.shown && s.expanded === "false" && s.label === "Show the sonic-pi.net bar" && s.at === "code.html" && !s.card;
        check(`${width}px wide: the bar folded keeps its fold, turned down, across a reload, and it brings the bar back over the editor`,
          isFolded(folded) && isFolded(reloaded) && !back.folded && back.shown && back.expanded === "true" && back.label === "Hide the sonic-pi.net bar" && back.at === "code.html" && !back.card,
          JSON.stringify({ folded, reloaded, back }));
        await fp.close();
      }
      const old = [];
      for (const [from, to] of [["#mac", "index.html#mac"], ["#schools", "learn.html#teachers"], ["#learn", "learn.html"], ["#tutorial", "tutorial.html"], ["#patreon", "support.html"], ["#app", "code.html"]]) {
        // each on a page of its own, listened to until it has opened (its app there, window.sonicPi) and not as it is
        // closed: WebKit calls a load cut short an uncaught error of the page's (a module import cancelled), which is
        // the check's doing, not the site's. An error the page raised before it is reported before the evaluate's
        // answer, so the listener has it when it is taken off.
        const pg = await browser.newPage({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        pg.setDefaultTimeout(HANG);
        const heard = (e) => siteErrors.push(`from ${from}: ${e.message}`);
        pg.on("pageerror", heard);
        await pg.goto(BASE + from);
        await pg.waitForFunction((to) => location.href.endsWith(to), to, { timeout: HANG }).catch(timedOut);
        await pg.waitForFunction(() => !!window.sonicPi?.theme, null, { timeout: HANG }).catch(timedOut);
        const at = await pg.evaluate(() => location.pathname.split("/").pop() + location.hash);
        pg.off("pageerror", heard);
        if (at !== to) old.push(`${from} → ${at}, not ${to}`);
        await pg.close();
      }
      check("the old one-page links (#mac, #schools, #learn, #tutorial, #patreon, #app) land where they live now", !old.length, old.join(" | "));
      // a screen reader's view of every page: axe-core's rules, all of them but the two that are the palette's and the
      // app's viewport (colour-contrast, meta-viewport: open questions of the design, not of the markup)
      const axe = (await import("node:fs")).readFileSync(new URL("../node_modules/axe-core/axe.min.js", import.meta.url), "utf8");
      const found = [];
      for (const f of PAGES) {
        await site.goto(BASE + f);
        await site.waitForFunction(() => document.querySelector(".site-body:not([hidden]) .qs-card") || !document.querySelector("pre.sp-card"), null, { timeout: HANG }).catch(timedOut);
        await twoFrames(site);   // let the cards render
        await site.addScriptTag({ content: axe });
        const v = await site.evaluate(async () => (await window.axe.run(document, { rules: { "color-contrast": { enabled: false }, "meta-viewport": { enabled: false } } })).violations.map((x) => `${x.id} ×${x.nodes.length} (${x.nodes[0].target.join(" ").slice(0, 60)})`));
        if (v.length) found.push(`${f}: ${v.join(", ")}`);
      }
      check("every page of the site passes axe-core's accessibility rules", !found.length, found.join(" | ") || `${PAGES.length} pages`);
      check("no uncaught errors on the site's pages", siteErrors.length === 0, siteErrors.slice(0, 3).join(" | "));
      await site.close();
    }

    // ── sizes: the interface's size is the browser's zoom and the page has none of its own (shortcuts.js BROWSER_ZOOM);
    // the code's size has keys of its own, the log and the cues a few px under it (Preferences); the splits are shares of the room
    // (main.js sizes), so a zoom never leaves the code under its least or a control past the window's foot. 960×600
    // is a 1440×900 window at 150% ──
    {
      const sz = await browser.newPage({ ...HTTPS, viewport: { width: 1440, height: 900 } });
      sz.setDefaultTimeout(HANG);
      const szErrors = [];
      sz.on("pageerror", (e) => szErrors.push(e.message));
      await sz.addInitScript(() => { try { if (!sessionStorage.getItem("sz")) { sessionStorage.setItem("sz", "1"); localStorage.clear(); localStorage.setItem("sp-help-seen", "true"); } } catch {} });
      const open = async () => { await sz.goto(BASE + "#app"); await sz.waitForFunction(() => !!window.sonicPi?.editor); await settled(sz); };
      await open();
      const mac = await sz.evaluate(() => /mac|iphone|ipad|ipod/i.test(navigator.userAgentData?.platform || navigator.platform || ""));
      const codeSize = () => sz.evaluate(() => parseInt(getComputedStyle(document.documentElement).getPropertyValue("--editor-font-size"), 10));
      const before = await codeSize();
      await sz.evaluate(() => { document.activeElement?.blur(); window.__taken = []; addEventListener("keydown", (e) => { if (!["Meta", "Control", "Alt", "Shift"].includes(e.key)) window.__taken.push(e.defaultPrevented); }); });
      for (const k of mac ? ["Meta+Equal", "Meta+Minus", "Meta+0"] : ["Control+Equal", "Control+Minus", "Control+0"]) await sz.keyboard.press(k);
      const taken = await sz.evaluate(() => window.__taken), afterZoomKeys = await codeSize();
      check("the browser's zoom keys are left to the browser", taken.length === 3 && !taken.some(Boolean) && afterZoomKeys === before, JSON.stringify({ taken, before, after: afterZoomKeys }));
      // the log's text as drawn: what the stylesheet draws it at, zoomed to the code's size less the px chosen (editor.js applyLogSize)
      const logPx = () => sz.evaluate(() => {
        const base = parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--log-font-base"));
        const sizes = ["log", "cues"].map((id) => Math.round(base * Number(getComputedStyle(document.getElementById(id)).zoom) * 100) / 100);
        return sizes[0] === sizes[1] ? sizes[0] : sizes;
      });
      const zoomTo = async (width, height) => { await sz.setViewportSize({ width, height }); await sz.waitForFunction((w) => innerWidth === w, width, { timeout: HANG }).catch(timedOut); await settled(sz); };
      const firstLog = await logPx();
      for (let i = 0; i < 4; i++) await sz.keyboard.press(mac ? "Control+Equal" : "Alt+Equal");
      const grown = await codeSize(), grownLog = await logPx();
      check("the code's size has keys of its own, and the log and the cues are 7px under it", grown === before + 4 && firstLog === before - 7 && grownLog === grown - 7, JSON.stringify({ before, firstLog, grown, grownLog }));
      check("the page has no zoom buttons of its own", await sz.evaluate(() => !document.getElementById("rail-bigger") && !document.getElementById("site-bigger")));

      // how far under the code's size the log is, in Preferences, kept across a reload and on a phone's layout
      await sz.click("#btn-prefs");
      const logSlider = prefIn(sz, "Log").locator('input[aria-label="Text size"]');
      await prefTab(sz, "log");
      const slideTo = (v) => logSlider.evaluate((i, v) => { i.value = String(v); i.dispatchEvent(new Event("input", { bubbles: true })); }, v);
      await slideTo(0);
      const sameLog = await logPx(), sameSaid = await logSlider.getAttribute("aria-valuetext");
      await slideTo(-12);
      const leastLog = await logPx(), leastSaid = await logSlider.getAttribute("aria-valuetext");
      check("Preferences set how far under the code's size the log is, and say so", sameLog === grown && leastLog === grown - 12 && sameSaid === "Same as the code" && leastSaid === "12px smaller", JSON.stringify({ grown, sameLog, sameSaid, leastLog, leastSaid }));
      // the code's size in Preferences follows its keys, and its Reset puts the stylesheet's own back, the log with it
      await prefTab(sz, "code");
      const codeSlider = sz.locator('#prefs-pane input[aria-label="Code size"]');
      await sz.evaluate(() => document.activeElement?.blur());
      await sz.keyboard.press(mac ? "Control+Equal" : "Alt+Equal");
      const keyed = await codeSize(), keyedSaid = await codeSlider.getAttribute("aria-valuetext"), keyedAt = Number(await codeSlider.inputValue());
      check("the code's size in Preferences follows its keys", keyed === grown + 1 && keyedSaid === `${keyed}px` && keyedAt === keyed, JSON.stringify({ grown, keyed, keyedSaid, keyedAt }));
      await sz.click('#prefs-pane button[aria-label="Reset code size"]');
      const resetCode = await codeSize(), resetLog = await logPx(), resetSaid = await codeSlider.getAttribute("aria-valuetext"), resetAt = Number(await codeSlider.inputValue());
      check("Preferences' Reset puts the code back to its usual size, the log with it, and says so", resetCode === before && resetLog === Math.max(6, before - 12) && resetSaid === `${before}px` && resetAt === before, JSON.stringify({ before, resetCode, resetLog, resetSaid, resetAt }));
      await sz.click("#btn-prefs");
      await open();
      const keptLog = await logPx(), keptCode = await codeSize();
      check("the code's usual size is kept across a reload once reset", keptCode === before, JSON.stringify({ before, keptCode }));
      await zoomTo(700, 900);
      const phoneLog = await logPx(), phoneCode = await codeSize();
      await zoomTo(1440, 900);
      check("the log's size is kept across a reload, and on a phone's layout too", keptLog === Math.max(6, keptCode - 12) && phoneLog === Math.max(6, phoneCode - 12), JSON.stringify({ keptCode, keptLog, phoneCode, phoneLog }));
      await sz.evaluate(() => window.sonicPi.editor.setLogSmaller(7));   // the usual (editor.js LOG_SMALLER), for what follows

      const layout = () => sz.evaluate(() => {
        const r = (id) => { const b = document.getElementById(id).getBoundingClientRect(); return { top: Math.round(b.top), bottom: Math.round(b.bottom), h: Math.round(b.height) }; };
        const railBottom = Math.max(0, ...[...document.querySelectorAll("#drawer-rail button")].map((b) => Math.round(b.getBoundingClientRect().bottom)));
        return { innerH: innerHeight, main: r("main"), editor: r("editor-column"), drawer: r("drawer-column"), statusbar: r("statusbar"), sidebar: r("sidebar"), scope: r("scope-divider"), log: r("log-section"), cues: r("cue-section"), railBottom };
      });
      const onScreen = (l) => l.main.bottom <= l.innerH && l.statusbar.bottom <= l.innerH && l.railBottom <= l.innerH && l.drawer.bottom <= l.main.bottom + 1 && l.editor.h >= 80;
      const drag = async (sel, dy) => {
        const b = await sz.locator(sel).boundingBox();
        await sz.mouse.move(b.x + 12, b.y + b.height / 2);
        await sz.mouse.down();
        await sz.mouse.move(b.x + 12, b.y + b.height / 2 + dy, { steps: 8 });
        await sz.mouse.up();
        await settled(sz);
      };

      // the scope dragged as tall as it goes, then the page zoomed: the log and the cues keep their heads
      await drag("#scope-divider", 800);
      const scopeWide = await layout();
      await zoomTo(960, 600);
      const scopeZoomed = await layout();
      await zoomTo(1440, 900);
      const scopeBack = await layout();
      const heads = (l) => l.log.h >= 30 && l.cues.h >= 30 && l.cues.bottom <= l.sidebar.bottom + 1;
      check("a scope dragged tall leaves the log and the cues their room when the page is zoomed", heads(scopeWide) && heads(scopeZoomed), JSON.stringify({ wide: [scopeWide.scope, scopeWide.log, scopeWide.cues], zoomed: [scopeZoomed.scope, scopeZoomed.log, scopeZoomed.cues, scopeZoomed.sidebar] }));
      check("the scope comes back to its height when the zoom does", Math.abs(scopeBack.scope.top - scopeWide.scope.top) <= 2, JSON.stringify({ wide: scopeWide.scope, back: scopeBack.scope }));

      // the help panel's threads dragged nearly to the top, then the page zoomed
      await sz.click("#btn-help");
      await sz.evaluate(() => document.querySelector("#drawer-rail [data-drawer=insight]").click());
      await sz.waitForFunction(() => document.body.dataset.drawer === "insight");
      await drag("#drawer-divider", -800);
      const drawerWide = await layout();
      await zoomTo(960, 600);
      const drawerZoomed = await layout();
      await zoomTo(1440, 900);
      const drawerBack = await layout();
      check("a drawer dragged tall leaves the code its room and every control on screen when the page is zoomed", onScreen(drawerWide) && onScreen(drawerZoomed), JSON.stringify({ wide: drawerWide, zoomed: drawerZoomed }));
      check("the drawer comes back to its height when the zoom does", Math.abs(drawerBack.drawer.h - drawerWide.drawer.h) <= 2, JSON.stringify({ wide: drawerWide.drawer, back: drawerBack.drawer }));

      // sizes saved in pixels before they were shares, opened zoomed
      await sz.evaluate(() => { localStorage.setItem("sp-sizes", JSON.stringify({ drawer: 700, editor: 1300, scope: 600 })); localStorage.setItem("sp-drawer", JSON.stringify("insight")); });
      await zoomTo(960, 600);
      await open();
      const oldPixels = await layout();
      check("sizes saved in pixels leave the code its room and every control on screen", onScreen(oldPixels) && heads(oldPixels), JSON.stringify(oldPixels));
      await sz.evaluate(() => window.sonicPi.shortcuts.open());
      const sizeKey = await (await sz.waitForSelector(".sc-row[data-id='TextZoomIn'] .sc-key")).evaluate((e) => ({ text: e.textContent, off: e.classList.contains("off") }));
      check("the shortcut editor shows the code's size on the key that works", sizeKey.text === (mac ? "⌃=" : "Alt+=") && !sizeKey.off, JSON.stringify(sizeKey));
      check("no uncaught errors as the sizes change", szErrors.length === 0, szErrors.slice(0, 3).join(" | "));
      await sz.close();
    }

    // ── a phone: the completion popup over the code keyboard (completion/cm.js positionInfo, keyboard.js) ──
    await helpHintChecks(browser);

    // SuperSonic's folder is the page's own, engine/ (web/runtime.js). On sonic-pi.net the site's supersonic/ is
    // SuperSonic's demo, and a deploy of the demo once left the page asking there for its files and given the home
    // page: nothing played, and what failed was a worklet's MIME type. So: with supersonic/ someone else's, a program
    // plays; and with engine/version.json answered by a page, the boot fails saying where it looked. The runtime loads
    // beside the engine, and when it finished after a failed boot its "ready" covered the error in the status bar —
    // which WebKit only sometimes showed, when it happened to load the runtime slowly. So the failing boot holds the
    // runtime's wasm back until the boot has failed, and reads the status once the runtime has loaded: every run
    // takes the order that lost the error
    {
      const AWAY = "<!doctype html><html><head><title>Someone else's page</title></head><body>not the app's</body></html>";
      const boot = async (route, { runtimeAfter = false } = {}) => {
        const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
        ctx.setDefaultTimeout(HANG);
        await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
        await ctx.route(new URL(route, BASE).href, (r) => r.fulfill({ status: 200, contentType: "text/html", body: AWAY }));
        let held = false, release = () => {};
        if (runtimeAfter) {
          const later = new Promise((ok) => { release = ok; });
          await ctx.route(new URL("runtime/sp_runtime.wasm", BASE).href, async (r) => { held = true; await later; await r.continue(); });
        }
        const pg = await ctx.newPage();
        pg.setDefaultTimeout(HANG);
        await pg.goto(BASE + "code.html");
        await pg.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG });
        await pg.evaluate(() => window.sonicPi.editor.setCode("play 60, release: 0.1\nputs :engine_up"));
        await pg.click("#btn-run");
        await pg.waitForFunction(() => /engine_up/.test(document.getElementById("log").shadowRoot.textContent) || /Error/.test(document.getElementById("status-engine").textContent), null, { timeout: HANG }).catch(timedOut);
        if (runtimeAfter) {
          release();
          await pg.waitForFunction(() => window.sonicPi.runtimeVersion, null, { timeout: HANG }).catch(timedOut);
        }
        const out = await pg.evaluate(() => ({
          played: /engine_up/.test(document.getElementById("log").shadowRoot.textContent),
          status: document.getElementById("status-engine").textContent,
          error: document.getElementById("error-pane").hidden ? "" : document.getElementById("err-message").textContent,
        }));
        if (runtimeAfter) Object.assign(out, { runtimeHeld: held, runtimeLoaded: !!(await pg.evaluate(() => window.sonicPi.runtimeVersion)) });
        await ctx.close();
        return out;
      };
      const elsewhere = await boot("supersonic/**");
      check("with the site's supersonic/ someone else's (SuperSonic's demo, on sonic-pi.net), a program still plays", elsewhere.played && !/Error/.test(elsewhere.status), JSON.stringify(elsewhere));
      const unread = await boot("engine/version.json", { runtimeAfter: true });
      check("with engine/version.json answered by a page, the engine's boot fails and says where it looked, and the runtime loading after it leaves the error showing",
        unread.runtimeHeld && unread.runtimeLoaded && !unread.played && /Error/.test(unread.status) && /engine\/version\.json/.test(unread.error), JSON.stringify(unread));
    }

    // The cue log's layout (main.js addCue, style.css .cue-row), checked with cues a program sends itself, so it needs
    // nothing from the engine. The program sends one cue with a long value, then four pairs of similar long addresses
    // with short values, then one address too long for a row.
    {
      const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
      ctx.setDefaultTimeout(HANG);
      await ctx.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
      const cp = await ctx.newPage();
      cp.setDefaultTimeout(HANG);
      await cp.goto(BASE + "code.html");
      await cp.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
      const PAD = "/pad:a_long_controller_name/button";
      await cp.evaluate((PAD) => window.sonicPi.editor.setCode([
        `cue "/short", "a value much longer than the address beside it, which may have 30 percent of the row"`,
        `4.times do`,
        `  cue "${PAD}/south", 1, 1`,
        `  cue "${PAD}/south/down", 1`,
        `end`,
        `cue "${PAD}/and/then/several/more/parts/so/that/it/cannot/fit/on/one/line", 1`,
      ].join("\n")), PAD);
      await cp.click("#btn-run");
      // all ten rows, the last (the long address) drawn; then laid out, and in the log's own font (style.css: Hack, a
      // web font shown in a stand-in until it has come), as a row's widths and lines are read in it
      await cp.waitForFunction(() => { const rows = document.getElementById("cues").shadowRoot.querySelectorAll(".cue-row"); return rows.length >= 10 && !!rows[rows.length - 1].querySelector(".cue-path")?.textContent.endsWith("/on/one/line"); }, null, { timeout: HANG }).catch(timedOut);
      await twoFrames(cp);
      await cp.evaluate(() => document.fonts.ready.then(() => {}));
      // each row: its address and value, the address's share of the row's width, where the value starts, and the text
      // of each line the address is drawn on (found from where each character is drawn)
      const rows = await cp.evaluate(() => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-row")].map((row) => {
        const path = row.querySelector(".cue-path"), data = row.querySelector(".cue-data"), p = path.getBoundingClientRect(), d = data.getBoundingClientRect();
        const lines = [];
        let top = null;
        const walker = document.createTreeWalker(path, NodeFilter.SHOW_TEXT);
        for (let n = walker.nextNode(); n; n = walker.nextNode()) for (let i = 0; i < n.length; i++) {
          const letter = document.createRange();
          letter.setStart(n, i); letter.setEnd(n, i + 1);
          const y = Math.round(letter.getBoundingClientRect().top);
          if (top === null || Math.abs(y - top) > 2) { lines.push(""); top = y; }
          lines[lines.length - 1] += n.data[i];
        }
        return { address: path.textContent, value: data.textContent, lines, share: Math.round(100 * p.width / row.getBoundingClientRect().width), width: Math.round(p.width), valueAt: Math.round(d.left), valueWidth: Math.round(d.width) };
      }));
      const long = rows.find((r) => r.address.endsWith("/on/one/line"));
      check("cue log: an address too long for its row wraps before a slash, and no line is a \"/\" on its own",
        !!long && long.lines.length > 1 && long.lines.every((l) => l.startsWith("/") && l.length > 1), JSON.stringify(long?.lines));
      // the old layout gave every address at most 70% of the row once any value in the log was long
      const presses = rows.filter((r) => r.address.endsWith("/button/south/down"));
      check("cue log: an address beside a short value has over 72% of its row, though another row's long value has 30% of its own",
        presses.length === 4 && presses.every((r) => r.share > 72 && r.lines.length === 1) && rows.some((r) => r.address === "/short" && r.value.length > 60 && r.share < 30), JSON.stringify(rows.slice(0, 4).map((r) => [r.address.slice(-18), r.share, r.lines.length])));
      // from the third row of the run the longest address has been seen: those rows must have one address width and
      // one x for the value, though the addresses differ in length. The value boxes keep their own widths.
      const run = rows.filter((r) => /\/button\/south(\/down)?$/.test(r.address)).slice(2);
      const same = (of) => new Set(run.map(of)).size === 1;
      check("cue log: consecutive similar cues have the same address width and their values start at the same x",
        run.length === 6 && new Set(run.map((r) => r.address.length)).size === 2 && same((r) => r.width) && same((r) => r.valueAt) && !same((r) => r.valueWidth), JSON.stringify(run.map((r) => [r.address.length, r.width, r.valueAt, r.valueWidth])));
      await ctx.close();
    }

    // a game controller, as native's: its buttons and sticks as cues, a press and a release as their own edges. The
    // browser's Gamepad API is stood in for by a pad the check presses (the engine's front polls getGamepads), and it
    // behaves as a browser's pad does: it is not listed at all until one of its buttons is pressed, every look is given
    // new snapshot objects, and their fields are getters on a prototype. (A plain object that is there from the start
    // would pass where a real pad might not.) The engine's front looks at the pad on a timer of its own while one is
    // there (gamepad_manager.js poll); after each change the check has it look then too, so every press and release is
    // seen, as it was made, whatever the machine's speed.
    {
      const ctx = await browser.newContext({ ...HTTPS, viewport: { width: 1280, height: 900 } });
      ctx.setDefaultTimeout(HANG);
      await ctx.addInitScript(() => {
        try { localStorage.setItem("sp-help-seen", "true"); } catch {}
        const state = { listed: false, buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })), axes: [0, 0, 0, 0], stamp: 0 };
        class Button {
          #b;
          constructor(b) { this.#b = { ...b }; }
          get pressed() { return this.#b.pressed; }
          get touched() { return this.#b.pressed; }
          get value() { return this.#b.value; }
        }
        class Pad {
          #buttons = Object.freeze(state.buttons.map((b) => new Button(b)));
          #axes = Object.freeze([...state.axes]);
          #stamp = state.stamp;
          get id() { return "Xbox Wireless Controller (STANDARD GAMEPAD Vendor: 045e Product: 0b13)"; }   // as Chrome names one
          get index() { return 0; }
          get connected() { return true; }
          get mapping() { return "standard"; }
          get timestamp() { return this.#stamp; }
          get buttons() { return this.#buttons; }
          get axes() { return this.#axes; }
        }
        Object.defineProperty(Navigator.prototype, "getGamepads", { configurable: true, value: () => (state.listed ? [new Pad(), null, null, null] : [null, null, null, null]) });
        // the south button pressed or let go; the pad's first press is what lists it, and the browser says so
        window.__press = (on) => {
          Object.assign(state.buttons[0], { pressed: on, value: on ? 1 : 0 });
          state.stamp++;
          if (on && !state.listed) { state.listed = true; window.dispatchEvent(new Event("gamepadconnected")); }
        };
        window.__stick = (x) => { state.axes[0] = x; state.stamp++; };
      });
      const gp = await ctx.newPage();
      gp.setDefaultTimeout(HANG);
      await gp.goto(BASE + "code.html");
      await gp.waitForFunction(() => window.sonicPi?.editor, null, { timeout: HANG }).catch(timedOut);
      await gp.evaluate(() => window.sonicPi.editor.setCode('live_loop :pad do\n  sync "/gamepad:*/button/south/down"\n  puts :pressed\nend'));
      await gp.click("#btn-run");
      await gp.waitForFunction(() => window.sonicPi.engine?.gamepad, null, { timeout: HANG }).catch(timedOut);
      // the loop parked on its sync (the editor's waiting mark on that line), so a press from here on wakes it
      await gp.waitForSelector("#editor-mount .sp-wait", { timeout: HANG }).catch(timedOut);
      const cuesSay = (re) => gp.waitForFunction((src) => new RegExp(src).test(document.getElementById("cues").shadowRoot.textContent), re.source, { timeout: HANG }).then(() => true, () => false);
      const before = await gp.evaluate(() => window.sonicPi.engine.gamepad.deviceRows().length);
      // its first press, which is what brings it: it arrives, and that is a cue
      await gp.evaluate(() => { __press(true); window.sonicPi.engine.gamepad.poll(); });
      const arrived = await cuesSay(/\/gamepad\/devices/);
      const listed = await gp.evaluate(() => window.sonicPi.engine.gamepad.deviceRows().length);
      check("gamepad: no pad is listed before its first button press; that press lists it and makes a /gamepad/devices cue", before === 0 && arrived && listed === 1, JSON.stringify({ before, arrived, listed }));
      await gp.evaluate(() => { __press(false); window.sonicPi.engine.gamepad.poll(); });
      // pressed again, and held until this press has been seen (one more "down" in the cues pane than before it: the
      // press it arrived with may have been one already), then let go
      const downs = () => gp.evaluate(() => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-path")].filter((p) => p.textContent.endsWith("/button/south/down")).length);
      const downsBefore = await downs();
      await gp.evaluate(() => { __press(true); window.sonicPi.engine.gamepad.poll(); });
      await gp.waitForFunction((n) => [...document.getElementById("cues").shadowRoot.querySelectorAll(".cue-path")].filter((p) => p.textContent.endsWith("/button/south/down")).length > n, downsBefore, { timeout: HANG }).catch(timedOut);
      await gp.evaluate(() => { __press(false); __stick(0.8); window.sonicPi.engine.gamepad.poll(); });
      await gp.waitForFunction(() => /pressed/.test(document.getElementById("log").shadowRoot.textContent) && /\/axis\/left_x/.test(document.getElementById("cues").shadowRoot.textContent) && /\/south\/up/.test(document.getElementById("cues").shadowRoot.textContent), null, { timeout: HANG }).catch(timedOut);
      const pad = await gp.evaluate(() => ({ cues: [...document.getElementById("cues").shadowRoot.querySelectorAll(".shadow-pane > *")].map((e) => e.textContent.trim()).filter((t) => t.startsWith("/gamepad:")).map((t) => t.replace(/\[.*$/, "")), synced: /pressed/.test(document.getElementById("log").shadowRoot.textContent) }));
      const want = ["button/south", "button/south/down", "button/south/up", "axis/left_x"].every((w) => pad.cues.some((c) => c.endsWith(`/${w}`)));
      check("a game controller's buttons and sticks are cues, as native's, and a sync on a press wakes", want && pad.synced, JSON.stringify(pad));
      await ctx.close();
    }

    const phone = await browser.newContext({ ...devices["iPhone 15"], ...HTTPS });
    phone.setDefaultTimeout(HANG);
    await phone.addInitScript(() => { try { localStorage.setItem("sp-help-seen", "true"); } catch {} });
    const ph = await phone.newPage();
    ph.setDefaultTimeout(HANG);
    const phoneErrors = [];
    ph.on("pageerror", (e) => phoneErrors.push(e.message));
    await ph.goto(BASE + "#app");
    await ph.waitForFunction(() => window.sonicPi?.keys, null, { timeout: HANG });
    // a visit as anyone makes it: the flight recorder off, taking no frames and no timer
    check("the flight recorder is off until it is asked for", await ph.evaluate(() => window.sonicPi.flight.recording === false && window.sonicPi.flight.latest() === null));
    const complete = async () => {
      await ph.click('#input-dock .hg-button[data-skbtn="{tab}"]');
      await ph.waitForSelector(".cm-tooltip-autocomplete li[aria-selected]", { timeout: HANG });
    };
    await ph.evaluate(() => { const v = window.sonicPi.editor.view; window.sonicPi.editor.setCode("lin"); v.dispatch({ selection: { anchor: 3 } }); v.focus(); window.sonicPi.keyboard.open(); });
    await ph.waitForSelector("#input-dock:not([hidden])");
    // the code keyboard's arrows walk the list (once the list has settled: its source answers again after the first rows
    // show, and while that answer is awaited the list is marked disabled and the arrows do nothing: keyboard.js moves
    // the selection only when the completion's status is "active")
    await complete();
    await ph.waitForSelector(".cm-tooltip-autocomplete .cm-completionInfo", { state: "attached", timeout: HANG });   // the row's docs, which arrive after its list (not shown until asked for, at this width)
    await ph.waitForFunction(() => window.sonicPi.editor.completionStatus() === "active" && !window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete-disabled"), null, { timeout: HANG }).catch(timedOut);
    await settled(ph);
    const selected = () => ph.evaluate(() => window.sonicPi.editor.view.root.querySelector(".cm-tooltip-autocomplete li[aria-selected]")?.textContent);
    const s0 = await selected();
    await ph.click('#input-dock .hg-button[data-skbtn="{down}"]');
    const s1 = await until(async () => { const s = await selected(); return s !== s0 && s; }, ph) || await selected();
    await ph.click('#input-dock .hg-button[data-skbtn="{up}"]');
    const s2 = await until(async () => { const s = await selected(); return s === s0 && s; }, ph) || await selected();
    check("on a phone the code keyboard's ↓ and ↑ walk the completion list", !!s0 && s1 !== s0 && s2 === s0, `${s0} → ${s1} → ${s2}`);
    // Δ with the code keyboard up: the keyboard makes way, and the help pane shows
    await ph.keyboard.press("Escape");
    if (await ph.evaluate(() => !!document.body.dataset.drawer)) { await ph.click("#btn-help"); }
    await ph.evaluate(() => window.sonicPi.keyboard.open());
    await ph.waitForSelector("#input-dock:not([hidden])");
    await ph.click("#btn-help");
    const helped = await ph.waitForFunction(() => !document.body.classList.contains("kbd-open") && !!document.body.dataset.drawer, null, { timeout: HANG }).then(() => true).catch(() => false);
    check("on a phone Δ puts the code keyboard away and shows the help pane", helped,
      await ph.evaluate(() => `kbd-open ${document.body.classList.contains("kbd-open")}, pane ${document.body.dataset.drawer || "none"}`));
    await ph.click("#btn-help");   // put away again: what follows starts from the code
    // the buffers are the foot's own pads on a phone, as many across the width as the set has (workspace.js), in place
    // of the caret readout (style.css), the set's chip over them: a tap on a pad switches, as a tab does on a desktop
    await ph.keyboard.press("Escape");
    await ph.evaluate(() => window.sonicPi.keyboard.close());   // the code keyboard hides the foot, and covers the drawer, while it is up
    await ph.waitForFunction(() => getComputedStyle(document.getElementById("editor-foot")).display !== "none");
    const caretShown = await ph.evaluate(() => getComputedStyle(document.getElementById("caret-pos")).display !== "none");
    const pads = await ph.locator("#buffer-tabs .buffer-tab").count(), size = await ph.evaluate(() => window.sonicPi.workspace.size);
    await ph.click("#buffer-tabs .buffer-tab[data-idx='2']");
    await ph.waitForFunction(() => window.sonicPi.editor.active === 2 && document.querySelector("#buffer-tabs .buffer-tab.active")?.dataset.idx === "2", null, { timeout: HANG }).catch(timedOut);
    const activeBuffer = await ph.evaluate(() => window.sonicPi.editor.active);
    const lit = await ph.locator("#buffer-tabs .buffer-tab.active").getAttribute("data-idx");
    check("on a phone the buffers are pads across the foot, and a tap switches",
          !caretShown && pads === size && activeBuffer === 2 && lit === "2", `caret ${caretShown}, ${pads} pads of ${size}, active ${activeBuffer}, lit ${lit}`);
    // (the foot is a row of its own under the code on a narrow page, not floating over it: layoutChecks)
    // a tap on the divider's chevron leaves neither it nor the bar lit: a touch screen keeps :hover on what was tapped,
    // so the highlight is only for a pointer that hovers (style.css, @media (hover: hover))
    {
      const name = "on a phone a tapped divider is not left lit";
      if (await ph.evaluate(() => matchMedia("(hover: hover)").matches)) skip(name, "this engine's phone reports a pointer that hovers");
      else {
        // the panel open, and laid out: then the divider is there or it is not (a phone may have none)
        if (!(await ph.evaluate(() => !!document.body.dataset.drawer))) await ph.click("#btn-help");
        await ph.waitForFunction(() => !!document.body.dataset.drawer, null, { timeout: HANG }).catch(timedOut);
        await settled(ph);
        const shown = await ph.evaluate(() => document.getElementById("divider-full").getBoundingClientRect().height > 0);
        if (!shown) skip(name, "no divider shows on a phone");
        else {
          await ph.tap("#divider-full");
          await settled(ph);
          const lit = await ph.evaluate(() => {
            const probe = document.createElement("div");
            probe.style.background = "var(--HighlightedBackground)";
            document.body.append(probe);
            const hi = getComputedStyle(probe).backgroundColor;
            probe.remove();
            const bg = (id) => getComputedStyle(document.getElementById(id)).backgroundColor;
            return { hi, bar: bg("drawer-divider"), grip: bg("divider-grip") };
          });
          check(name, lit.bar !== lit.hi && lit.grip !== lit.hi, JSON.stringify(lit));
          await ph.tap("#divider-grip");   // the panel back, as it was
          await settled(ph);
        }
      }
    }
    if (await ph.evaluate(() => !!document.body.dataset.drawer)) await ph.click("#btn-help");
    await ph.evaluate(() => window.sonicPi.editor.setCode("live_loop :still do\n  play 60, release: 0.1\n  sleep 0.25\nend"));
    await ph.click("#btn-run");
    const phonePlays = await ph.waitForFunction(() => /:still/.test(document.getElementById("status-jobs")?.getAttribute("title") ?? ""), null, { timeout: HANG }).then(() => true).catch(() => false);
    // the run's start over (the page sounding, its loading mark gone: loading-stop.js; the scopes in view, the nav
    // bar's on a phone, saying they have sound, in the first frame they have some to show: loopscope.js sayHeard), and
    // the watch from then on
    await ph.waitForFunction(() => document.body.classList.contains("sounding") && !document.body.classList.contains("loading")
      && [...document.querySelectorAll("#site-nav canvas.sn-scope, #scope-canvas")].every((c) => !c.getClientRects().length || c.dataset.sound === "on"), null, { timeout: HANG }).catch(timedOut);
    const heardPhone = await stillness(ph);
    await ph.click("#btn-stop");
    check("the phone's page stays still as a program plays", phonePlays && still(heardPhone), JSON.stringify({ plays: phonePlays, heard: heardPhone }));
    // The Threads pane's Processes view on a phone: its tabs and Pause on one row, Pause by its icon and still named;
    // its counts a table in a box over the tree's top left corner, the tree with the pane's room, and nothing of the
    // tree drawn under the box, as it plays (process-tree.js drawFrame: a row level with the box is drawn beside it).
    // Four quiet loops before a busy one put the tree's root, and its run, where the box stands
    {
      await ph.evaluate(() => window.sonicPi.editor.setCode("live_loop :a do\n  sleep 1\nend\nlive_loop :b do\n  sleep 1\nend\nlive_loop :c do\n  sleep 1\nend\nlive_loop :d do\n  sleep 1\nend\nlive_loop :e do\n  play_chord [60, 64, 67], release: 1\n  sleep 0.5\nend"));
      await ph.click("#btn-run");
      await ph.evaluate(() => document.querySelector("#drawer-rail [data-drawer=insight]").click());
      await ph.waitForFunction(() => window.sonicPi.processTree().some((n) => n.label === "live_loop :e" && n.x != null), null, { timeout: HANG }).catch(timedOut);
      // Three chords (nine sounds) played first, the tree's nodes all there, then a look every nine of the page's
      // frames, ten of them. How far the tree has glided by each look is the machine's (process-tree.js ease steps by
      // performance.now) and decides nothing: each frame draws every node where it is then, clear of the box (drawFrame:
      // one level with the box is drawn beside it, gliding or not), and the snapshot is those places, so nothing under
      // the box holds on every frame or the page is wrong.
      await played(ph, 9);
      const looks = [];
      for (let i = 0; i < 10; i++) {
        looks.push(await ph.evaluate(() => {
          const host = document.getElementById("insight-pane"), root = host.shadowRoot, rect = (el) => el.getBoundingClientRect();
          const tabs = rect(root.querySelector(".insight-views")), pause = rect(root.querySelector(".insight-pause-seg")), head = rect(root.querySelector(".insight-head"));   // Pause in its own track, beside the tabs' track: the two tracks one height
          const box = rect(root.querySelector(".ptree-head")), canvas = rect(root.querySelector(".ptree-canvas canvas")), pane = rect(host);
          const counts = [...root.querySelectorAll(".ptree-n")].map((n) => Math.round(rect(n).right));
          // what is drawn: each node, and its label under it as wide as the tree draws it
          const c = document.createElement("canvas").getContext("2d");
          c.font = `${getComputedStyle(document.documentElement).getPropertyValue("--t-label").trim()} ui-monospace, Menlo, monospace`;
          const b = { x0: box.left - canvas.left, y0: box.top - canvas.top, x1: box.right - canvas.left, y1: box.bottom - canvas.top };
          const tree = window.sonicPi.processTree().filter((n) => n.x != null);
          const under = tree.filter((n) => {
            const sound = n.kind === 7 || n.kind === 8, half = Math.max(n.r + 1, sound ? 0 : c.measureText(n.label.replace(/^(live_loop|in_thread|with_fx) /, "")).width / 2);
            return n.x + half > b.x0 && n.x - half < b.x1 && n.y - n.r < b.y1 && n.y + n.r + (sound ? 0 : 15) > b.y0;
          }).map((n) => n.label);
          return { oneRow: pause.top < tabs.bottom && pause.bottom > tabs.top, sameHeight: Math.abs(pause.height - tabs.height) < 1.5, boxOver: box.top >= canvas.top - 1,
            treeShare: Math.round((100 * canvas.height) / (pane.bottom - head.bottom)), table: counts.length === 8 && counts.every((r) => r === counts[0]), nodes: tree.length, under };
        }));
        await ph.evaluate(() => new Promise((r) => { let n = 9; const on = () => (--n > 0 ? requestAnimationFrame(on) : r()); requestAnimationFrame(on); }));
      }
      const pauseNamed = await ph.getByRole("button", { name: "Pause", exact: true }).isVisible().catch(() => false);
      await ph.click("#btn-stop");
      const last = looks.at(-1), under = [...new Set(looks.flatMap((l) => l.under))];
      check("on a phone the Processes view has its tabs and Pause on one row, its counts a table in a box over the tree, and draws nothing of the tree under the box",
        pauseNamed && last.oneRow && last.sameHeight && last.boxOver && last.treeShare >= 95 && last.table && last.nodes >= 10 && under.length === 0, JSON.stringify({ pauseNamed, ...last, under }));
    }
    check("no uncaught errors on the phone page", phoneErrors.length === 0, phoneErrors.slice(0, 3).join(" | "));
    await phone.close();
    await flashLeftChecks(browser);
    await recordChecks(browser);
    await historyChecks(browser);
    await layoutChecks(browser);
    await completionChecks(browser);
    await indentChecks(browser);
    await paneChecks(browser);
    await sampleRefusedChecks(browser);
    await growthChecks(browser);
    await logScrollChecks(browser); await logFormChecks(browser);
    await docsChecks(browser);
    await insertDragChecks(browser);
    await cardChecks(browser);
    await lostServerChecks(browser);
    await partLoadedChecks(browser);
    await reopenChecks(browser);
    await cornerChecks(browser);
    await hostTempoChecks(browser);
    await bufferBarChecks(browser);
    await pluginShareChecks(browser);
    await brandChecks(browser);
    await pageHeightChecks(browser);
    await scopeRestChecks(browser);
  } finally {
    await browser.close();
  }
}

console.log("");
for (const e of [...new Set(results.map((r) => r.engine))]) {
  const rs = results.filter((r) => r.engine === e);
  const bad = rs.filter((r) => !r.ok), skipped = rs.filter((r) => r.skipped);
  console.log(`${e.padEnd(8)} ${rs.length - bad.length - skipped.length} ok · ${skipped.length} skipped · ${bad.length} FAIL${bad.length ? `: ${bad.map((r) => r.name).join("; ")}` : ""}`);
}
process.exit(results.some((r) => !r.ok) ? 1 : 0);
