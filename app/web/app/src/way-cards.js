// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The home page's three ways in, as cards (home.html .way-cards, site.css). The Plugin's has code, drawn lit as the
// editor draws code that is running, by the editor's own code (flash-fade.js litShapes and its shapes' elements, styled by
// style.css .sp-flash-wash): the live loop as one bracket from its do to its end, each line that sounds a shape of its
// own, all held lit at the editor's rest. Under a mouse, or the keyboard's focus, the code runs, with nothing sounding,
// and moves only as the editor's does: on each sound its line's dashes tick a step, and on each round the loop's do. A
// tick is an even step, then still. The timings are the code's own (each line's data-hit and data-sleep, home.html), at
// BPM; a line with data-on sounds only on the rounds whose step in it is a 1, as `on: kick.tick` does. A ring the code
// ticks through (its elements marked data-step) has the editor's light on an element (look-fade.js), one on at each
// round; and the loop's scope shows what its sounds would be (card-scope.js). With Reduce motion (main.js, body.reduce-motion) it stays still. On a phone or a tablet held upright
// the page's scrolling plays it, forwards and back: all of it is worked out from where the page is (wayCard seek). The Web's and the App's cards have no code:
// only their edge is drawn here.
// mountCodeLane() runs the same animation on the Sonic Pi track's code in the DAW diagram (partials/daw-track.html),
// with no edge, whenever most of the track is on screen.
import { flashCore, litShapes, LINE_REF } from "./flash-fade.js";
import { cardScope } from "./card-scope.js";
import { CARD_CUT, cutEdge } from "./cut-edge.js";
import { mountHoloBar } from "./holo-bar.js";
import { LOOK_IN_MS, LOOK_TRAIL, lookFadeIn, newLookPatch } from "./look-fade.js";

// flash-fade.js's (DASH_STEP, DASH_MS, DASH_PERIOD, REST), in px on a line of LINE_REF: a shape's own are these times its k
const STEP = 5, TICK_MS = 80, PERIOD = 20, REST = 0.5;
const BPM = 60;
const MOST = 0.6;                       // how much of a card is on screen for its code to run, where there is no mouse
const SCROLL_MS = 5;                    // ms of the code to each px scrolled, on a phone or a tablet held upright: at 200px a second it goes at its own speed
const FROM = 2000;                      // px from the top of the screen: where a card's top is at the code's start, below any screen
const AHEAD = 100;                      // ms: how far ahead the moments are put on the page's timeline
const shapesOf = flashCore({ still: () => false, fadeMs: () => 0, litLines: null });   // its shapes' elements alone (shapeEl, drop)

// an animation in a slot of its element's own, the one before it there cancelled: WebKit keeps every animation until
// it is cancelled, and walks them all whenever it works out the page's styles (flash-fade.js play)
const play = (el, slot, target, keyframes, timing, at) => {
  el[slot]?.cancel();
  const a = (el[slot] = target.animate(keyframes, timing));
  a.startTime = at;
  return a;
};
// its dashes one step on, at `at` (the page's timeline), and left there: filled both ways, so they stay where the last
// tick left them until this one starts (filled forwards only, they showed where they were first drawn in between,
// and jumped back and on again at every tick)
const tick = (el, k, at) => {
  const from = el.sp_at ?? 0, to = from + STEP;
  el.sp_at = to % PERIOD;
  play(el, "sp_tick", el.sp_edge, [{ strokeDashoffset: `${-from * k}px` }, { strokeDashoffset: `${-to * k}px` }], { duration: TICK_MS, easing: "linear", fill: "both" }, at);
};

/** The home page's diagram of what Sonic Pi connects to (home.html .studio): the edges of its frames, the DAW's and the
 *  browser's, and the table beside it, where a version's column is its name in the diagram: pressed, it is chosen. Under a
 *  mouse a column shows its version, until the mouse is off it. */
export function mountStudio(host) {
  const heads = [...host.querySelectorAll("#connectivity .conn-table thead th")];
  const table = heads[0]?.closest("table");
  if (table) {
    const studio = host.querySelector(".studio");
    const show = (way) => { studio.querySelector(`[value="${way}"]`).checked = true; };
    const wayAt = (e) => heads[e.target.closest("th, td")?.cellIndex]?.dataset.way;
    let chosen = studio.querySelector(":checked").value;
    studio.addEventListener("change", (e) => { chosen = e.target.value; });
    table.addEventListener("click", (e) => { chosen = wayAt(e) ?? chosen; show(chosen); });
    table.addEventListener("pointerover", (e) => { if (e.pointerType === "mouse") show(wayAt(e) ?? chosen); });   // not a finger's, on its way to a scroll
    table.addEventListener("pointerleave", () => show(chosen));
  }
  for (const f of host.querySelectorAll(".studio-frame")) cutEdge(f, 12);   // landing.css .studio --cut
}

/** One card: its edge and its code's lit lines drawn, and what each moment of its code does to them. edge: false leaves
 *  out the card edge. Without a .wc-pane, the lit layer goes in `card` itself. */
function wayCard(card, { edge = true } = {}) {
  // the code's own box, under the Plugin's window's bar; the Web's and the App's cards have none, and no lines
  const art = card.querySelector(".wc-pane") ?? card, layer = document.createElement("span");
  const lines = [...card.querySelectorAll(".wc-line")];
  layer.className = "wc-lit";
  if (lines.length) art.prepend(layer);   // under the code, as the editor's layer is
  if (edge) cutEdge(card, CARD_CUT);
  const n = (l) => lines.indexOf(l) + 1;   // a line's number, as litShapes counts them
  // one round of the code: each line that sounds, at its beat; and the round's length in beats
  const hits = [];
  let beats = 0;
  for (const l of lines) {
    if (l.hasAttribute("data-hit")) hits.push({ line: n(l), beat: beats, voice: l.dataset.voice, on: l.dataset.on ? [...l.dataset.on].map(Number) : null });
    beats += Number(l.dataset.sleep) || 0;
  }
  const round = beats || 1;
  const byOf = (m) => { const l = lines[m - 1]; return l.hasAttribute("data-hit") ? l.dataset.hit || "sound" : l.dataset.block === "loop" ? "block" : l.dataset.block ?? null; };
  const inOf = (l) => Number(l.style.getPropertyValue("--in")) || 0;
  // a block's end: the next line at its indent, if that is an end (flash-fade.js blockEndLine)
  const endOf = (m) => {
    const at = inOf(lines[m - 1]);
    for (let j = m; j < lines.length; j++) if (inOf(lines[j]) === at) return lines[j].textContent.trim() === "end" ? j + 1 : 0;
    return 0;
  };
  const scope = lines.length ? cardScope() : null;
  let shapes = new Map(), k = 1;   // line -> its shape's <svg>
  // the ring's elements, each with its light in it (site.css), so it is on it however the window is turned or its letters come out
  const lights = [...card.querySelectorAll("[data-step]")].map((s) => s.appendChild(newLookPatch()));

  const draw = () => {
    const { width: w, height: h } = card.getBoundingClientRect();
    if (!w || !h) return;   // its page is not the one on show
    // the code's lines, measured in the pane's own frame, as the editor's rows (flash-fade.js litShapes)
    const rowOf = (m) => {
      const l = lines[m - 1];
      let left = l.offsetLeft, top = l.offsetTop;
      for (let el = l.offsetParent; el && el !== art && art.contains(el); el = el.offsetParent) { left += el.offsetLeft; top += el.offsetTop; }
      return { boxes: [{ left, top, width: l.offsetWidth, height: l.offsetHeight }], top, bottom: top + l.offsetHeight };
    };
    if (!lines.length) return;   // no code
    k = lines[0].offsetHeight / LINE_REF;
    const kept = new Map([...shapes].map(([m, el]) => [m, el.sp_at ?? 0]));
    for (const el of shapes.values()) { shapesOf.drop(el); el.remove(); }
    shapes = new Map();
    const lit = lines.map((l, i) => i + 1).filter((m) => byOf(m));
    for (const sh of litShapes({ lines: lit, byOf, rowsOf: rowOf, endOf, k, apart: new Set(lit) })) {
      const el = shapesOf.shapeEl({ ...sh, glow: false });
      el.dataset.by = byOf(sh.line);
      el.sp_at = kept.get(sh.line) ?? 0;
      el.sp_edge.style.strokeDashoffset = `${-el.sp_at * k}px`;
      el.style.opacity = REST;   // held lit, at the editor's rest
      layer.append(el);
      shapes.set(sh.line, el);
    }
    // the loop's scope, from its do to the window's edge: a line while the code is still
    const loop = lit.find((m) => byOf(m) === "block"), o = loop && shapes.get(loop);
    layer.querySelector(".wc-alive")?.remove();
    if (o) {
      const r = rowOf(loop), x = r.boxes[0].left + r.boxes[0].width + 12 * k, y = Math.round(r.top + r.boxes[0].height / 2);
      const line = document.createElement("span");
      line.className = "wc-alive";
      Object.assign(line.style, { left: `${x}px`, top: `${y}px` });
      Object.assign(scope.el.style, { left: `${x}px`, top: `${r.top}px`, width: `calc(100% - ${x + 8}px)`, height: `${r.boxes[0].height}px` });
      layer.append(line, scope.el);
    }
  };
  new ResizeObserver(draw).observe(card);
  draw();

  return {
    /** One round's sounds, each its beat in the round. */
    moments: hits.map((x) => x.beat),
    round,
    /** Round `r`, starting at `at`, ms on the page's timeline, and `ms` long: the loop's do ticks, and the ring's light
     *  moves on to its next element, the last one's fading out over the editor's trail. */
    round0(at, r, ms) {
      const light = lights[r % lights.length];
      if (light) { light.sp_look?.cancel(); light.sp_look = lookFadeIn(light, at, ms, LOOK_TRAIL.ms); }
      for (const [m, el] of shapes) if (byOf(m) === "block") tick(el, k, at);
    },
    /** The i-th sound of round `r`, at `at`: its line's dashes tick, if it sounds on that round. */
    hit(i, at, r) {
      const h = hits[i], el = shapes.get(h.line);
      if (h.on && !h.on[r % h.on.length]) return;
      if (el) tick(el, k, at);
      scope.hit(h.voice, at);
    },
    /** Its code as it is `t` ms in, `ms` to a round, forwards or back: all of it worked out from t. null: at rest again. */
    seek(t, ms) {
      if (t === null) { for (const l of lights) l.style.opacity = ""; scope?.seek(null); return; }
      const rounds = Math.floor(t / ms), beat = ms / round, sounded = [];
      const ticked = (at) => Math.min(1, Math.max(0, (t - at) / TICK_MS));
      const put = (el, steps) => {
        if (!el) return;
        el.sp_tick?.cancel();
        el.sp_at = (steps * STEP) % PERIOD;
        el.sp_edge.style.strokeDashoffset = `${-el.sp_at * k}px`;
      };
      for (const [m, el] of shapes) if (byOf(m) === "block") put(el, rounds + ticked(rounds * ms));
      for (const h of hits) {
        let steps = 0;
        for (let r = 0; r <= rounds; r++) {
          const at = r * ms + h.beat * beat;
          if (at > t || (h.on && !h.on[r % h.on.length])) continue;
          steps += ticked(at);
          sounded.push({ voice: h.voice, at });
        }
        put(shapes.get(h.line), steps);
      }
      lights.forEach((l, i) => {
        const r = rounds - ((((rounds - i) % lights.length) + lights.length) % lights.length), age = t - r * ms;   // since it was last lit
        l.sp_look?.cancel();
        l.style.opacity = r < 0 ? 0 : Math.min(1, age / LOOK_IN_MS, Math.max(0, 1 - (age - ms) / LOOK_TRAIL.ms));
      });
      scope?.seek(sounded.filter((h) => h.voice && t - h.at < 1000), t);
    },
    /** Its code begins to run, or stops. */
    run(on) { scope?.run(on); },
  };
}

/**
 * A card's code running while a mouse is over the card, or the keyboard's focus is on it, or, where there is no mouse,
 * while most of it is on screen; from its first round each time, and still otherwise. With no mouse and the screen upright,
 * the page's scrolling is its clock instead: on as it goes up, back as it comes down, and still when it is still.
 */
function runWhilePointedAt(el, card, { whenSeen = false } = {}) {
  if (!card.moments.length) return;   // no code
  const beat = 60000 / BPM;
  const still = () => document.body.classList.contains("reduce-motion") || matchMedia("(prefers-reduced-motion: reduce)").matches;
  const noMouse = matchMedia("(hover: none)");
  const upright = matchMedia("(hover: none) and (orientation: portrait)"), byScroll = () => upright.matches && !whenSeen;
  let frame = 0, sought = false;
  const seek = () => {
    frame = 0;
    const r = el.getBoundingClientRect(), on = byScroll() && !still() && r.height > 0 && r.bottom > 0 && r.top < innerHeight;
    if (on) card.seek(Math.max(0, FROM - r.top) * SCROLL_MS, card.round * beat);
    else if (sought) card.seek(null);
    sought = on;
  };
  const ask = () => { frame ||= requestAnimationFrame(seek); };
  let pointed = false, focused = false, seen = false, timer = 0, start = 0, r = 0, i = 0;   // the next moment: its round, and its sound in that round
  const pass = () => {
    const now = performance.now();
    for (;;) {
      const roundAt = start + r * card.round * beat, at = roundAt + card.moments[i] * beat;
      if (at > now + AHEAD) break;
      if (at >= now - 40) {   // one missed (the page was away) is passed over, not played late
        if (i === 0) card.round0(roundAt, r, card.round * beat);
        card.hit(i, at, r);
      }
      if (++i >= card.moments.length) { i = 0; r++; }
    }
    timer = setTimeout(pass, AHEAD / 2);
  };
  const set = () => {
    const on = !byScroll() && (pointed || focused || (seen && (whenSeen || noMouse.matches))) && !document.hidden && !still();
    if (on === (timer !== 0)) return;
    clearTimeout(timer);
    timer = r = i = 0;
    card.run(on);
    if (on) { start = performance.now(); pass(); }
  };
  el.addEventListener("pointerenter", (e) => { pointed = e.pointerType !== "touch"; set(); });
  el.addEventListener("pointerleave", () => { pointed = false; set(); });
  el.addEventListener("focus", () => { focused = el.matches(":focus-visible"); set(); });
  el.addEventListener("blur", () => { focused = false; set(); });
  document.addEventListener("visibilitychange", set);
  if (!whenSeen) {
    document.addEventListener("scroll", ask, { passive: true, capture: true });   // whatever scrolls the page it is on
    upright.addEventListener("change", () => { set(); ask(); });
    new ResizeObserver(ask).observe(el);
  }
  new IntersectionObserver((all) => { seen = all.at(-1).intersectionRatio >= MOST; set(); }, { threshold: MOST }).observe(el);
}

/** The cards in `host` (home.html .way-cards), drawn. */
export function mountWayCards(host) {
  for (const el of host.querySelectorAll(".way-card")) runWhilePointedAt(el, wayCard(el));
  for (const c of host.querySelectorAll(".wc-foil")) mountHoloBar(c.closest(".way-card"), c);
  host.classList.add("wc-drawn");
}

/** Runs the editor's animation on the code in the DAW diagram's Sonic Pi track (partials/daw-track.html .daw-lane),
 *  without a card edge, whenever most of the track is on screen, with or without a mouse. */
export function mountCodeLane(lane) {
  runWhilePointedAt(lane, wayCard(lane, { edge: false }), { whenSeen: true });
}
