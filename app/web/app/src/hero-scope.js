// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The scope over the home page's three cards (home.html .way-scope, site.css): Sonic Pi's scope of bars (scope.js
// drawBars), the left channel up and the right down, of one of its samples (hero-scope-data.js). Scrolling the page plays
// through the sound, silently. A card pointed at, or reached with the keyboard, turns all of it that card's colour, and
// the mouse moving over the card goes through the sound as scrolling does: it stops when the mouse does, and once the
// card is left it goes back to where the scrolling has it. On a phone it keeps its own two colours.
// Unlike the app's: its bars fill all but a hairline of their room; it rises out of the flat line and goes back down into
// it at the sides, where the app's starts at its full height; and on a light page the bars before leave no fading steps,
// which look milky on white.
// The canvas is part of the page and scrolls with it, so it is drawn only when what is on it changes. With Reduce motion
// it is one picture, and changes only its colour.
import { A_SECOND, BARS, LEVELS, PICTURES } from "./hero-scope-data.js";

const WAYS = ["web", "plugin", "app"];     // the cards. Theirs are its colours (site.css --c): the Web's up and the Plugin's down, as the app's scope's are
const MOST = 256;                          // bars: the app's most
const SIDE = 0.025, WIDEST = 1.15;         // the flat line at each side, of the page's width; and the most the rest is, of the cards' width: on a wide window the line is longer, and not the sound
const RISE = 0.13, FALL = 0.2;             // of the rest: the way up and the way down
const STILL_AT = 0.4;                      // how far through the sound, with Reduce motion
const KEEP = 1 - 70 / 255, STEPS = 8;      // scope.js BARS_KEEP: what is left of a picture in the next, 30 a second; and how many before are drawn
const HOLD = 0.5, DROP = 45 / 70;          // spectrum.js: a peak holds this many seconds, then falls this much a second
const REACH = 0.5, REACH_PX = 450;         // the mouse over a card: how much of the sound it goes through before it turns back, and how far the mouse goes for that
const FOLLOW_MS = 80;                      // how closely it follows the mouse: 63% of the way in this
const COLOUR_MS = 90;                      // how quickly it takes a card's colour: 63% of the way in this

const clamp = (v) => Math.min(1, Math.max(0, v));
const ease = (t) => t * t * (3 - 2 * t);
const mix = (a, b, t) => a + (b - a) * t;

/** The scope over the cards in `host` (.way-scope). Returns what draws it again for a new theme. Mounted already
 *  (first-paint.js), the same, and drawn again now: the theme may have come since. */
export function mountHeroScope(host) {
  if (host.sp_recolour) { host.sp_recolour(); return host.sp_recolour; }
  const canvas = host.querySelector(".ws-canvas"), g = canvas.getContext("2d");
  const page = host.closest(".ic-main"), cards = WAYS.map((way) => host.querySelector(`.way-card[data-way="${way}"]`));
  const lessMotion = matchMedia("(prefers-reduced-motion: reduce)");
  const still = () => document.body.classList.contains("reduce-motion") || lessMotion.matches;
  const dot = new OffscreenCanvas(1, 1).getContext("2d", { willReadFrequently: true });
  const rgb = (colour) => { dot.fillStyle = colour; dot.fillRect(0, 0, 1, 1); return [...dot.getImageData(0, 0, 1, 1).data].slice(0, 3); };
  let width = 0, height = 0, dpr = 1, step = 4, count = 0, levels = [];   // levels: each picture's bars for this width, the left's then the right's
  let inks = [], light = false, pointed = -1;
  let scrolled = 0, away = 0, goal = 0;   // how far through the sound the scrolling has it, 0 to 1; how far from there it is; and how far the mouse has asked for
  let reach = REACH, travelled = 0, mouse = null;   // the way it goes, and how far, for this card; how far the mouse has gone over it, px; and where the mouse was
  let now = null, drawn = "", frame = 0, last = 0;   // now: the colours of its two halves, on their way to those they should be

  function colours() {
    inks = cards.map((card) => rgb(getComputedStyle(card).getPropertyValue("--c").trim()));
    light = document.documentElement.dataset.ground === "light";
  }

  function measure() {
    const at = host.getBoundingClientRect(), side = page.getBoundingClientRect();
    if (!at.width) return;   // its page is not the one on show
    width = page.clientWidth;
    height = Math.round(parseFloat(getComputedStyle(canvas).height));   // site.css --scope
    dpr = Math.min(2, devicePixelRatio);
    canvas.width = Math.round(width * dpr);
    canvas.height = Math.round(height * dpr);
    Object.assign(canvas.style, { left: `${side.left - at.left}px`, width: `${width}px` });
    g.setTransform(dpr, 0, 0, dpr, 0, 0);
    const wide = Math.min(width * (1 - 2 * SIDE), at.width * WIDEST);
    step = Math.max(4, Math.ceil(wide / MOST));
    count = Math.ceil(width / step);
    const first = Math.round((width - wide) / 2 / step), over = count - 2 * first;
    levels = Array.from({ length: PICTURES }, (_, p) => {
      const out = new Float32Array(count * 2);
      for (let ch = 0; ch < 2; ch++) for (let i = 0; i < over; i++) {   // each the mean of the sound's bars it covers
        const from = Math.floor((i * BARS) / over), to = Math.max(from + 1, Math.floor(((i + 1) * BARS) / over));
        let sum = 0;
        for (let b = from; b < to; b++) sum += LEVELS.charCodeAt((p * 2 + ch) * BARS + b) - 35;
        out[ch * count + first + i] = (sum / (to - from) / 56) * ease(clamp((i + 1) / over / RISE)) * ease(clamp((over - i) / over / FALL));
      }
      return out;
    });
    colours();
    drawn = "";
    draw(performance.now());
  }

  /** Bar `i`'s level at `p`, in pictures: between the two it falls between. */
  const level = (p, i) => { const at = Math.max(0, Math.min(PICTURES - 1, p)), a = Math.floor(at), b = Math.min(PICTURES - 1, a + 1); return mix(levels[a][i], levels[b][i], at - a); };

  function draw(time) {
    frame = 0;
    const top = canvas.getBoundingClientRect().top, view = innerHeight, calm = still();
    if (!count || top + height < 0 || top > view) { last = 0; return; }
    const want = pointed >= 0 ? [inks[pointed], inks[pointed]] : [inks[0], inks[1]];
    const passed = last ? Math.min(time - last, 50) : 16, share = calm || !now ? 1 : 1 - Math.exp(-passed / COLOUR_MS);
    now = want.map((ink, half) => ink.map((v, c) => { const next = mix(now?.[half][c] ?? v, v, share); return Math.abs(next - v) < 1 ? v : next; }));
    const there = now.every((ink, half) => ink.every((v, c) => v === want[half][c]));
    const fills = now.map((ink) => `rgb(${ink.map(Math.round).join(" ")})`);
    scrolled = clamp((view - top - height / 2) / view);   // from its coming into the window to its leaving
    away = calm ? 0 : mix(away, goal, 1 - Math.exp(-passed / FOLLOW_MS));
    if (Math.abs(away - goal) < 0.0005) away = goal;
    const moving = !there || (!calm && away !== goal), at = (calm ? STILL_AT : clamp(scrolled + away)) * (PICTURES - 1);
    last = moving ? time : 0;
    const key = `${at} ${fills}`;
    if (key !== drawn) { drawn = key; paint(at, fills); }
    if (moving) soon();
  }

  function paint(at, fills) {
    const mid = Math.round(height / 2), most = height * 0.56, bar = step - 1 / dpr, snap = (v) => Math.round(v * dpr) / dpr;   // to the screen's pixels, so no edge is blurred
    g.clearRect(0, 0, width, height);
    for (let ch = 0; ch < 2; ch++) {
      // a bar's part from `low` to `high` px from the middle line
      const part = (i, low, high) => { const a = snap(low), b = snap(high); if (b > a) g.rect(i * step, ch ? mid + 1 + a : mid - 1 - b, bar, b - a); };
      const tall = new Float32Array(count);
      g.fillStyle = fills[ch];
      g.globalAlpha = 1;
      g.beginPath();
      for (let i = 0; i < count; i++) { tall[i] = Math.max(1, level(at, ch * count + i) * most); part(i, 0, tall[i]); }
      for (let i = 0; i < count; i++) {   // the peaks: where the bars have lately been
        let peak = 0;
        for (let p = Math.floor(at); p >= 0 && p > at - 1.2 * A_SECOND; p--) peak = Math.max(peak, levels[p][ch * count + i] - Math.max(0, (at - p) / A_SECOND - HOLD) * DROP);
        if (peak * most > tall[i] + 2) part(i, peak * most - 1.5, peak * most);
      }
      g.fill();
      for (let s = 1; !light && s <= STEPS; s++) {   // and what is left of the taller bars before
        g.globalAlpha = KEEP ** s;
        g.beginPath();
        for (let i = 0; i < count; i++) { const was = level(at - (s * A_SECOND) / 30, ch * count + i) * most; if (was > tall[i] + 0.5) { part(i, tall[i], was); tall[i] = was; } }
        g.fill();
      }
    }
    g.globalAlpha = 1;
  }

  const soon = () => { frame ||= requestAnimationFrame(draw); };
  const point = (k) => {
    pointed = k;
    goal = travelled = 0;
    reach = scrolled > 0.5 ? -REACH : REACH;   // towards whichever end is further
    soon();
  };
  for (const [k, card] of cards.entries()) {
    card.addEventListener("pointerenter", (e) => { if (e.pointerType !== "touch") { point(k); mouse = [e.clientX, e.clientY]; } });
    card.addEventListener("pointermove", (e) => {
      if (e.pointerType === "touch" || pointed !== k || !mouse) return;
      travelled += Math.hypot(e.clientX - mouse[0], e.clientY - mouse[1]);
      mouse = [e.clientX, e.clientY];
      goal = (reach * (1 - Math.cos((Math.PI * travelled) / REACH_PX))) / 2;   // slowing to turn round at each end
      soon();
    });
    card.addEventListener("pointerleave", () => { point(-1); mouse = null; });
    card.addEventListener("focus", () => { if (card.matches(":focus-visible")) point(k); });
    card.addEventListener("blur", () => point(-1));
  }
  addEventListener("scroll", soon, { capture: true, passive: true });   // whichever scrolls: the page beside its list, or the two together
  lessMotion.addEventListener("change", soon);
  const sizes = new ResizeObserver(measure);
  for (const el of [host, page]) sizes.observe(el);
  measure();
  return (host.sp_recolour = () => { colours(); now = null; drawn = ""; soon(); });
}
