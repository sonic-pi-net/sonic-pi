// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The plugin page's running preview is its opening picture. The one preview, live, stands
// beside the words as a wall going away from the eye, and swings flat into its own place as the page is scrolled to it.
// Nothing is copied and nothing is filmed: it is the frame itself under a matrix3d, so it has the page's colours, and a
// press on it turns its sound on, wherever it stands. On it: its own light spread a little (a backdrop blur, .lw-bloom),
// its reflection in the ground (-webkit-box-reflect, where there is one), and the lamps, drawn by a shader over it, since
// no browser hands a page's pixels to WebGL. The shader draws only when the wall moves.
// A mouse's wheel scrolls in jumps, a third of the way home at a notch, and the preview jumped with it, on the screen as
// well as in its turning: after a notch it glides, on the screen, to where the scroll has it. A trackpad's scroll and a finger's are smooth, and it goes with them as they are.
// The Buy button goes down with it: the wall came across the button and covered it. It keeps over the wall and on show,
// and comes to rest in the row under the preview, beside the sound button.
import { glide, jumped, notched } from "./glide.js";
import { SCREEN, tower } from "./live-tower.js";

const still = () => document.body.classList.contains("reduce-motion") || matchMedia("(prefers-reduced-motion: reduce)").matches;

const VS = `#version 300 es
void main(){ vec2 p = vec2((gl_VertexID << 1) & 2, gl_VertexID & 2); gl_Position = vec4(p * 2.0 - 1.0, 0.0, 1.0); }`;
const FS = `#version 300 es
precision highp float;
uniform mat3 uBack; uniform vec2 uLamps, uSize; uniform float uDpr, uInk;
out vec4 o;
void main(){
  vec3 q = uBack * vec3(gl_FragCoord.x / uDpr, (uSize.y - gl_FragCoord.y) / uDpr, 1.0);
  vec2 uv = q.xy / q.z, at = uv * uLamps, w = fwidth(at);
  if (q.z <= 0.0 || any(lessThan(uv, vec2(0.0))) || any(greaterThan(uv, vec2(1.0)))) { o = vec4(0.0); return; }
  float px = max(w.x, w.y), r = length(fract(at) - 0.5);
  float gap = smoothstep(0.40 - px * 0.7, 0.40 + px * 0.7, r);
  gap = mix(gap, 0.5, smoothstep(0.35, 0.7, px));          // too small to draw apart: their average, so no moire
  o = vec4(0.0, 0.0, 0.0, gap * uInk);
}`;

// the matrix taking the unit square to four corners (tl, tr, br, bl), by rows
function square([a, b, c, d]) {
  const dx1 = b[0] - c[0], dx2 = d[0] - c[0], dx3 = a[0] - b[0] + c[0] - d[0], dy1 = b[1] - c[1], dy2 = d[1] - c[1], dy3 = a[1] - b[1] + c[1] - d[1];
  const n = dx1 * dy2 - dx2 * dy1, g = (dx3 * dy2 - dx2 * dy3) / n, h = (dx1 * dy3 - dx3 * dy1) / n;
  return [b[0] - a[0] + g * b[0], d[0] - a[0] + h * d[0], a[0], b[1] - a[1] + g * b[1], d[1] - a[1] + h * d[1], a[1], g, h, 1];
}
function inverse([a, b, c, d, e, f, g, h, i]) {
  const A = e * i - f * h, B = f * g - d * i, C = d * h - e * g, n = a * A + b * B + c * C;
  return [A, c * h - b * i, b * f - c * e, B, a * i - c * g, c * d - a * f, C, b * g - a * h, a * e - b * d].map((v) => v / n);
}

function lamps(canvas) {
  const gl = canvas.getContext("webgl2", { premultipliedAlpha: true, antialias: false });
  if (!gl) return null;
  const p = gl.createProgram();
  for (const [t, src] of [[gl.VERTEX_SHADER, VS], [gl.FRAGMENT_SHADER, FS]]) { const s = gl.createShader(t); gl.shaderSource(s, src); gl.compileShader(s); if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s)); gl.attachShader(p, s); }
  gl.linkProgram(p);
  gl.useProgram(p);
  const u = (n) => gl.getUniformLocation(p, n), at = { back: u("uBack"), lamps: u("uLamps"), size: u("uSize"), dpr: u("uDpr"), ink: u("uInk") };
  return {
    draw(back, count, dpr, ink) {
      gl.viewport(0, 0, canvas.width, canvas.height);
      gl.uniformMatrix3fv(at.back, true, back);
      gl.uniform2f(at.lamps, ...count);
      gl.uniform2f(at.size, canvas.width, canvas.height);
      gl.uniform1f(at.dpr, dpr);
      gl.uniform1f(at.ink, ink);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
    },
  };
}

// how far right the words themselves go: their box is wider than any line of them
function inked(words) {
  const walk = document.createTreeWalker(words, NodeFilter.SHOW_TEXT), range = document.createRange();
  let far = 0;
  while (walk.nextNode()) { range.selectNodeContents(walk.currentNode); for (const b of range.getClientRects()) if (b.width > 1) far = Math.max(far, b.right); }
  for (const el of words.querySelectorAll(".button, .plugin-formats *")) far = Math.max(far, el.getBoundingClientRect().right);
  return far;
}

/** @param hero  the page's first part, with the words and the preview in it. It may not be on show yet. */
export function mountLiveWall(hero) {
  const wall = hero.querySelector("#plugin .showcase"), sound = hero.querySelector("#plugin .showcase-sound"), words = hero.querySelector("#plugin header");
  const opening = hero.querySelector("#plugin"), slim = matchMedia("(max-width: 900px)");
  // what scrolls: the page's column with its list beside it, in a wide window, and the whole page with the list folded
  // (site.css .list-folded). It changes with the window, so it is asked for at every measure
  const column = hero.closest(".ic-main"), whole = hero.closest("#info-body") ?? document.scrollingElement;
  let page = whole;
  const canvas = document.createElement("canvas"), bloom = document.createElement("div");
  canvas.className = "lw-lamps";
  bloom.className = "lw-bloom";
  canvas.setAttribute("aria-hidden", "true");
  const street = document.createElement("div"), paint = tower(street);
  street.className = "lw-street";
  street.setAttribute("aria-hidden", "true");
  hero.prepend(street);
  hero.append(canvas);
  wall.append(bloom);
  // the Buy button, and the room kept for it in the row
  const buy = words.querySelector(".plugin-buy"), ride = buy?.closest(".hero-launch"), slot = document.createElement("span");
  slot.className = "lw-buy-slot";
  if (ride) sound?.before(slot);
  let trip = null;   // from where it stands in the words to its slot, from the hero's corner; null while it stays in the words
  let rest = null, away = null, queued = 0, lit, flat = null;   // lit: the lamps, made the first time they show: a phone has none
  // where it stands at first, and where it comes to rest, both from the hero's corner
  const measure = () => {
    if (!hero.clientWidth) return;   // another page is on show: measured when this one is
    page = column && /auto|scroll/.test(getComputedStyle(column).overflowY) ? column : whole;
    wall.style.transform = "none";
    if (ride) ride.style.transform = "none";
    slot.hidden = true;
    trip = null;
    flat = still();
    opening.classList.toggle("lw-flat", flat);   // with Reduce animations the preview is in its own place from the start (site.css)
    if (flat) return rested();
    const h = hero.getBoundingClientRect(), b = wall.getBoundingClientRect(), t = words.getBoundingClientRect(), w = h.width;
    const x = b.left - h.left, y = b.top - h.top, foot = t.bottom - h.top;
    // home when its own place is near the top of the window, or sooner, in a tall window, when the whole of that place is
    // on show: it stood there empty. Never in less than 320px of scrolling, so it is seen to go
    const top = page.scrollTop + b.top - page.getBoundingClientRect().top, seen = top + b.height + 40 - page.clientHeight;
    rest = { x, y, w: b.width, h: b.height, from: Math.min(top - page.clientHeight * 0.14, slim.matches ? Infinity : Math.max(320, seen)) };
    if (ride && slot.isConnected && !slim.matches) {   // a phone's row has no room for it
      const at = buy.getBoundingClientRect(), box = ride.getBoundingClientRect(), k = sound.offsetHeight / at.height;
      slot.hidden = false;
      slot.style.width = `${at.width * k}px`;
      slot.style.height = `${sound.offsetHeight}px`;
      const to = slot.getBoundingClientRect();
      ride.style.transformOrigin = `${at.left - box.left}px ${at.top - box.top}px`;
      trip = { x: at.left - h.left, y: at.top - h.top, dx: to.left - at.left, dy: to.top - at.top, k, h: to.height, top: h.top - page.getBoundingClientRect().top + page.scrollTop };
    }
    const left = Math.max(inked(words) - h.left + 24, w * 0.4);
    const right = w - Math.max(20, w * 0.022);   // the whole of it on show, with room round it
    const dpr = Math.min(devicePixelRatio || 1, 2), tall = Math.round(foot * 1.5);
    if (slim.matches) {   // a tower, over the words, seen from the road
      const H = (w * 48) / 35, up = w * 0.112;   // the picture is the page's width, the top of its sky cut off, so the words are not far down
      away = SCREEN.map(([a, b]) => [a * w, b * H - up]);
      street.style.top = `${-up}px`;
    } else {
      // a real screen, its own shape (the preview's), turned a little from the eye about its middle: as wide as there is room for
      const turn = 0.40, off = 2.1, tall = b.height / b.width, near = off / (off - Math.sin(turn) / 2), far = off / (off + Math.sin(turn) / 2);
      const wide = (Math.cos(turn) / 2) * (near + far), size = Math.min((right - left) / wide, (foot * 0.96) / (tall * near)), mid = foot * 0.525;
      const from = left + (right - left - size * wide) / 2, to = from + size * wide, y = (edge, side) => mid + size * tall * edge * side;
      away = [[from, y(-0.52, far)], [to, y(-0.52, near)], [to, y(0.48, near)], [from, y(0.48, far)]];
    }
    canvas.style.height = `${Math.round(tall)}px`;
    canvas.width = slim.matches ? 0 : Math.round(w * dpr);
    canvas.height = slim.matches ? 0 : Math.round(tall * dpr);
    canvas.dpr = dpr;
    place();
  };
  function rested() {
    rest = null;
    wall.style.transform = "none";
    if (sound) sound.style.transform = "none";
    wall.classList.remove("lw-away", "lw-lit");
    street.hidden = canvas.hidden = true;
  }
  // the scroll it is shown at, on its way home, and how fast that changes; when a wheel last turned, and turned by a
  // notch; the frame before, the scroll it had and how far that had come
  let shown = { at: 0, speed: 0 }, turned = -Infinity, notch = -Infinity, before = 0, topWas = 0, stepWas = 0;
  const wheel = (e) => { turned = performance.now(); if (notched(e)) notch = turned; };
  function place() {
    queued = 0;
    if (!rest || !hero.clientWidth) return;
    const home = Math.max(1, rest.from), to = Math.min(home, Math.max(0, page.scrollTop)), now = performance.now();
    const step = page.scrollTop - topWas;
    if (now - turned < 500 && jumped(step, now - before > 100 ? 0 : stepWas)) notch = now;
    const gliding = shown.speed !== 0 || (shown.at !== to && now - notch < 500);
    // the first frame of a glide has none before it to be timed from; and one long late is no reason to jump
    if (gliding) shown = glide(shown, to, shown.speed === 0 ? 1 / 60 : Math.min(0.05, (now - before) / 1000));
    if (!gliding || (Math.abs(shown.at - to) < 0.25 && Math.abs(shown.speed) < 4)) shown = { at: to, speed: 0 };
    else soon();
    before = now; topWas = page.scrollTop; stepWas = step;
    // what the page has gone and the preview has yet to: held back by it, it does not go up the screen with the page's jump
    const late = to - shown.at;
    const p = Math.min(1, Math.max(0, shown.at / home)), e = p * p * (3 - 2 * p);   // every corner alike, so it turns as one flat thing and never skews
    const { x, y, w, h } = rest, own = [[x, y], [x + w, y], [x + w, y + h], [x, y + h]];
    const at = away.map((c, i) => [c[0] + (own[i][0] - c[0]) * e, c[1] + (own[i][1] - c[1]) * e + late]);
    const m = square(at.map(([a, b]) => [a - x, b - y])), n = (v) => +v.toFixed(8);
    wall.style.transform = e >= 1 && !late ? "none" : `matrix3d(${[m[0] / w, m[3] / w, 0, m[6] / w, m[1] / h, m[4] / h, 0, m[7] / h, 0, 0, 1, 0, m[2], m[5], 0, 1].map(n)})`;
    // its sound button keeps under its bottom right corner, and so comes to rest in the row under it. Beside the foot of
    // the building, at the page's edge, where the words are close under it
    if (sound) sound.style.transform = e >= 1 && !late ? "none" : `translate(${slim.matches ? 0 : n(at[2][0] - x - w)}px, ${n(at[2][1] - y - h - (slim.matches ? (1 - e) * 64 : 0))}px)`;
    if (trip) {
      const foot = page.scrollTop - late + page.clientHeight - trip.top - trip.h - 20;   // no lower than the window shows, until its slot comes up to it
      const down = Math.min(trip.dy * e, Math.max(0, foot - trip.y));
      ride.style.transform = down || e || late ? `translate(${n(trip.dx * e)}px, ${n(down + late)}px) scale(${n(1 + (trip.k - 1) * e)})` : "none";
    }
    wall.style.setProperty("--away", String(+(1 - e).toFixed(3)));
    wall.classList.toggle("lw-away", e < 1);
    const dark = document.documentElement.dataset.ground !== "light", ink = slim.matches ? 0 : (dark ? 0.24 : 0.05) * Math.max(0, 1 - e * 1.6);
    street.hidden = !slim.matches;
    hero.style.setProperty("--cover", slim.matches ? String(+Math.min(1, p * 8).toFixed(3)) : "0");
    wall.classList.toggle("lw-lit", slim.matches && e < 1);
    if (!street.hidden) paint(() => !street.hidden);
    canvas.hidden = !(ink > 0);
    if (ink > 0) (lit ??= lamps(canvas) ?? { draw() {} }).draw(inverse(square(at)), [320, 200], canvas.dpr, ink);
  }
  const soon = () => { queued ||= requestAnimationFrame(place); };
  measure();
  for (const el of new Set([column, whole])) el?.addEventListener("scroll", soon, { passive: true });
  whole?.addEventListener("wheel", wheel, { passive: true });   // the column is in it
  const sizes = new ResizeObserver(measure);
  sizes.observe(hero);
  for (const el of new Set([column, whole])) if (el) sizes.observe(el);   // the height on show says when it is home
  new MutationObserver(soon).observe(document.documentElement, { attributes: true, attributeFilter: ["data-ground", "style"] });
  new MutationObserver(() => { if (flat !== null && flat !== still()) measure(); }).observe(document.body, { attributes: true, attributeFilter: ["class"] });
}
