// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// On a phone, the street behind the plugin page's preview (live-wall.js), which is the screen on its tower. The street was
// rendered once for each of its five lights, with no colour in any; here each takes a colour from the theme, and they are
// added together, once for each change of colours. In a light theme it is the same street turned inside out: its black is
// the page's paper and its lights keep their hues, deeper in the sky, so the towers are the pale part.
const LIGHTS = ["tower-cold", "tower-warm", "tower-footl", "tower-footr", "tower-screen"];
/** Where the street's camera has the screen: top left, top right, bottom right, bottom left, as shares of the picture (35 by 48). */
export const SCREEN = [[0.30759, 0.18807], [0.66965, 0.18133], [0.77799, 0.69142], [0.18732, 0.69159]];
const TOWERS = "tower-solid";   // where the towers are, and the ground

const probe = document.createElement("canvas").getContext("2d", { willReadFrequently: true });
const linear = (css, k) => { probe.clearRect(0, 0, 1, 1); probe.fillStyle = css.getPropertyValue(k).trim(); probe.fillRect(0, 0, 1, 1); return [...probe.getImageData(0, 0, 1, 1).data].slice(0, 3).map((v) => (v / 255) ** 2.2); };
const pixels = async (name, size) => {
  const pic = Object.assign(new Image(), { src: `site/media/plugin/${name}.webp` });
  await pic.decode();
  const c = Object.assign(document.createElement("canvas"), { width: size?.w ?? pic.naturalWidth, height: size?.h ?? pic.naturalHeight }), g = c.getContext("2d", { willReadFrequently: true });
  g.drawImage(pic, 0, 0, c.width, c.height);
  const d = g.getImageData(0, 0, c.width, c.height).data, one = new Uint8Array(d.length / 4);
  for (let i = 0; i < one.length; i++) one[i] = d[i * 4];
  return { w: c.width, h: c.height, one };
};

const load = async ([first, ...others]) => { const one = await pixels(first); return [one, ...await Promise.all(others.map((n) => pixels(n, one)))]; };   // all the size of the first
const lin = Float32Array.from({ length: 256 }, (_, v) => (v / 255) ** 2.2);

// its camera, and the towers it sees, far to near, in metres (x across, y away, z up): each its walls that face the eye
const EYE = [2.5875, -47.225, 0.7117], TO = [1.3875, 0, 20.675], LENS = 17 / 36;   // its focal length as a share of the picture's height
const wall = (x0, y0, x1, y1, tall) => [[x0, y0, 0], [x1, y1, 0], [x1, y1, tall], [x0, y0, tall]];
const BUILT = [[wall(-21.6, -0.5, 21.6, -0.5, 74.71)], [wall(-30, -21, -30, 9, 58), wall(-64, -21, -30, -21, 58)], [wall(31, -27, 31, 7, 74), wall(31, -27, 65, -27, 74)], [wall(-32, -64, -32, -28, 84)], [wall(34, -77, 34, -35, 62)]];
const less = (a, b) => a.map((v, i) => v - b[i]), dot = (a, b) => a.reduce((t, v, i) => t + v * b[i], 0), unit = (v) => v.map((q) => q / Math.hypot(...v));
const ahead = unit(less(TO, EYE)), right = unit([ahead[1], -ahead[0], 0]), up = [right[1] * ahead[2], -right[0] * ahead[2], right[0] * ahead[1] - right[1] * ahead[0]];

const onPage = (ps, w, h) => {   // cut where it passes the eye
  const q = ps.map((p) => { const v = less(p, EYE); return [dot(v, right), dot(v, up), dot(v, ahead)]; }), out = [];
  q.forEach((a, i) => {
    const b = q[(i + 1) % q.length];
    if (a[2] >= 1) out.push(a);
    if (a[2] >= 1 !== b[2] >= 1) { const k = (1 - a[2]) / (b[2] - a[2]); out.push(a.map((v, j) => v + (b[j] - v) * k)); }
  });
  return out.map(([x, y, z]) => [w / 2 + (x / z) * LENS * h, h / 2 - (y / z) * LENS * h]);
};
const path = (g, ps) => { ps.forEach((p, i) => (i ? g.lineTo(...p) : g.moveTo(...p))); g.closePath(); };
// the whole front of the screen's own tower, as much a tower as the others
function front({ w, h, one }) {
  const g = Object.assign(document.createElement("canvas"), { width: w, height: h }).getContext("2d", { willReadFrequently: true });
  path(g, onPage(BUILT[0][0], w, h));
  g.fill();
  const d = g.getImageData(0, 0, w, h).data;
  for (let i = 0; i < one.length; i++) one[i] = Math.max(one[i], d[i * 4 + 3]);
}

// a light grey on the towers either side, whose light is out of the picture, behind the screen's: the wall along the street
// catches it and the one across it is turned away, and each is darker the further it goes from it
function shade(g, w, h, colour) {
  const shapes = BUILT.map((walls) => walls.map((ps) => onPage(ps, w, h)));
  g.save();
  g.globalCompositeOperation = "multiply";
  shapes.forEach((walls, i) => {
    if (!i) return;   // the screen's own stays the palest
    g.save();
    for (const nearer of [...shapes.slice(i + 1).flat(), shapes[0][0]]) { g.beginPath(); g.rect(-9, -9, w + 18, h + 18); path(g, nearer); g.clip("evenodd"); }
    walls.forEach((ps, across) => {
      const xs = ps.map(([x]) => Math.min(w, Math.max(0, x))), near = Math.min(...xs), far = Math.max(...xs), [from, to] = near + far < w ? [far, near] : [near, far];
      const fall = g.createLinearGradient(from, h * 0.7, to === from ? to + 1 : to, h * 0.35);
      (across ? [0.13, 0.24] : [0.03, 0.12]).forEach((much, k) => fall.addColorStop(k, `color-mix(in srgb, ${colour} ${much * 100}%, transparent)`));
      g.fillStyle = fall;
      g.beginPath();
      path(g, ps);
      g.fill();
    });
    g.restore();
  });
  g.restore();
}

// a thin line on every edge of the towers, but not where a nearer one hides it
function edges(g, w, h, colour) {
  const shapes = BUILT.map((walls) => walls.map((ps) => onPage(ps, w, h)));
  g.strokeStyle = colour;
  g.lineWidth = w / 620;
  g.lineJoin = "round";
  shapes.forEach((walls, i) => {
    g.save();
    for (const nearer of shapes.slice(i + 1).flat()) { g.beginPath(); g.rect(-9, -9, w + 18, h + 18); path(g, nearer); g.clip("evenodd"); }
    g.beginPath();
    walls.forEach((ps) => path(g, ps));
    g.stroke();
    g.restore();
  });
}

/** Paints the street into `place`, as a picture behind it and not a canvas: pinched, an iPhone's Safari keeps a canvas again
 *  at every size on the way, and what is over it too, which was 750 MB of the 2 GB it allows a page. */
export function tower(place) {
  let maps = null, shown = "", painted = "";
  return async function paint(wanted) {
    const css = getComputedStyle(document.documentElement), a = linear(css, "--HighlightedBackground"), n = linear(css, "--NumberForeground"), ground = linear(css, "--PaneBackground"), bright = document.documentElement.dataset.ground === "light";
    const key = JSON.stringify([a, n, ground, bright]);
    if (key === painted) return;
    painted = key;
    const all = await (maps ??= load([...LIGHTS, TOWERS]).then((all) => { front(all[5]); return all; }));
    if (key !== painted || !wanted()) { if (!wanted()) painted = ""; return; }   // the colours have changed again since
    const canvas = document.createElement("canvas");
    canvas.width = all[0].w;
    canvas.height = all[0].h;
    // between the theme's two colours, and as deep as a lamp's
    const tint = (k, much) => { const c = n.map((v, i) => v + (a[i] - v) * k), low = Math.min(...c) * 0.8, top = Math.max(...c) - low || 1; return c.map((v) => ((v - low) / top) * much); };
    const tints = [tint(0, 0.42), tint(0.62, 0.32), tint(0.28, 0.045), tint(1, 0.04), tint(0.9, 0.3)], { w, h } = all[0];
    const g = canvas.getContext("2d", { willReadFrequently: true }), out = g.createImageData(w, h), d = out.data;
    for (let i = 0, y = 0; y < h; y++) {
      const down = 1 - Math.min(1, Math.max(0, (y / h - 0.72) / 0.26));   // dark by the foot of it, under the words
      const clear = 1 - Math.min(1, Math.max(0, (y / h - 0.70) / 0.08));   // and in a light theme nothing of it behind them
      for (let x = 0; x < w; x++, i++) {
        let r = 0, v = 0, b = 0;
        for (let k = 0; k < 5; k++) { const l = lin[all[k].one[i]], t = tints[k]; r += l * t[0]; v += l * t[1]; b += l * t[2]; }
        if (bright) {
          const most = Math.max(r, v, b, 1e-6), deep = 1.3 + 5.7 * (1 - all[5].one[i] / 255), k = ((1 - Math.exp(-deep * most)) / most) * down * clear, R = Math.min(1, r * k) ** 0.4545, V = Math.min(1, v * k) ** 0.4545, B = Math.min(1, b * k) ** 0.4545;
          const turn = 1 - Math.max(R, V, B) - Math.min(R, V, B), grey = turn + 0.3 * R + 0.59 * V + 0.11 * B, jig = Math.random() - 0.5;
          [R, V, B].forEach((q, j) => { d[i * 4 + j] = 255 * (grey + (turn + q - grey) * 0.5) * ground[j] ** 0.4545 + jig; });
          d[i * 4 + 3] = 255;
          continue;
        }
        const top = Math.max(r, v, b, 1e-6), s = ((1 - Math.exp(-1.5 * top)) / top) * down, jig = Math.random() - 0.5;
        d[i * 4] = 255 * Math.min(1, ground[0] + r * s) ** 0.4545 + jig;
        d[i * 4 + 1] = 255 * Math.min(1, ground[1] + v * s) ** 0.4545 + jig;
        d[i * 4 + 2] = 255 * Math.min(1, ground[2] + b * s) ** 0.4545 + jig;
        d[i * 4 + 3] = 255;
      }
    }
    g.putImageData(out, 0, 0);
    if (bright) shade(g, w, h, css.getPropertyValue("--Foreground").trim());
    if (bright) edges(g, w, h, `color-mix(in srgb, ${css.getPropertyValue("--Foreground").trim()} 55%, transparent)`);
    g.fillStyle = css.getPropertyValue("--PaneBackground").trim();
    if (!bright) { g.globalAlpha = 0.6; g.beginPath(); path(g, onPage(BUILT[0][0], w, h)); g.fill(); }   // the building the screen is on, down to the ground: without it the screen hangs in the air
    // little of the fog on the screen itself, so its code keeps its colours
    g.beginPath();
    SCREEN.forEach(([x, y], i) => g[i ? "lineTo" : "moveTo"](x * w, y * h));
    g.closePath();
    g.globalAlpha = bright ? 0.5 : 0.35;
    g.fill();
    g.globalAlpha = 1;
    const picture = await new Promise((done) => canvas.toBlob(done, "image/png"));
    canvas.width = canvas.height = 0;
    if (key !== painted || !picture) return;
    const was = shown;
    shown = URL.createObjectURL(picture);
    await Object.assign(new Image(), { src: shown }).decode().catch(() => {});   // ready before it is shown, so nothing blinks
    place.style.backgroundImage = `url("${shown}")`;
    if (was) URL.revokeObjectURL(was);
  };
}
