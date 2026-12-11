// SPDX-License-Identifier: AGPL-3.0-or-later
// An icon (Sonic Pi's, SuperSonic's: a white glyph on a tile) in two of the theme's colours, its tile's and its
// glyph's: About's, and those in a page's list (info.js).
//
// The copies are painted once the icon has loaded. After a change of theme a copy is painted again only while it
// shows, on the next frame, and a copy out of sight when it next shows: a hue dragged in the palette changes the
// theme on every step, and each painting writes a PNG.

/**
 * @param src     the icon's file
 * @param copies  [[img, tile, ink], …]: the <img>s that show it, each with the CSS variables of its two colours
 * @param onTheme (fn) => fn called when the app's theme changes
 */
export function themedIcon(src, copies, onTheme) {
  const original = new Image();
  original.src = src;
  let pixels = null, due = 0;   // the icon's own pixels, read once; the frame a repaint waits for
  const stale = new Set(), showing = new Set();
  const paint = () => {
    due = 0;
    for (const [img, tile, ink] of copies) if (pixels && stale.has(img) && showing.has(img)) { stale.delete(img); recolour(pixels, img, tile, ink); }
  };
  const soon = () => { due ||= requestAnimationFrame(paint); };
  const watch = new IntersectionObserver((seen) => { for (const e of seen) { if (e.isIntersecting) showing.add(e.target); else showing.delete(e.target); } soon(); });
  for (const [img] of copies) watch.observe(img);
  original.decode().then(() => { pixels = pixelsOf(original); for (const [img, tile, ink] of copies) recolour(pixels, img, tile, ink); }, () => {});
  onTheme?.(() => { for (const [img] of copies) stale.add(img); soon(); });
}

// each of the icon's own pixels read as a mix of tile and glyph by its whiteness, to be repainted in the two colours
function pixelsOf(src) {
  const c = document.createElement("canvas"); c.width = src.naturalWidth; c.height = src.naturalHeight;
  const ctx = c.getContext("2d"); ctx.drawImage(src, 0, 0);
  const img = ctx.getImageData(0, 0, c.width, c.height), d = img.data, white = new Float32Array(d.length / 4);
  for (let i = 0; i < d.length; i += 4) white[i / 4] = Math.max(0, Math.min(d[i], d[i + 1], d[i + 2]) - 60) / (255 - 60);   // the least channel is the whiteness: the pink tile has little green (the little it has is tile), the white glyph all
  return { canvas: c, ctx, img, white };
}
function recolour({ canvas, ctx, img, white }, into, tileVar, inkVar) {
  const rgb = (v) => { const m = v.match(/\d+/g); return m ? m.slice(0, 3).map(Number) : [0, 0, 0]; };
  const probe = document.createElement("span"); document.body.appendChild(probe);
  probe.style.color = `var(${tileVar})`; const tile = rgb(getComputedStyle(probe).color);
  probe.style.color = `var(${inkVar})`; const ink = rgb(getComputedStyle(probe).color); probe.remove();
  const d = img.data;   // its alpha stays the icon's own
  for (let i = 0; i < d.length; i += 4) { const w = white[i / 4]; for (let k = 0; k < 3; k++) d[i + k] = tile[k] * (1 - w) + ink[k] * w; }
  ctx.putImageData(img, 0, 0);
  into.src = canvas.toDataURL();
}
