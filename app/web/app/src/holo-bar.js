// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The hologram on the Plugin's card (home.html .wc-foil, site.css): the top of holo.spot's own card, drawn live by its own
// engine (holospot, github.com/dmitrykurash/holospot, MIT), with the settings its site opens with. The card, the lamps
// (fixed in the room: lights "world") and the place it is seen from are the site's. The foil is under all of the Plugin's
// card, square on, as the eye sees each point of it, and is seen as the card's bar and its border. The bar's buttons are
// embossed: raised in the engine's height map, beside the scratches it has there, so the lamps light their edges as they
// light the rest; their faces are printed black, so they can be read on any of it.
// The foil tips under the mouse as it crosses the card, pressed back where the mouse is; held and dragged, it turns with
// the hand, and eases back when let go. The card itself stays where it is. The page's scrolling turns it too, with or
// without a mouse. It moves only as it is moved. Without the engine's files or WebGL 2 the bar and the
// border stay as site.css has them.
// Sonic Pi's mark over the plugin page's offer (plugin.html .plugin-logo, landing.css) has the same foil under it, a
// square of the card's middle seen through the glyphs its tile cuts out while it is held and turned, and tips and turns
// the same way under the mouse and the hand, the mark itself turning with it (mountHoloLogo).
const DEG = Math.PI / 180;
const CARD = { w: 63, h: 88, thick: 0.33 };                   // mm: holo.spot's card
const EYE = [0.07987526, 0.08003662, 0.30295794];             // metres: where holo.spot sees it from, its middle at 0 (its shotCamera)
// what is shown of the card: its middle, `y` mm above the card's; `px(W)`, the px to each mm of it, `W` px wide; and the
// height map's size, as wide as the card and repeated down it
const BAR_MM = 52;                                            // mm of the card across the bar at most: the rest is past its ends, for when it is turned
const BAR = { y: 28.5, px: (W) => Math.max(9.28, W / BAR_MM), map: { w: 2048, h: 256 } };
const LOGO_MM = 44;                                           // mm of the card across the mark
const LOGO = { y: 0, px: (W) => W / LOGO_MM, map: { w: 1024, h: 1024 } };
const HELD = { x: 0, y: -2.5 };                // degrees added to the card's own pose, lying flat: steel, with a little colour
const TIP = { x: 5, y: 9 };                    // degrees it tips at most: its top and bottom, its sides
const ROLLED = { x: 6, y: 17 };                // degrees it tips as the page scrolls it: from the screen's middle to near its edges
const TURN = { x: 18, y: 34 }, HAND = 0.22;    // degrees it can be turned by hand, and for each px the hand moves
// as far as the foil goes with it, which the mark can pass: turned further left, the card is seen edge on
const FOIL = { x: [-16, 14], y: [-18, 30] };
const EASE = 9, EASE_BACK = 5;                 // per second: how quickly it follows, and how quickly it lies down again
const DRAGGED = 6;                             // px: a press that has moved this far is a drag and not a click

// The height map: one strip as wide as the card, repeated down it (the engine's tiling 1), light where the foil is high.
const SCRATCHES_TOP = 160;                                     // the row of holo.spot's picture that ours starts at: it has only those the bar shows
const RAISED = 0.105, BEVEL = 0.9;                            // mm the words stand up; px of the bar their edges slope over
const BUTTON_CUT = 0.35;                                       // of a button's size: its cut corners (site.css .wc-bar i)
const BUMP_H0 = 0.0028;                                       // the engine's: a map's height at strength 1, of its width

/** The bar's buttons (each its middle `x` and its `size`), `W` px wide in all, as a print: draw(g, px, mid, out) draws them on
 *  `g`, `px` of it to one of the bar's, the bar's middle at `mid`, each grown by `out` all round. */
function bar({ W, buttons }) {
  return {
    W,
    draw(g, px, mid, out) {
      for (const b of buttons) {   // squares with two corners cut, as the cards' are
        const s = (b.size + 2 * out) * px, c = (b.size * BUTTON_CUT + out * (2 - Math.SQRT2)) * px, l = mid.x + (b.x - W / 2) * px - s / 2, t = mid.y - s / 2;
        g.beginPath();
        for (const [x, y] of [[0, 0], [s - c, 0], [s, c], [s, s], [c, s], [0, s - c]]) g.lineTo(l + x, t + y);
        g.fill();
      }
    },
  };
}

/** The mark's π, waves and name, from its picture (`svg`, logo.mjs punched: the glyphs it cuts out), `W` px wide. */
function mark(svg) {
  const box = svg.viewBox.baseVal;
  const glyphs = [...svg.querySelectorAll("mask use")].flatMap((u) => {
    const path = svg.querySelector(`${u.getAttribute("href") ?? u.getAttribute("xlink:href")} path`);   // none for the name's space
    return path ? [{ path: new Path2D(path.getAttribute("d")), x: Number(u.getAttribute("x")), y: Number(u.getAttribute("y")) }] : [];
  });
  return () => {
    const W = svg.clientWidth, k = W / box.width;
    return {
      W,
      draw(g, px, mid, out) {
        g.save();
        g.translate(mid.x - (box.width / 2) * k * px, mid.y - (box.height / 2) * k * px);
        g.scale(k * px, k * px);
        Object.assign(g, { lineJoin: "round", lineWidth: (2 * out) / k });
        for (const s of glyphs) {
          g.save();
          g.translate(s.x, s.y);
          if (out) g.stroke(s.path);
          g.fill(s.path);
          g.restore();
        }
        g.restore();
      },
    };
  };
}

/** The map: holo.spot's scratches at holo.spot's size and depth, and `print` raised where `look` shows the card. */
function heightMap(scratches, preset, print, look) {
  const MAP = look.map, MAP_MM = MAP.w / CARD.w;   // px, and the px to each mm
  const canvas = () => Object.assign(document.createElement("canvas"), { width: MAP.w, height: MAP.h });
  const tiling = preset["bump.tiling"], cut = preset["bump.strength"] * BUMP_H0 * (CARD.w / tiling);   // mm their deepest goes
  const high = cut + RAISED, c = canvas(), g = c.getContext("2d");
  const tw = MAP.w / tiling, size = Math.round(tw) / scratches.width, rows = scratches.height * size;
  for (let i = 0; i * tw < MAP.w; i++) {
    const x = Math.round(i * tw), wide = Math.round((i + 1) * tw) - x;   // whole px: a part of one shows as a line
    // at their own height in holo.spot's picture, and again above and below it, down a map taller than they are
    for (let y = ((SCRATCHES_TOP * size) % rows) - rows; y < MAP.h; y += rows) g.drawImage(scratches, x, y, wide, rows);
  }
  g.globalCompositeOperation = "difference";   // in theirs dark is high
  g.fillStyle = "#fff";
  g.fillRect(0, 0, MAP.w, MAP.h);
  g.globalCompositeOperation = "source-over";
  g.globalAlpha = 1 - cut / high;
  g.fillStyle = "#000";
  g.fillRect(0, 0, MAP.w, MAP.h);
  const px = MAP_MM / look.px(print.W), tall = MAP.h / MAP_MM;   // the map's px to one of the page's; its height, mm
  const mid = { x: MAP.w / 2, y: MAP.h - (((look.y + CARD.h / 2) / tall) % 1) * MAP.h };   // the middle of what is shown: the map starts at the card's bottom left
  const up = canvas(), l = up.getContext("2d");
  const STEPS = 10;
  for (let i = 0; i <= STEPS; i++) {   // from their foot up, each step narrower and higher
    const v = Math.round(255 * (RAISED / high) * (0.5 - 0.5 * Math.cos((Math.PI * (i + 1)) / (STEPS + 1))));
    l.fillStyle = l.strokeStyle = `rgb(${v} ${v} ${v})`;
    for (const dy of [-MAP.h, 0, MAP.h]) print.draw(l, px, { x: mid.x, y: mid.y + dy }, BEVEL * (1 - i / STEPS));
  }
  g.globalAlpha = 1;
  g.globalCompositeOperation = "lighter";
  g.drawImage(up, 0, 0);
  return { "bump.map": c.toDataURL("image/png"), "bump.tiling": 1, "bump.strength": high / (BUMP_H0 * CARD.w), "bump.invert": false };
}

/** Calls `go` once `el` is a screen away or nearer. */
function whenNear(el, go) {
  let scroller = el.parentElement;
  while (scroller && !/auto|scroll/.test(getComputedStyle(scroller).overflowY)) scroller = scroller.parentElement;
  const near = new IntersectionObserver((all) => {
    if (!all.some((e) => e.isIntersecting)) return;
    near.disconnect();
    go().catch((e) => console.warn("hologram: not drawn", e));
  }, { root: scroller, rootMargin: "100% 0px" });
  near.observe(el);
}

/** Draws the foil on `canvas`, in `card` (.way-card), got ready once it is a screen away or nearer. */
export function mountHoloBar(card, canvas) {
  const strip = canvas.parentElement, squares = [...strip.querySelectorAll("i")];
  const print = () => bar({ W: strip.clientWidth, buttons: squares.map((s) => ({ x: s.offsetLeft + s.offsetWidth / 2, size: s.offsetWidth })) });
  whenNear(strip, () => start(card, canvas, { ...BAR, print, strip }));
}

/** Draws the foil on `canvas`, under Sonic Pi's mark (`logo`, .plugin-logo), seen through the glyphs its tile has cut out
 *  while it is held (landing.css), the glyphs raised in it; got ready once it is a screen away or nearer. */
export function mountHoloLogo(logo, canvas) {
  whenNear(logo, () => start(logo, canvas, { ...LOGO, print: mark(logo.querySelector("svg")) }));
}

/** The foil on `canvas`, as `look` shows the card, its print raised, tipped as the mouse crosses `card` and turned as it is
 *  dragged. With look.strip, the bar the print is on, at the top of the canvas, the print is printed too, and `card` stays
 *  where it is; without, `card` turns with its foil. */
async function start(card, canvas, look) {
  const scratches = new Image();
  scratches.src = new URL("site/media/home/scratches.jpg", document.baseURI).href;
  const [kit] = await Promise.all([import("./holo-kit.js"), scratches.decode(), document.fonts.ready]), preset = kit.PRESET;
  const { print, strip } = look;
  const raised = () => heightMap(scratches, preset.values, print(), look);
  // their faces, printed where they are raised
  const faces = strip ? canvas.cloneNode() : null;
  faces && canvas.after(faces);
  const printFaces = (W, H, scale) => {
    if (!faces) return;
    faces.width = W * scale; faces.height = H * scale;
    const g = faces.getContext("2d");
    g.fillStyle = "#000";
    print().draw(g, scale, { x: faces.width / 2, y: (strip.clientHeight * scale) / 2 }, 0);
  };

  const renderer = new kit.WebGLRenderer({ canvas, antialias: true });
  const holo = new kit.Holo(renderer, { lights: "world" }), scene = new kit.Scene();
  const eye = new kit.Vector3(...EYE), camera = new kit.PerspectiveCamera(1, 1, 0.01, 10);
  const foil = holo.card({ settings: { ...preset, values: { ...preset.values, ...raised() } }, scene: true });
  let mapped = print().W;   // the width the map was made for: the bar's buttons are at its left
  scene.add(foil);
  const obj = holo.get(foil), rest = kit.shotRotation(obj.pose);
  await holo.ready();   // with its height map: obj.ready does not wait for that, and the first picture had nothing raised in it
  const front = CARD.thick / 2000;   // metres: its face, in front of its middle by half its thickness

  const still = () => document.body.classList.contains("reduce-motion") || matchMedia("(prefers-reduced-motion: reduce)").matches;
  const noMouse = matchMedia("(hover: none)");
  let frame = 0, last = 0, w = 0, h = 0, ease = EASE;
  const to = { x: 0, y: 0 }, tip = { x: 0, y: 0 };   // degrees: where it is going, and where it is
  const soft = (v, most) => most * Math.tanh(v / most);   // v, nearing `most` and never past it
  const foilAt = (v, [least, most]) => (v < 0 ? -soft(-v, -least) : soft(v, most));
  // the foil turned, and the camera square on to its face where the eye is, cropped to the bar's strip of it
  const aim = (x, y, W, H) => {
    foil.rotation.set(rest.x + (HELD.x + x) * DEG, rest.y + (HELD.y + y) * DEG, rest.z, "XYZ");
    foil.updateMatrixWorld();
    const e = eye.clone().applyMatrix4(foil.matrixWorld.clone().invert()), m = 1000 * look.px(W), full = 4000;   // px to the metre of it; px of a view to crop from
    camera.position.copy(eye);
    camera.quaternion.copy(foil.quaternion);
    camera.fov = (2 * Math.atan(full / 2 / m / (e.z - front))) / DEG;
    camera.setViewOffset(full, full, full / 2 - W / 2 - e.x * m, full / 2 - (strip ? strip.clientHeight : H) / 2 - ((look.y / 1000) - e.y) * m, W, H);
  };
  const draw = (now) => {
    frame = 0;
    const W = canvas.clientWidth, H = canvas.clientHeight;
    if (!W || !H) return;   // its page is not the one on show
    if (still()) to.x = to.y = 0;
    const k = last ? 1 - Math.exp((-ease * Math.min(now - last, 100)) / 1000) : 0;
    last = now;
    for (const a of ["x", "y"]) { tip[a] += (to[a] - tip[a]) * k; if (Math.abs(to[a] - tip[a]) < 0.01) tip[a] = to[a]; }
    if (!strip) card.style.transform = tip.x || tip.y ? `perspective(900px) rotateX(${(-tip.x).toFixed(3)}deg) rotateY(${tip.y.toFixed(3)}deg)` : "";   // CSS turns about x the other way to the engine
    if (W !== w || H !== h) {
      w = W; h = H;
      const scale = Math.min(devicePixelRatio || 1, 2);
      renderer.setPixelRatio(scale);
      renderer.setSize(W, H, false);
      printFaces(W, H, scale);
      if (W !== mapped) { mapped = W; holo.setScene(raised()); holo.ready().then(ask); }
    }
    aim(foilAt(tip.x, FOIL.x), foilAt(tip.y, FOIL.y), W, H);
    holo.render(scene, camera);
    if (tip.x !== to.x || tip.y !== to.y) ask(); else last = 0;
  };
  const ask = () => { frame ||= requestAnimationFrame(draw); };
  // where it is going: where the page's scrolling has it, and as far from there as the mouse or the hand has tipped it
  const roll = { x: 0, y: 0 }, hand = { x: 0, y: 0 };
  const go = () => { for (const a of ["x", "y"]) to[a] = roll[a] + hand[a]; ask(); };
  // `card`'s box, lying flat
  const flat = () => {
    if (strip) return card.getBoundingClientRect();
    const b = card.offsetParent.getBoundingClientRect();
    return { left: b.left + card.offsetLeft, top: b.top + card.offsetTop, width: card.offsetWidth, height: card.offsetHeight };
  };
  // the mouse's place across it: -1 to 1, all but there at its edges
  const tipTo = (x, y) => {
    const b = flat();
    hand.y = TIP.y * Math.tanh((2 * (x - b.left)) / b.width - 1);
    hand.x = TIP.x * Math.tanh((2 * (y - b.top)) / b.height - 1);
    go();
  };
  const lie = () => { hand.x = hand.y = 0; ease = EASE_BACK; go(); };   // back to where the scrolling has it
  let held = null, dragged = false;   // where it was pressed, and how far it was tipped there; whether it has moved since
  card.addEventListener("pointerdown", (e) => { if (e.button === 0) held = { x: e.clientX, y: e.clientY, tip: { ...hand } }; dragged = false; });
  card.addEventListener("pointermove", (e) => {
    const x = held ? e.clientX - held.x : 0, y = held ? e.clientY - held.y : 0;
    if (held && !dragged && Math.hypot(x, y) > DRAGGED) { dragged = true; card.setPointerCapture(e.pointerId); card.classList.add("held"); }
    ease = EASE;
    if (dragged && held) {
      hand.y = soft(held.tip.y + x * HAND, TURN.y);
      hand.x = soft(held.tip.x + y * HAND, TURN.x);
      go();
    } else if (e.pointerType !== "touch") tipTo(e.clientX, e.clientY);
  }, { passive: true });
  const letGo = () => { const was = dragged; held = null; card.classList.remove("held"); if (was) { if (noMouse.matches) dragged = false; lie(); } };
  card.addEventListener("pointerup", letGo);
  card.addEventListener("pointercancel", letGo);
  card.addEventListener("pointerleave", () => { if (!held || !dragged) { held = null; lie(); } });
  // turned by hand, it is not the link being dragged off, nor, let go, the link being clicked (a key's click has no detail)
  card.addEventListener("dragstart", (e) => e.preventDefault());
  card.addEventListener("click", (e) => { if (dragged && e.detail) { e.preventDefault(); e.stopPropagation(); } dragged = false; }, { capture: true });
  const scrolled = () => {
    if (!strip && !noMouse.matches) return;   // the mark itself turns, and with a mouse only by it
    const top = strip ? strip.getBoundingClientRect().top : flat().top, tall = (strip ?? card).offsetHeight;   // by its bar, where most of the foil is: a phone has the middle of the whole card low on its screen
    if (top + tall < 0 || top > innerHeight) return;
    const up = Math.tanh(2.4 * (1 - (2 * (top + tall / 2)) / innerHeight));   // 0 in the screen's middle, all but -1 and 1 a third of the screen either side
    roll.y = ROLLED.y * up;
    roll.x = -ROLLED.x * up;
    ease = EASE;
    go();
  };
  document.addEventListener("scroll", scrolled, { passive: true, capture: true });   // whatever scrolls the page it is on
  scrolled();
  if (!still()) Object.assign(tip, to);   // first drawn as the scrolling has it, not on its way there
  new ResizeObserver(ask).observe(canvas);
  ask();
  for (const c of [canvas, faces]) c?.classList.add("on");
}
