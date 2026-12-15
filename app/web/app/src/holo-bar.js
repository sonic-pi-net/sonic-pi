// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The hologram on the bar of the Plugin's window (home.html .wc-foil, site.css): the top of holo.spot's own card, drawn
// live by its own engine (holospot, github.com/dmitrykurash/holospot, MIT), with the settings its site opens with. The
// card, the lamps (fixed in the room: lights "world") and the place it is seen from are the site's. The bar shows a
// strip of the card's face, square on, as the eye sees each point of it, and the page then turns it with the window.
// The window's name and its buttons are embossed: raised in the engine's height map, beside the scratches it has there,
// so the lamps light their edges as they light the rest; their faces are printed black, so they can be read on any of it, dark
// foil too, where their lit edges draw them.
// The window tips under the mouse as it crosses the Plugin's card, pressed back where the mouse is; held and dragged, it
// turns with the hand, and eases back when let go. The foil is turned by the same angles. It moves only as it is moved,
// and lies flat otherwise. Where there is no mouse, the page's scrolling tips it. Without the engine's files or WebGL 2
// the bar stays as site.css has it.
const DEG = Math.PI / 180;
const CARD = { w: 63, h: 88, thick: 0.33 };                   // mm: holo.spot's card
const EYE = [0.07987526, 0.08003662, 0.30295794];             // metres: where holo.spot sees it from, its middle at 0 (its shotCamera)
const STRIP = { y: 28.5, px: 9.28 };                          // the bar's middle, mm above the card's; and the px to each mm of it
const HELD = { x: 0, y: -2.5 };                // degrees added to the card's own pose, the window flat: steel, with a little colour
const TIP = { x: 5, y: 9 };                    // degrees the window tips at most: its top and bottom, its sides
const ROLLED = { x: 6, y: 17 };                // degrees it tips as the page scrolls it, where there is no mouse: from the screen's middle to near its edges
const TURN = { x: 18, y: 34 }, HAND = 0.22;    // degrees it can be turned by hand, and for each px the hand moves
// as far as the foil goes with it, which the window can pass: turned further left, the card is seen edge on
const FOIL = { x: [-16, 14], y: [-18, 30] };
const EASE = 9, EASE_BACK = 5;                 // per second: how quickly it follows, and how quickly it lies down again
const DRAGGED = 6;                             // px: a press that has moved this far is a drag and not a click

// The height map: one strip as wide as the card, repeated down it (the engine's tiling 1), light where the foil is high.
const MAP = { w: 2048, h: 256 }, MAP_MM = MAP.w / CARD.w;     // px, and the px to each mm
const SCRATCHES_TOP = 160;                                     // the row of holo.spot's picture that ours starts at: it has only those the bar shows
const RAISED = 0.105, BEVEL = 0.9;                            // mm the words stand up; px of the bar their edges slope over
const BUMP_H0 = 0.0028;                                       // the engine's: a map's height at strength 1, of its width

/** The words and the buttons, on `g`, `px` of it to one of the bar's, the bar's middle at `mid`: each grown by `out` all round. */
function letter(g, { words, font, spacing, buttons, W }, px, mid, out) {
  Object.assign(g, { textAlign: "center", textBaseline: "middle", lineJoin: "round", font: font(px), lineWidth: 2 * out * px });
  if ("letterSpacing" in g) g.letterSpacing = `${spacing * px}px`;
  const x = mid.x + (spacing * px) / 2;   // the last letter has its space after it too
  if (out) g.strokeText(words, x, mid.y);
  g.fillText(words, x, mid.y);
  for (const b of buttons) { const s = (b.size + 2 * out) * px; g.fillRect(mid.x + (b.x - W / 2) * px - s / 2, mid.y - s / 2, s, s); }
}

/** The map: holo.spot's scratches at holo.spot's size and depth, and the bar's `print` raised. */
function heightMap(scratches, preset, print) {
  const canvas = () => Object.assign(document.createElement("canvas"), { width: MAP.w, height: MAP.h });
  const tiling = preset["bump.tiling"], cut = preset["bump.strength"] * BUMP_H0 * (CARD.w / tiling);   // mm their deepest goes
  const high = cut + RAISED, c = canvas(), g = c.getContext("2d");
  const tw = MAP.w / tiling, size = Math.round(tw) / scratches.width;
  for (let i = 0; i * tw < MAP.w; i++) {
    const x = Math.round(i * tw), wide = Math.round((i + 1) * tw) - x;   // whole px: a part of one shows as a line
    g.drawImage(scratches, x, SCRATCHES_TOP * size, wide, scratches.height * size);
  }
  g.globalCompositeOperation = "difference";   // in theirs dark is high
  g.fillStyle = "#fff";
  g.fillRect(0, 0, MAP.w, MAP.h);
  g.globalCompositeOperation = "source-over";
  g.globalAlpha = 1 - cut / high;
  g.fillStyle = "#000";
  g.fillRect(0, 0, MAP.w, MAP.h);
  const px = MAP_MM / STRIP.px, tall = MAP.h / MAP_MM;   // the map's px to one of the bar's; its height, mm
  const mid = { x: MAP.w / 2, y: MAP.h - (((STRIP.y + CARD.h / 2) / tall) % 1) * MAP.h };   // the bar's middle: the map starts at the card's bottom left
  const up = canvas(), l = up.getContext("2d");
  const STEPS = 10;
  for (let i = 0; i <= STEPS; i++) {   // from their foot up, each step narrower and higher
    const v = Math.round(255 * (RAISED / high) * (0.5 - 0.5 * Math.cos((Math.PI * (i + 1)) / (STEPS + 1))));
    l.fillStyle = l.strokeStyle = `rgb(${v} ${v} ${v})`;
    for (const dy of [-MAP.h, 0, MAP.h]) letter(l, print, px, { x: mid.x, y: mid.y + dy }, BEVEL * (1 - i / STEPS));
  }
  g.globalAlpha = 1;
  g.globalCompositeOperation = "lighter";
  g.drawImage(up, 0, 0);
  return { "bump.map": c.toDataURL("image/png"), "bump.tiling": 1, "bump.strength": high / (BUMP_H0 * CARD.w), "bump.invert": false };
}

/** Draws the foil on `canvas`, in `card` (.way-card), got ready once it is a screen away or nearer. */
export function mountHoloBar(card, canvas) {
  let scroller = card.parentElement;
  while (scroller && !/auto|scroll/.test(getComputedStyle(scroller).overflowY)) scroller = scroller.parentElement;
  const near = new IntersectionObserver((all) => {
    if (!all.some((e) => e.isIntersecting)) return;
    near.disconnect();
    start(card, canvas).catch((e) => console.warn("holo bar: not drawn", e));
  }, { root: scroller, rootMargin: "100% 0px" });
  near.observe(canvas.parentElement);
}

async function start(card, canvas) {
  const scratches = new Image();
  scratches.src = new URL("site/media/home/scratches.jpg", document.baseURI).href;
  const [kit] = await Promise.all([import("./holo-kit.js"), scratches.decode(), document.fonts.ready]), preset = kit.PRESET;
  const art = canvas.closest(".wc-art"), bar = canvas.parentElement, name = bar.querySelector("span"), squares = [...bar.querySelectorAll("i")];
  const print = () => {
    const css = getComputedStyle(name);
    return { W: bar.clientWidth, words: name.textContent, font: (px) => `${css.fontWeight} ${parseFloat(css.fontSize) * px}px ${css.fontFamily}`, spacing: parseFloat(css.letterSpacing) || 0, buttons: squares.map((s) => ({ x: s.offsetLeft + s.offsetWidth / 2, size: s.offsetWidth })) };
  };
  const raised = () => heightMap(scratches, preset.values, print());
  // their faces, printed where they are raised
  const faces = canvas.cloneNode();
  canvas.after(faces);
  const printFaces = (W, H, scale) => {
    faces.width = W * scale; faces.height = H * scale;
    const g = faces.getContext("2d");
    g.fillStyle = "#000";
    letter(g, print(), scale, { x: faces.width / 2, y: faces.height / 2 }, 0);
  };

  const renderer = new kit.WebGLRenderer({ canvas, antialias: true });
  const holo = new kit.Holo(renderer, { lights: "world" }), scene = new kit.Scene();
  const eye = new kit.Vector3(...EYE), camera = new kit.PerspectiveCamera(1, 1, 0.01, 10);
  const foil = holo.card({ settings: { ...preset, values: { ...preset.values, ...raised() } }, scene: true });
  let mapped = bar.clientWidth;   // the bar's width the map was made for: the buttons are at its left
  scene.add(foil);
  const obj = holo.get(foil), rest = kit.shotRotation(obj.pose);
  await obj.ready;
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
    const e = eye.clone().applyMatrix4(foil.matrixWorld.clone().invert()), m = 1000 * STRIP.px, full = 4000;   // px to the metre of it; px of a view to crop from
    camera.position.copy(eye);
    camera.quaternion.copy(foil.quaternion);
    camera.fov = (2 * Math.atan(full / 2 / m / (e.z - front))) / DEG;
    camera.setViewOffset(full, full, full / 2 - W / 2 - e.x * m, full / 2 - H / 2 - ((STRIP.y / 1000) - e.y) * m, W, H);
  };
  const draw = (now) => {
    frame = 0;
    const W = canvas.clientWidth, H = canvas.clientHeight;
    if (!W || !H) return;   // its page is not the one on show
    if (still()) to.x = to.y = 0;
    const k = last ? 1 - Math.exp((-ease * Math.min(now - last, 100)) / 1000) : 0;
    last = now;
    for (const a of ["x", "y"]) { tip[a] += (to[a] - tip[a]) * k; if (Math.abs(to[a] - tip[a]) < 0.01) tip[a] = to[a]; }
    art.style.transform = tip.x || tip.y ? `perspective(900px) rotateX(${(-tip.x).toFixed(3)}deg) rotateY(${tip.y.toFixed(3)}deg)` : "";   // CSS turns about x the other way to the engine
    if (W !== w || H !== h) {
      w = W; h = H;
      const scale = Math.min(devicePixelRatio || 1, 2);
      renderer.setPixelRatio(scale);
      renderer.setSize(W, H, false);
      printFaces(W, H, scale);
      if (W !== mapped) { mapped = W; holo.setScene(raised()); obj.ready.then(ask); }
    }
    aim(foilAt(tip.x, FOIL.x), foilAt(tip.y, FOIL.y), W, H);
    holo.render(scene, camera);
    if (tip.x !== to.x || tip.y !== to.y) ask(); else last = 0;
  };
  const ask = () => { frame ||= requestAnimationFrame(draw); };
  // the mouse's place across the window, measured on the window lying flat: -1 to 1, all but there at its edges, and the
  // last of it over the rest of the card
  const face = art.offsetParent;
  const tipTo = (x, y) => {
    const b = face.getBoundingClientRect();
    to.y = TIP.y * Math.tanh((2 * (x - b.left - art.offsetLeft)) / art.offsetWidth - 1);
    to.x = TIP.x * Math.tanh((2 * (y - b.top - art.offsetTop)) / art.offsetHeight - 1);
    ask();
  };
  const lie = () => { to.x = to.y = 0; scrolled(); ease = EASE_BACK; ask(); };   // where there is no mouse, back to where the scrolling has it
  let held = null, dragged = false;   // where it was pressed, and how far it was tipped there; whether it has moved since
  card.addEventListener("pointerdown", (e) => { if (e.button === 0) held = { x: e.clientX, y: e.clientY, tip: { ...tip } }; dragged = false; });
  card.addEventListener("pointermove", (e) => {
    const x = held ? e.clientX - held.x : 0, y = held ? e.clientY - held.y : 0;
    if (held && !dragged && Math.hypot(x, y) > DRAGGED) { dragged = true; card.setPointerCapture(e.pointerId); card.classList.add("held"); }
    ease = EASE;
    if (dragged && held) {
      to.y = soft(held.tip.y + x * HAND, TURN.y);
      to.x = soft(held.tip.x + y * HAND, TURN.x);
      ask();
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
    if (!noMouse.matches || dragged) return;
    const top = face.getBoundingClientRect().top + art.offsetTop, tall = art.offsetHeight;
    if (top + tall < 0 || top > innerHeight) return;
    const up = Math.tanh(2.4 * (1 - (2 * (top + tall / 2)) / innerHeight));   // 0 in the screen's middle, all but -1 and 1 a third of the screen either side
    to.y = ROLLED.y * up;
    to.x = -ROLLED.x * up;
    ease = EASE;
    ask();
  };
  document.addEventListener("scroll", scrolled, { passive: true, capture: true });   // whatever scrolls the page it is on
  scrolled();
  new ResizeObserver(ask).observe(canvas);
  ask();
  for (const c of [canvas, faces]) c.classList.add("on");
}
