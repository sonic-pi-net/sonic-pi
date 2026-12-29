// SPDX-License-Identifier: AGPL-3.0-or-later
// The site's live cards (info.js): each example's code, in the page as a <pre>,
// made a card — the code editable (and Reset), ▶ playing it through the app's
// engine on a scope slot of its own, and "Open in Sonic Pi" showing the editor
// with that code, the sound carrying on since the engine is one.
import { KEPT_KEYS as THEME_KEYS, onChange as onThemeChange } from "./theme.js";
import { LANGUAGE_KEY, tr } from "./i18n.js";
import { heldPress } from "./ui/held-press.js";
import { createCard } from "./ui/card.js";
import { createDeck } from "./ui/deck.js";
import { piano, fitKeys, keySize, QWERTY_KEYS } from "./ui/piano.js";
import { dial } from "./docs.js";

const STORE = "sp-site-card:";   // a card's edit, kept until Reset
const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };

/**
 * A page's examples as cards, each in its <pre>'s place: the Examples page's grid and the hero's one (the page has
 * them as <pre class="sp-card" data-key data-title data-blurb data-wide><code>, scripts/build-site.mjs). A card
 * keeps its block's id, so a link to it (#example-haunted) still lands on it.
 * @param pres   the <pre> elements, in page order
 * @param hooks  { play(code, {scopeSlot}) → job|null, stop(job), scopeFrame(slot, n), open(code, job) — the editor with this code (job: the card's run, if playing) }
 * @param host   the scrolling element they live in (Escape there stops a playing card)
 * @param root   the document or shadow root the cards live in
 */
// a block's code: a card the build wrote (scripts/build-site.mjs, ui/card-html.js) a line to a .cm-line, or a <pre>'s <code>
const codeOf = (block) => (block.matches("pre") ? (block.querySelector("code") ?? block).textContent : [...block.querySelectorAll(".cm-line")].map((l) => l.textContent).join("\n"));
// a block's heading level: the build's card's (a level under the heading it sits under), a <pre>'s the card's own
const levelOf = (block) => Number(block.querySelector(".qs-card-title")?.tagName.slice(1)) || 2;

// How tall a card may be: the part of the page on show (its scroller's height, less the bars over its top and a little air), which card.css
// reads as --card-most. Kept as the window changes size.
const fitted = new WeakSet();
function fitCardsTo(scroller) {
  const box = scroller instanceof Element ? scroller : document.scrollingElement;
  if (!box || fitted.has(box)) return;
  fitted.add(box);
  const fit = () => { if (box.clientHeight) document.documentElement.style.setProperty("--card-most", `${Math.max(240, box.clientHeight - (parseFloat(getComputedStyle(box).paddingTop) || 0) - 24)}px`); };
  fit();
  new ResizeObserver(fit).observe(box);
}

// A card's Open in Sonic Pi, which shows the editor in the page's place: not for a card of an article its reader is to
// stay on (data-stay: the plugin's sales page, where leaving is a sale lost).
const opens = (at, hooks) => (at.closest?.("[data-stay]") ? undefined : hooks.open);

export function mountExamples(pres, hooks, host, root = document) {
  fitCardsTo(host);
  const deck = createDeck(hooks, host);
  for (const pre of pres) {
    const d = pre.dataset;
    const card = deck.add(createCard({ title: d.title, code: codeOf(pre), blurb: d.blurb ?? "", key: d.key, actions: ["edit", "reset", "copy"], open: opens(pre, hooks), hooks, remember: STORE, root, wide: "wide" in d, level: levelOf(pre) }));
    if (pre.id) card.el.id = pre.id;
    pre.replaceWith(card.el);
    playIfPressed(card);
  }
  return withReveal(deck);
}

/**
 * A page's code blocks as cards, each in the block's place (Learn's teaser). The block's highlighted code stays as
 * the card's body until it is clicked into. A card is named for the heading above it, numbered within its section.
 * @param pres   the <pre> elements, in page order
 */
export function mountSnippets(pres, hooks, host, root) {
  fitCardsTo(host);
  const deck = createDeck(hooks, host);
  const counts = new Map();
  pres.forEach((pre, i) => {
    let h = pre.previousElementSibling;
    while (h && !/^H[1-6]$/.test(h.tagName)) h = h.previousElementSibling;
    const section = pre.dataset.title ?? h?.textContent.trim().replace(/\s+/g, " ") ?? tr("Example");   // a block may name itself (a page's teaser)
    const n = (counts.get(section) ?? 0) + 1; counts.set(section, n);
    pre.querySelectorAll(".copy-button").forEach((b) => b.remove());   // the page's own copy button: the card has one
    const open = opens(pre, hooks);   // asked while the block is still in its article
    const slot = el("div");   // the card takes the block into its body, so the block's place is held first
    pre.replaceWith(slot);
    const card = deck.add(createCard({ title: n > 1 ? `${section} · ${n}` : section, code: codeOf(pre).replace(/^\n/, "").replace(/\n$/, ""), blurb: pre.dataset.blurb ?? "", key: pre.dataset.key ?? `snippet-${i}`, hooks, sizes: true, actions: ["edit", "reset", "copy"], open, root, playable: !("still" in pre.dataset), level: levelOf(pre) }));   // a fragment (data-still) to read, not a program to play   // a <pre><code> keeps a leading newline the page never shows
    slot.replaceWith(card.el);
    playIfPressed(card);
  });
  return withReveal(deck);
}

/**
 * Several programs in one card, one chosen at a time from a row over it (the plugin page's). The host's code blocks
 * (<pre class="sp-card" data-title>, or the cards the build made of them) are the programs, each followed by a
 * <p class="sp-ways-about"> of words shown under the row while it is the one chosen. Chosen while the card plays, a
 * program plays in the other's place.
 * @param panel   an element for the card, between its bar and its code (a keyboard)
 * @param chosen  chosen(way, card): a program put in the card, the first as the card is made; way is { title, code, about }
 * @returns { deck, card, playing() }
 */
export function mountWays(host, hooks, scroller, root = document, panel = null, chosen = null) {
  const ways = [...host.querySelectorAll(".sp-card")].map((block) => ({
    title: block.dataset.title ?? block.querySelector(".qs-card-title")?.textContent ?? "",
    code: codeOf(block).replace(/^\n/, "").replace(/\n$/, ""),
    about: block.nextElementSibling?.matches(".sp-ways-about") ? block.nextElementSibling.textContent.trim() : "",
  }));
  fitCardsTo(scroller);
  const deck = createDeck(hooks, scroller);
  if (!ways.length) return { deck: withReveal(deck), card: null, playing: () => false };
  // the choices are the first thing in the card, under its bar, in the panel the synth's card has (docs.js
  // createInstrument: .pg-face), with no box or label of their own; whatever plays the card (the keys) is under them
  const face = el("div", "pg-face sp-ways-face");
  if (panel) face.appendChild(panel);
  const card = deck.add(createCard({ title: host.dataset.title ?? ways[0].title, code: ways[0].code, key: host.dataset.key ?? "ways", hooks, sizes: true, actions: ["edit", "reset", "copy"], open: opens(host, hooks), root, wide: true, panel: face, level: Number(host.closest("article")?.querySelector(".sec-title")?.tagName.slice(1) || 1) + 1 }));
  const playing = () => card.el.classList.contains("playing");

  const row = el("div", "sp-ways-row seg");   // the choices are the app's chip, the chosen one its filled one
  row.setAttribute("role", "group");
  row.setAttribute("aria-label", host.dataset.label ?? tr("Which program"));
  card.setBlurb(ways[0].about);   // what the chosen one does, where a card says what it is: its footer
  const buttons = ways.map((w, i) => {
    const b = el("button", "sp-way", w.title);
    b.type = "button";
    b.setAttribute("aria-pressed", String(i === 0));
    b.classList.toggle("active", i === 0);
    b.addEventListener("click", () => {
      buttons.forEach((x, k) => { x.setAttribute("aria-pressed", String(k === i)); x.classList.toggle("active", k === i); });
      card.setBlurb(w.about);
      const was = playing();
      if (was) card.onStop?.();
      card.setCode(w.code);
      chosen?.(w, card);
      if (was) card.onRun?.();
    });
    row.appendChild(b);
    return b;
  });
  face.prepend(row);
  host.replaceChildren(card.el);
  host.classList.add("live");
  chosen?.(ways[0], card);
  return { deck: withReveal(deck), card, playing };
}

/**
 * A dial that sets a program's random seed (the plugin page's): turned, the number after the card's first
 * use_random_seed is the dial's, and a card that plays runs the new code, its live loops taking it at their next time
 * round. The host's programs are ways of using a seed (mountWays): each has the dial at the seed in its code, which a
 * double-click goes back to. A program with no use_random_seed has no dial.
 * The dial turns in steps of SEED_STEP, counted from the seed in the code: a seed is a place in one long row of random
 * numbers, so the next seed up plays the same numbers one later, which sounds like the same music. A step on, it is
 * past every number a round of these programs takes.
 */
const SEED = /(use_random_seed\s+)(\d+)/, SEED_STEP = 100, SEED_STEPS = 100;
const SEED_RUN_MS = 150;   // a turn is many values: the code runs again once the dial has rested this long
export function mountSeedDial(host, hooks, scroller, root = document) {
  const room = el("div", "seed-dial-room");
  let runTimer = 0, knob = null, card = null;
  const seedOf = (code) => { const m = SEED.exec(code); return m ? Number(m[2]) : null; };
  const playing = () => card.el.classList.contains("playing");
  // the dial turns from the number the code has: the visitor may have typed another, or reset the card
  const sync = () => { const seed = knob ? seedOf(card.code()) : null; if (seed != null) knob.set(seed, false); };
  for (const type of ["pointerdown", "keydown", "wheel"]) room.addEventListener(type, sync, { capture: true, passive: true });
  const turned = () => {
    card.setCode(card.code().replace(SEED, (all, word) => word + knob.text()));
    clearTimeout(runTimer);
    if (playing()) runTimer = setTimeout(() => { if (playing()) card.onRun?.(); }, SEED_RUN_MS);
  };
  const fit = (way, itsCard) => {
    card = itsCard;
    clearTimeout(runTimer);
    const own = seedOf(way.code);
    const least = own % SEED_STEP;
    knob = own == null ? null : dial({ name: "seed", min: least, max: least + SEED_STEP * (SEED_STEPS - 1), step: SEED_STEP, default: own, doc: tr("The random seed. Every number plays something different, and the same number always plays the same.") }, turned, { detail: false });
    room.hidden = !knob;
    room.replaceChildren(...(knob ? [knob.root] : []));
    sync();   // the card's code as the visitor left it
  };
  return mountWays(host, hooks, scroller, root, room, fit).deck;
}

/**
 * A keyboard that plays a program as a MIDI keyboard plays one in the plugin (the plugin page's): each key pressed
 * reaches the running code as the cue a note from the DAW is, "/midi:daw:1/note_on" with its note and a velocity, so
 * the code under it is code for the plugin as it stands. The host's programs are ways of answering the keys
 * (mountWays). A key pressed while the card is not playing plays it first; the computer's own keys play too, as they
 * play the instrument page's keyboard, while the focus is here and not in the code.
 * @param hooks  the examples' (mountExamples), and cue(address, args): a cue into the running program; waiting(job):
 *               whether a thread of that run waits on a sync
 */
const MIDI_NOTE_ON = "/midi:daw:1/note_on", MIDI_VELOCITY = 100;
export function mountMidiKeys(host, hooks, scroller, root = document) {
  const keysBox = el("div", "midi-keys-piano"), keysRoom = el("div", "midi-keys-room");   // the room pads, the box in it is measured
  keysRoom.appendChild(keysBox);
  const { deck, card, playing } = mountWays(host, hooks, scroller, root, keysRoom);
  if (!card) return deck;

  // the card playing, and a thread of its run waiting on a sync, before a key's cue is sent: a cue with no program
  // waiting on it is heard by nobody. The run starts when the engine is up and its synths are in, which on a first
  // press takes a second or more; a program that never waits (an edit took its sync out) is given up on.
  // Presses made meanwhile are held, the last one playing when it is up (ui/held-press.js): never all of them at once.
  const WAIT_MOST = 6000;
  // While it starts the card says so, where it says what is wrong with a program: keys pressed into silence look broken.
  const STARTING = tr("Starting…"), said = card.el.querySelector(".qs-state");
  const start = () => {
    const run = card.onRun?.();   // the run clears what the card last said: the word goes up after it
    if (said && !said.textContent) said.textContent = STARTING;
    return Promise.resolve(run).then(async () => {
      if (!hooks.waiting) return new Promise((r) => setTimeout(r, 200));
      for (const from = performance.now(); performance.now() - from < WAIT_MOST && playing() && !hooks.waiting(card.job);) await new Promise((r) => setTimeout(r, 25));
    }).finally(() => { if (said?.textContent === STARTING) said.textContent = ""; });
  };
  const press = heldPress({ ready: playing, start, send: (note) => hooks.cue?.(MIDI_NOTE_ON, [note, MIDI_VELOCITY]) });

  // the instrument page's keyboard (docs.js): the same keys in the same room, its letters on them, z and x its octaves
  let base = 48, drawnFor = 0;
  const draw = () => {
    drawnFor = keysBox.clientWidth;
    const { octaves, keyWidth, keyHeight } = fitKeys(drawnFor || 600);
    const labels = {};
    [...QWERTY_KEYS].forEach((k, i) => (labels[base + i] = k));
    keysBox.replaceChildren(piano({ from: base, to: base + octaves * 12, labels, onKey: press, keyWidth, keyHeight }));
  };
  draw();
  new ResizeObserver(() => { if (keysBox.clientWidth && Math.abs(keysBox.clientWidth - drawnFor) > 4) draw(); }).observe(keysBox);
  keySize.follow(keysBox, draw);   // redraw when the keyboard size switch changes (ui/piano.js keySize)
  const shiftOctave = (by) => { base = Math.min(96, Math.max(24, base + by)); draw(); };

  host.tabIndex = -1;
  // a press anywhere on it but in the code brings the computer's keys here (the piano's keys take no focus of their own)
  host.addEventListener("pointerdown", (e) => { if (!e.target.closest?.(".cm-editor")) host.focus({ preventScroll: true }); });
  host.addEventListener("keydown", (e) => {
    if (e.metaKey || e.ctrlKey || e.altKey || e.target.closest?.(".cm-editor, input, textarea")) return;
    const key = e.key.toLowerCase(), i = QWERTY_KEYS.indexOf(key);
    if (i >= 0) {
      e.preventDefault();
      if (e.repeat) return;   // held: one note, not the keyboard's repeats
      const k = keysBox.querySelector(`.sp-key[data-note="${base + i}"]`);
      if (k) { k.classList.add("down"); setTimeout(() => k.classList.remove("down"), 150); }
      press(base + i);
    } else if (key === "z") shiftOctave(-12);
    else if (key === "x") shiftOctave(12);
  });
  return deck;
}

/**
 * A showcase: the app in a frame, playing a piece to be looked at (showcase.js has the frame's side). The host holds
 * the piece (<script type="application/json" class="showcase-code">: { code }) and a button, .showcase-sound, under
 * the frame; beside the host, in its figure, buttons with data-view say what the frame's panel shows.
 * Silent as it opens. The button starts the piece again out loud, and again silently: a browser lets sound start
 * only in a press, so the audio context is made here, in the press, and handed to a frame loaded anew. One is heard at
 * a time, this or the page: going out loud stops what the page plays, and it goes silent when the page plays something
 * after that, or when it is no longer on show.
 */
export function mountShowcase(host, root = document) {
  let code = "";
  try { code = JSON.parse(host.querySelector("script.showcase-code")?.textContent ?? "{}").code ?? ""; } catch {}
  if (!code) return;
  const scope = host.closest("figure") ?? host.parentElement;
  // the view buttons beside it: not the host, whose own data-view is the view it opens on (counted among them, it was
  // pressed whenever its sound button was, and the view went back to that one)
  const views = [...scope.querySelectorAll("[data-view]")].filter((b) => b !== host);
  const button = scope.querySelector(".showcase-sound"), label = button?.querySelector("span") ?? button;
  let view = host.dataset.view ?? "processes", audio = null, frame = null;

  // out loud, the page is told (main.js): its bar's stop shows, moves with the frame's sound (the frame's engine's
  // scope of what it sent out, read as the page reads its own), and stops it
  let told = false;
  const tell = () => {
    if (!!audio === told) return;
    told = !!audio;
    root.dispatchEvent(new CustomEvent("sp-showcase-sound", { detail: { on: told, read: () => { try { return frame?.contentWindow?.sonicPi?.engine?.getDeviceScope?.(0, 1024) ?? null; } catch { return null; } } } }));
  };
  for (const type of ["sp-stop", "sp-run"]) root.addEventListener(type, () => sound(false));   // the page's Stop, and its runs (main.js)
  const paint = () => {
    for (const b of views) { b.setAttribute("aria-pressed", String(b.dataset.view === view)); b.classList.toggle("active", b.dataset.view === view); }
    if (button) { button.setAttribute("aria-pressed", String(!!audio)); if (label?.dataset.on) label.textContent = audio ? label.dataset.on : label.dataset.off; }
    host.classList.toggle("sounding", !!audio);
    tell();
  };
  // The frame drawn at the scale that fits its box's width: the box's over the frame's window (site.css .showcase
  // iframe), as a plain number, measured as the box changes width and as a frame comes
  let boxWidth = 0;
  const fit = () => { if (frame && boxWidth) host.style.setProperty("--fit", String(boxWidth / parseFloat(getComputedStyle(frame).width))); };
  new ResizeObserver(([e]) => { boxWidth = e.contentBoxSize[0].inlineSize; fit(); }).observe(host);
  function load() {
    frame?.remove();
    frame = el("iframe");
    frame.title = host.dataset.title ?? "";
    frame.tabIndex = -1;
    // the log's and cues' text at its smallest beside the code, and no metronome strip (the room goes to the log and
    // the cues); and this page's colours, so the frame opens in them (a change made here afterwards it is told: below)
    const storage = { "sp-log-smaller": "8", "sp-metro-shown": "false" };
    for (const key of [...THEME_KEYS, LANGUAGE_KEY]) { try { const kept = localStorage.getItem(key); if (kept != null) storage[key] = kept; } catch {} }   // and the language chosen: the showcase is in the page's
    frame.showcase = { code, view, audio, line: Number(host.dataset.line) || 1, plugin: host.dataset.plugin, heard: host.dataset.heard ? new URL(host.dataset.heard, document.baseURI).href : "", storage, follows: THEME_KEYS };
    frame.src = host.dataset.src ?? "code.html";
    host.prepend(frame);
    fit();
    paint();
  }
  // this page's colours changed: the frame takes them up
  onThemeChange(() => { for (const key of THEME_KEYS) { try { frame?.contentWindow?.spShowcase?.keep?.(key, localStorage.getItem(key)); } catch {} } });
  // The loud frame's sound goes out through a level of this page's own, which the frame's engine takes for the
  // context's output (it connects to context.destination): so the sound can be faded to nothing before its context is
  // closed. A context closed while it sounds leaves its last moment in the browser's output, and WebKit plays that
  // when the next context starts: a snatch of the old sound at every Sound on.
  const FADE = 0.04, levels = new WeakMap();
  function quieten(context) {
    const level = levels.get(context);
    if (level) { level.gain.cancelScheduledValues(context.currentTime); level.gain.setValueAtTime(level.gain.value, context.currentTime); level.gain.linearRampToValueAtTime(0, context.currentTime + FADE); }
    setTimeout(() => context.close().catch(() => {}), 300);   // closed once silence has gone all the way out
  }
  function sound(on) {
    if (on === !!audio) return;
    if (audio) {
      quieten(audio);
      audio = null;
      paint();
      return void setTimeout(load, FADE * 1000 + 20);   // the frame goes once its sound has faded
    }
    root.dispatchEvent(new CustomEvent("sp-showcase-press"));   // the page stops what it plays (main.js), before there is a context here for its Stop to end
    // made and started here, in the press; the frame is loaded once it runs. A context is not running the moment it
    // is resumed (WebKit takes a while), and a frame handed one that is not yet running played on in silence.
    const made = (audio = new AudioContext({ latencyHint: "interactive", sampleRate: 48000 }));
    const out = made.destination, level = made.createGain();
    level.connect(out);
    levels.set(made, level);
    Object.defineProperty(made, "destination", { configurable: true, get: () => level });
    paint();
    made.resume().catch(() => {}).then(() => { if (audio === made) load(); });
  }
  // the page going (a reload, a link): nothing left sounding in the output for whatever starts next
  addEventListener("pagehide", () => { const level = audio && levels.get(audio); if (level) level.gain.value = 0; });
  for (const b of views) b.addEventListener("click", () => {
    view = b.dataset.view;
    if (frame) {
      frame.showcase.view = view;   // and where a frame loaded anew begins
      frame.contentWindow?.spShowcase?.show(view);
    }
    paint();
  });
  host.addEventListener("click", () => sound(!audio));   // anywhere on the picture, or its button, in the row under it
  if (button && !host.contains(button)) button.addEventListener("click", () => sound(!audio));
  // out loud, it gives way: to the page's own sound as it starts (not to the last of what it stopped itself, still
  // ringing out), and when it is no longer on show
  let sounding = root.body.classList.contains("sounding");
  new MutationObserver(() => { const was = sounding; sounding = root.body.classList.contains("sounding"); if (sounding && !was) sound(false); }).observe(root.body, { attributes: true, attributeFilter: ["class"] });
  setInterval(() => { if (audio && !host.offsetParent) sound(false); }, 500);
  if (host.dataset.lazy == null) return load();
  // data-lazy (the home page's, down its page): loaded the first time it is on show, so a visit that stays up top does
  // not fetch it
  const shown = new IntersectionObserver((entries) => {
    if (!entries.some((e) => e.isIntersecting)) return;
    shown.disconnect();
    if (!frame) load();
  });
  shown.observe(host);
  paint();
}

// a card whose Play was pressed before the script had made it (the page's own few lines, scripts/build-site.mjs): played
// now, as the press asked
function playIfPressed(card) {
  if (!window.spPendingPlay || window.spPendingPlay !== card.key) return;
  window.spPendingPlay = null;
  queueMicrotask(() => card.onRun?.());
}

// the deck's api as the pages know it, with the card element for a key
const withReveal = (deck) => Object.assign(deck, { reveal: (key) => deck.find(key)?.el ?? null });
