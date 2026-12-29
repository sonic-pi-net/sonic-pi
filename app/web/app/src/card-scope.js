// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The live loop's scope in the code on the Plugin's card (way-cards.js): the editor's own (loopscope.js), given not what
// a loop puts out, as nothing sounds here, but what its code would: each of its sounds worked out from when it was hit.
import { LoopScopeState, LOOP_SCOPE_TINT, SWEEP_SEARCH, SWEEP_WINDOW, drawLoopScope } from "./loopscope.js";

const RATE = 48, FRAMES = SWEEP_WINDOW + SWEEP_SEARCH;   // frames a ms; as many as the editor's is given
const FADE = 250;                                        // ms: how long it takes to go (site.css .wc-scope)
const noise = (i) => { const v = Math.sin(i * 12.9898) * 43758.5453; return 2 * (v - Math.floor(v)) - 1; };   // the same each time
/** Each sound (data-voice in home.html and partials/daw-track.html): how long it lasts, ms, and its wave, -1 to 1, `t` ms and `i` frames after it is hit. */
const VOICES = {
  kick: { ms: 900, wave: (t) => 0.9 * Math.min(1, t) * Math.exp(-t / 130) * Math.sin(2 * Math.PI * (0.05 * t + 2.4 * (1 - Math.exp(-t / 20)))) },   // falls to 50 Hz
  hat: { ms: 200, wave: (t, i) => 0.07 * Math.exp(-t / 28) * noise(i) },
  tb303: { ms: 300, wave: (t) => 0.5 * Math.exp(-t / 90) * (2 * ((0.0824 * t) % 1) - 1) },   // a sawtooth at E2 (82.4 Hz), decaying over about 300 ms
};
// its frames, worked out once: worked out again for each picture, they were most of what the card cost to run
const framesOf = (v) => (v.frames ??= Float32Array.from({ length: v.ms * RATE }, (_, i) => v.wave(i / RATE, i)));

/** The newest frames at `now`, as the engine's getScope gives a loop's, of `hits`, [{ voice, at }], ms on the page's clock. */
export function scopeFrameOf(hits, now, out = new Float32Array(FRAMES)) {
  out.fill(0);
  for (const { voice, at } of hits) {
    const sound = framesOf(VOICES[voice]), first = Math.round((now - at) * RATE) - FRAMES;   // the frames since it was hit, at the first of these
    for (let i = Math.max(0, -first), end = Math.min(FRAMES, sound.length - first); i < end; i++) out[i] += sound[first + i];
  }
  return { frames: FRAMES, channels: 1, interleaved: out, writePosition: Math.round(now * RATE) };
}

/** The scope: its canvas, hit(voice, at) for each sound, run(on) to draw it or let it go; or seek(hits, t), as it is `t` ms
 *  into `hits`, the same picture for the same t whatever was drawn before it, and seek(null) to let it go. */
export function cardScope() {
  const el = document.createElement("canvas"), samples = new Float32Array(FRAMES);
  el.className = "wc-scope";
  let hits = [], state = new LoopScopeState(), frame = 0, on = false, off = 0;
  const draw = () => {
    const now = performance.now();
    frame = on || now < off ? requestAnimationFrame(draw) : 0;
    hits = hits.filter((h) => now - h.at < VOICES[h.voice].ms + FRAMES / RATE);
    if (state.feed(scopeFrameOf(hits, now, samples), false)) drawLoopScope(el, state, { tint: LOOP_SCOPE_TINT });
  };
  return {
    el,
    hit(voice, at) { if (VOICES[voice]) hits.push({ voice, at }); },
    seek(all, t) {
      el.classList.toggle("on", !!all);
      if (!all) return;
      const past = new LoopScopeState();
      for (let i = 4; i >= 0; i--) past.feed(scopeFrameOf(all, t - (i * 1000) / 60, samples), false);   // its level falls over the frames before
      drawLoopScope(el, past, { tint: LOOP_SCOPE_TINT });
    },
    run(now) {
      if (now === on) return;
      on = now;
      if (on) { hits = []; state = new LoopScopeState(); } else off = performance.now() + FADE;
      el.classList.toggle("on", on);
      frame ||= requestAnimationFrame(draw);
    },
  };
}
