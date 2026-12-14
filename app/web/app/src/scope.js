// SPDX-License-Identifier: AGPL-3.0-or-later
// Scopes: the engine's output drawn with a glow and a trail,
// in the theme's Scope colours. Three views, as native has them: the mono
// wave, both channels, and Lissajous (left across, right up), which the
// quickstart "Scope Art" cards draw with. The main scope reads what the engine
// sent to the audio output (its device scope), on the web as in the plugin;
// a card's scope mirrors it, reading the same.
import { css, parseColour, blend, cssColour } from "./theme.js";
import { perfAdd } from "./perf.js";
import { LoopScopeState, sayHeard, SILENT_HOLD_MS } from "./loopscope.js";
import { animateWhileShown } from "./ui/shown.js";
import { FRAMES as SPECTRUM_FRAMES, Spectrum, bucketsFor, follow } from "./spectrum.js";

// The frames a scope draws: about 43 ms at 48 kHz, as the analysers it once read gave
const WINDOW = 2048;

// The bars are native's spectrum (spectrum.js). Each paint washes the last with the background, so the heights a bar
// falls from fade out above it, as native's do (scope_window.cpp): native washes at 70 of 255 on its frame tick, about
// 30 a second (FramePacer). Here every frame, by the clock, so the fade is as quick at any frame rate.
const NATIVE_FRAME_MS = 1000 / 30, BARS_KEEP = 1 - 70 / 255;

export class Scope {
  constructor(canvas, { mode = "wave", lineWidth = 2, glow = 12, trail = 0.25 } = {}) {
    this.canvas = canvas;
    this.ctx = canvas.getContext("2d");
    Object.assign(this, { mode, lineWidth, glow, trail });
    this.engine = null;
    this.source = null;
    this.w = 0;
    this.h = 0;
    this.running = false;
    this.wokenAt = -Infinity;   // the last wake(): a sound on its way
    this.heard = new LoopScopeState();   // whether there is sound to show, as a loop's scope tells it (loopscope.js sayHeard)
    sayHeard(canvas, this.heard);
    this.resize = this.resize.bind(this);
    this.observer = new ResizeObserver(this.resize);
    this.observer.observe(canvas);
    this.resize();
  }

  resize() {
    const dpr = (this.dpr = window.devicePixelRatio || 1);
    this.w = this.canvas.clientWidth;
    this.h = this.canvas.clientHeight;
    this.canvas.width = Math.max(1, Math.round(this.w * dpr));
    this.canvas.height = Math.max(1, Math.round(this.h * dpr));
    this.ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    if (!this.running) this.drawSilent();
  }

  /** Reads the engine's output: the newest WINDOW frames of what it sent to the device, each frame drawn. */
  attach(engine) {
    this.engine = engine;
    this.start();
  }

  /** Draws what another scope taps. */
  mirror(source) {
    this.source = source;
    this.start();
  }

  // Drawn a frame at a time while it can be seen (ui/shown.js: its canvas on screen, the page visible) and has
  // something to show. Once its canvas says it has no sound (loopscope.js sayHeard: data-sound "off", SILENT_HOLD_MS
  // after the sound has gone, as it fades out) it rests until wake(), its last frame left to fade. Its bars and their
  // peaks have fallen by then (spectrum.js: a peak holds half a second, then falls 70 dB in a second and a half), so
  // that frame is the one it would have gone on drawing. It drew every frame before, out of sight and faded out alike:
  // about 6% of the page's main thread at 2x as a beat played (Sam, 14 Dec 2026).
  start() {
    if (this.loop) return this.wake();   // another engine: drawn from it
    this.running = true;
    this.loop = animateWhileShown(this.canvas, (now) => {
      const t0 = performance.now();
      if (!this.paused) this.draw(now);       // native's ScopePaused: the last frame stays
      perfAdd(this.source ? "cardScope" : "scope", performance.now() - t0);
      if (this.canvas.dataset.sound === "off" && t0 - this.wokenAt >= SILENT_HOLD_MS) this.loop.rest();
    });
  }

  /** A sound on its way (main.js onRecord): drawn while it can be seen, and kept drawing for SILENT_HOLD_MS before it
   *  may rest again, as a sound's record comes ahead of the sound. */
  wake() {
    this.wokenAt = performance.now();
    this.loop?.wake();
  }

  stop() {
    this.running = false;
    this.loop?.stop();
    this.loop = null;
    this.drawSilent();
  }

  destroy() {
    this.running = false;
    this.loop?.stop();
    this.loop = null;
    this.observer.disconnect();
  }

  drawSilent() {
    const { ctx, w, h } = this;
    ctx.globalAlpha = 1;
    ctx.fillStyle = css("PaneBackground");
    ctx.fillRect(0, 0, w, h);
    ctx.strokeStyle = css("WindowBorder");
    ctx.lineWidth = 1;
    ctx.beginPath();
    ctx.moveTo(0, h / 2);
    ctx.lineTo(w, h / 2);
    ctx.stroke();
  }

  stroke(colour) {
    const { ctx } = this;
    ctx.strokeStyle = colour;
    ctx.lineJoin = "round";
    if (this.glow > 0) {
      ctx.lineWidth = this.lineWidth + this.glow;
      ctx.globalAlpha = 0.12;
      ctx.stroke();
      ctx.lineWidth = this.lineWidth + this.glow / 3;
      ctx.globalAlpha = 0.25;
      ctx.stroke();
      ctx.globalAlpha = 1;
    }
    ctx.lineWidth = this.lineWidth;
    ctx.stroke();
  }

  // The engine's newest `frames` frames into L and R: a mono output is drawn as both, and nothing yet as silence
  read(engine, frames = WINDOW) {
    if (this.L?.length !== frames) { this.L = new Float32Array(frames); this.R = new Float32Array(frames); }
    const { L, R } = this, got = engine.getDeviceScope(0, frames);
    this.heard.feed(got, false);
    sayHeard(this.canvas, this.heard);
    if (!got) { L.fill(0); R.fill(0); return; }
    const { channels, interleaved } = got, lead = frames - got.frames;
    L.fill(0, 0, lead);
    R.fill(0, 0, lead);
    for (let i = 0; i < got.frames; i++) {
      L[lead + i] = interleaved[i * channels];
      R[lead + i] = interleaved[i * channels + (channels > 1 ? 1 : 0)];
    }
  }

  draw(now = performance.now()) {
    const engine = this.engine ?? this.source?.engine;
    const { ctx, w, h } = this;
    if (!engine || !w || !h) return;
    const bars = this.mode === "bars";
    this.read(engine, bars ? SPECTRUM_FRAMES : WINDOW);   // a mirror reads for itself, so it moves while the main scope is paused
    const { L, R } = this;
    const dt = this.drawnAt === undefined ? 0 : Math.min(100, now - this.drawnAt);   // ms since the paint before
    this.drawnAt = now;
    // what is left of the last paint: the bars native's, the lines the Trail preference's
    ctx.globalAlpha = 1 - (bars ? BARS_KEEP ** (dt / NATIVE_FRAME_MS) : this.trail);
    ctx.fillStyle = css("PaneBackground");
    ctx.fillRect(0, 0, w, h);
    ctx.globalAlpha = 1;
    if (bars) return this.drawBars(L, R, dt, engine.audioContext?.sampleRate ?? engine.node?.context?.sampleRate ?? 48000);
    const n = L.length;
    const clamp = (x) => Math.max(-1, Math.min(1, x));
    const plot = (data, y0, span) => {
      ctx.beginPath();
      for (let i = 0; i < n; i++) {
        const x = (i / (n - 1)) * w, y = y0 - clamp(data[i]) * span;
        i === 0 ? ctx.moveTo(x, y) : ctx.lineTo(x, y);
      }
    };
    if (this.mode === "lissajous") {
      const size = Math.min(w, h) * 0.45;
      ctx.beginPath();
      for (let i = 0; i < n; i++) {
        const x = w / 2 + clamp(L[i]) * size, y = h / 2 - clamp(R[i]) * size;
        i === 0 ? ctx.moveTo(x, y) : ctx.lineTo(x, y);
      }
      this.stroke(css("Scope"));
    } else if (this.mode === "stereo") {
      plot(L, h / 4, h / 4.4);
      this.stroke(css("Scope"));
      plot(R, (3 * h) / 4, h / 4.4);
      this.stroke(css("Scope_2"));
    } else {
      const mix = (this.mix ??= new Float32Array(n));
      for (let i = 0; i < n; i++) mix[i] = (L[i] + R[i]) / 2;
      plot(mix, h / 2, h / 2.2);
      this.stroke(css("Scope"));
    }
  }

  // The bars' colours: each channel's own, a lighter one for its peaks and a faint one for a meter's track, and the
  // ticks' and names'. All opaque, so what is drawn every frame looks the same under the wash at any frame rate.
  palette() {
    const keys = ["PaneBackground", "Foreground", "Scope", "Scope_2"].map(css), key = keys.join();
    if (this.paletteKey === key) return this.paletteCache;
    const [bg, fg, left, right] = keys.map(parseColour), mix = (a, b, t) => cssColour(blend(a, b, t));
    const channel = (c) => ({ bar: mix(c, c, 0), peak: mix(bg, c, 0.55), track: mix(bg, c, 0.12) });
    this.paletteKey = key;
    return (this.paletteCache = {
      bg: mix(bg, bg, 0), tick: mix(bg, fg, 0.3), label: mix(bg, fg, 0.45), ch: [channel(left), channel(right)],
      font: `9px ${getComputedStyle(this.canvas).fontFamily}`,
    });
  }

  // Native's spectrum panel (scope_window.cpp DrawSpectrumAnalysis) under a level meter per channel: each channel's
  // spectrum (spectrum.js), the left above the centre and the right below it, a bar a bucket with a pixel either side,
  // and a mark at each bucket's peak while it stands above its bar; 100 Hz, 1 kHz and 10 kHz ticked and named along
  // the foot. The meters' strip is cleared whole each paint, as native's meters are, so a meter leaves no fading
  // copies. dt: ms since the paint before.
  drawBars(L, R, dt, rate) {
    const { ctx, w, h } = this;
    const snap = (y) => Math.round(y * this.dpr) / this.dpr;   // to the screen's pixels, so a bar moves a pixel at a time
    const buckets = bucketsFor(w);
    const { bars, peaks } = (this.spectrum ??= new Spectrum()).update(L, R, buckets, rate, dt);
    const p = this.palette();
    const step = Math.max(2, Math.floor(w / buckets)), margin = step < 4 ? 0 : 1, barW = step - margin * 2;
    const x0 = Math.floor((w - step * buckets) / 2), span = step * buckets;
    const meterH = Math.min(20, Math.round(h * 0.12));
    const centre = Math.round(meterH + (h - meterH) / 2), scale = (h - meterH) / 2 - 3;
    // the ticks and their names
    const hi = Math.min(20000, rate / 2), xOf = (f) => Math.round(x0 + ((buckets * Math.log(f / 30)) / Math.log(hi / 30)) * step);
    ctx.font = p.font;
    ctx.textBaseline = "bottom";
    for (const [f, name] of [[100, "100"], [1000, "1k"], [10000, "10k"]]) {
      if (f >= hi) continue;
      ctx.fillStyle = p.tick;
      ctx.fillRect(xOf(f), h - 4, 1, 4);
      ctx.fillStyle = p.label;
      ctx.fillText(name, xOf(f) + 3, h - 1);
    }
    // the bars, then their peaks
    for (let ch = 0; ch < 2; ch++) {
      const c = p.ch[ch], up = ch === 0, b = up ? centre - 1 : centre + 1;
      ctx.fillStyle = c.bar;
      for (let k = 0; k < buckets; k++) {
        const s = Math.max(1, snap(bars[ch][k] * scale));
        ctx.fillRect(x0 + k * step + margin, up ? b - s : b, barW, s);
      }
      ctx.fillStyle = c.peak;
      for (let k = 0; k < buckets; k++) {
        const s = snap(peaks[ch][k] * scale);
        if (s > snap(bars[ch][k] * scale) + 1) ctx.fillRect(x0 + k * step + margin, up ? b - s : b + s - 1, barW, 1);
      }
    }
    // the meters: each channel's RMS over its newest WINDOW frames, in dB over 60, moving by the bars' rules, a lit
    // segment a step and the peak's segment lit while it stands above them
    ctx.fillStyle = p.bg;
    ctx.fillRect(0, 0, w, meterH);
    if (meterH < 8) return;
    const m = (this.meters ??= { bars: new Float32Array(2), peaks: new Float32Array(2), ages: new Float64Array(2) });
    const pad = 3, row = Math.floor((meterH - pad * 2 - 2) / 2), SEG = 4, segs = Math.floor((span + 2) / (SEG + 2));
    [L, R].forEach((data, ch) => {
      let sum = 0;
      for (let i = data.length - WINDOW; i < data.length; i++) sum += data[i] * data[i];
      follow(m.bars, m.peaks, m.ages, ch, Math.max(0, Math.min(1, (20 * Math.log10(Math.sqrt(sum / WINDOW) || 1e-9) + 60) / 60)), dt, 60);
      const c = p.ch[ch], y = pad + ch * (row + 2), lit = Math.round(m.bars[ch] * segs), peak = Math.round(m.peaks[ch] * segs) - 1;
      for (let s = 0; s < segs; s++) {
        ctx.fillStyle = s < lit || (s === peak && s >= lit) ? c.bar : c.track;
        ctx.fillRect(x0 + s * (SEG + 2), y, SEG, row);
      }
    });
  }
}
