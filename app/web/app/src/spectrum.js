// SPDX-License-Identifier: AGPL-3.0-or-later
// The scope's bars: native's spectrum (app/api/src/audio/audio_processor.cpp CalculateFFT), worked out the same way.
// The newest 4096 frames of each channel through a Hann window and an FFT; each bin's power, amplitude-corrected; the
// bins put in buckets log-spaced from 30 Hz to 20 kHz (or half the sample rate), so every octave is as wide; a
// bucket's power averaged, then in dB over a 70 dB range as 0..1. A bar falls at 60 dB a second, and a peak holds
// half a second, then falls at 45 dB a second, as native's do; a bar rises eased, where native's jumps. Native counts
// its falls in frames, 60 a second; here they are counted in ms, so a display's frame rate does not change them.

export const FRAMES = 4096;
const DB_RANGE = 70, FREQ_MIN = 30, FREQ_MAX = 20000;
const RISE_MS = 20, PEAK_HOLD_MS = 500;
const FLOOR = 1.1754943508222875e-38;   // native's least power (std::numeric_limits<float>::min()): silence's log is finite

/** The ballistics, for a level `v` of 0..1 over `range` dB, `dt` ms on, into bars[i], peaks[i] and ages[i]: the bar
 *  rises to it eased, 63% of the way in RISE_MS, and falls at 60 dB a second; the peak follows the bar up, holds half a
 *  second, then falls at 45 dB a second. The scope's meters move by these too. */
export function follow(bars, peaks, ages, i, v, dt, range) {
  const was = bars[i];
  const bar = (bars[i] = v >= was ? was + (v - was) * (1 - Math.exp(-dt / RISE_MS)) : Math.max(v, was - (60 / range / 1000) * dt));
  if (bar >= peaks[i]) { peaks[i] = bar; ages[i] = 0; return; }
  const age = ages[i], falling = Math.max(0, age + dt - Math.max(age, PEAK_HOLD_MS));
  ages[i] = age + dt;
  if (falling > 0) peaks[i] = Math.max(bar, peaks[i] - (45 / range / 1000) * falling);
}

/** Native's bucket count for a panel `width` px wide: one per 4 px, at least 4, at most 256 (one per 8 bins). */
export const bucketsFor = (width) => Math.max(4, Math.min(FRAMES / 2 / 8, Math.floor(width / 4)));

/** The buckets' edges as FFT bins, buckets + 1 of them (native's GenFreqPartitions). */
export function bucketEdges(buckets, sampleRate) {
  const hi = Math.min(FREQ_MAX, sampleRate / 2), edges = new Uint32Array(buckets + 1);
  let last = 0;
  for (let k = 0; k <= buckets; k++) {
    const f = FREQ_MIN * (hi / FREQ_MIN) ** (k / buckets);
    edges[k] = last = Math.min(Math.max(Math.floor((f * FRAMES) / sampleRate), last + 1), FRAMES / 2);
  }
  return edges;
}

// The FFT's tables: each index's bits reversed, and the turns of the circle it multiplies by
const BITS = Math.log2(FRAMES), REVERSED = new Uint32Array(FRAMES), COS = new Float64Array(FRAMES / 2), SIN = new Float64Array(FRAMES / 2);
for (let i = 0; i < FRAMES; i++) { let r = 0; for (let b = 0; b < BITS; b++) r |= ((i >> b) & 1) << (BITS - 1 - b); REVERSED[i] = r; }
for (let k = 0; k < FRAMES / 2; k++) { COS[k] = Math.cos((2 * Math.PI * k) / FRAMES); SIN[k] = -Math.sin((2 * Math.PI * k) / FRAMES); }
// native's window, and its sum, which a bin's amplitude is corrected by
const WINDOW = Float64Array.from({ length: FRAMES }, (_, i) => 0.5 * (1 - Math.cos((2 * Math.PI * i) / (FRAMES - 1))));
const WINDOW_SUM = WINDOW.reduce((a, b) => a + b, 0);

// An FFT of re + i·im, in place (radix 2)
function fft(re, im) {
  for (let i = 0; i < FRAMES; i++) {
    const j = REVERSED[i];
    if (j > i) { let t = re[i]; re[i] = re[j]; re[j] = t; t = im[i]; im[i] = im[j]; im[j] = t; }
  }
  for (let size = 2; size <= FRAMES; size *= 2) {
    const half = size / 2, step = FRAMES / size;
    for (let start = 0; start < FRAMES; start += size) {
      for (let j = 0; j < half; j++) {
        const a = start + j, b = a + half, c = COS[j * step], s = SIN[j * step];
        const tr = re[b] * c - im[b] * s, ti = re[b] * s + im[b] * c;
        re[b] = re[a] - tr; im[b] = im[a] - ti;
        re[a] += tr; im[a] += ti;
      }
    }
  }
}

export class Spectrum {
  constructor() {
    this.re = new Float64Array(FRAMES);
    this.im = new Float64Array(FRAMES);
    this.power = [new Float64Array(FRAMES / 2), new Float64Array(FRAMES / 2)];
    this.buckets = 0;
  }

  /** One frame: the newest FRAMES frames of each channel, in `buckets` buckets, `dt` ms after the frame before.
   *  The bars and the peaks, each a Float32Array of 0..1 a channel, left then right. */
  update(L, R, buckets, sampleRate, dt) {
    if (buckets !== this.buckets || sampleRate !== this.rate) {
      if (buckets !== this.buckets) {   // a new count starts from rest, as native's does
        this.bars = [new Float32Array(buckets), new Float32Array(buckets)];
        this.peaks = [new Float32Array(buckets), new Float32Array(buckets)];
        this.ages = [new Float64Array(buckets), new Float64Array(buckets)];
      }
      this.buckets = buckets;
      this.rate = sampleRate;
      this.edges = bucketEdges(buckets, sampleRate);
    }
    // Both channels in one FFT: the left as the real part, the right as the imaginary. Each is taken back out by the
    // symmetry a real signal's FFT has: X(k) = (Z(k) + conj Z(N-k)) / 2 for the left, (Z(k) - conj Z(N-k)) / 2i for
    // the right.
    const { re, im, power } = this;
    for (let i = 0; i < FRAMES; i++) { re[i] = L[i] * WINDOW[i]; im[i] = R[i] * WINDOW[i]; }
    fft(re, im);
    const scale = 1 / (WINDOW_SUM * WINDOW_SUM);   // native's (|X|·2 / the window's sum)², with |X|² the split's (… )² / 4
    power[0][0] = power[1][0] = 0;                        // the bin of the signal's offset, not a frequency: left out
    for (let k = 1; k < FRAMES / 2; k++) {
      const n = FRAMES - k, sr = re[k] + re[n], dr = re[k] - re[n], si = im[k] + im[n], di = im[k] - im[n];
      power[0][k] = (sr * sr + di * di) * scale;
      power[1][k] = (si * si + dr * dr) * scale;
    }
    const { edges, bars, peaks, ages } = this;
    for (let ch = 0; ch < 2; ch++) {
      for (let k = 0; k < buckets; k++) {
        const b1 = Math.min(Math.max(edges[k] + 1, edges[k + 1]), FRAMES / 2);
        const b0 = Math.min(edges[k], b1 - 1);
        let sum = 0;
        for (let i = b0; i < b1; i++) sum += power[ch][i];
        const v = Math.min(1, Math.max(0, (10 * Math.log10(Math.max(sum / (b1 - b0), FLOOR)) + DB_RANGE) / DB_RANGE));
        follow(bars[ch], peaks[ch], ages[ch], k, v, dt, DB_RANGE);
      }
    }
    return { bars, peaks };
  }
}
