// SPDX-License-Identifier: AGPL-3.0-or-later
// Native's Levels meter (app/gui/visualizer/scope_window.cpp, DrawLevels): a row of lit cells per channel following the
// mix's peak, with 0 dBFS at WALL of the run. Past that line the bar goes on in the hot accent by how far the mix going
// into the main limiter is over full scale, which is what the limiter takes off: the mixer copies its limiter's input to
// a scope slot of its own (PRE_LIMITER_TAP, etc/synthdefs/designs/supercollider/mixer.scd). So the hot colour means
// the limiter is working, never just loud. The level is the theme's second scope colour.
//
// stepLevels is the meter's timing, apart from any page so it can be checked: a peak rises at once and falls at
// FALL_DB_PER_S, as does the overdrive.

export const FLOOR_DB = -60;
export const WALL = 0.78;            // where 0 dBFS sits along the run; past it, the overdrive
export const OVER_MOST_DB = 12;      // the overdrive that fills the run past the wall
export const PRE_LIMITER_TAP = 31;   // mixer.scd's pre_limiter_scope_num
const FALL_DB_PER_S = 26;
const SNAP_DB = 0.5;                 // the last half-dB over the floor, shut: a sliver would stay lit
const OVER_LEAST_DB = 0.3;
const MOST_STEP_MS = 200;            // a step after a long gap moves as far as one after 200 ms

export const toDb = (v) => (v <= 1e-5 ? FLOOR_DB : Math.max(FLOOR_DB, 20 * Math.log10(v)));

/** Where a level sits along the run, 0 to WALL: -60 to -18 dB in the first 45% of it, the top 18 dB (where level
    decisions are made) in the rest. */
export function dbToFrac(db) {
  db = Math.min(0, Math.max(FLOOR_DB, db));
  if (db <= -18) return WALL * 0.45 * (db - FLOOR_DB) / (-18 - FLOOR_DB);
  return WALL * (0.45 + 0.55 * (db + 18) / 18);
}

/** dbToFrac the other way: the level at a place along the run, 0 to WALL. */
export function fracToDb(frac) {
  const f = Math.min(1, Math.max(0, frac / WALL));
  return f <= 0.45 ? FLOOR_DB + (f / 0.45) * (-18 - FLOOR_DB) : -18 + ((f - 0.45) / 0.55) * 18;
}

/** Volume's fader is on the meter's own scale: where along its travel (0 to 1, 1 the meter's 0 dB) a volume (a gain,
    0 to 1) sits, and the volume at a place. At the very start of its travel the volume is nothing. */
export const faderAt = (gain) => dbToFrac(toDb(gain)) / WALL;
export const gainAt = (place) => (place <= 0 ? 0 : 10 ** (fracToDb(Math.min(1, place) * WALL) / 20));

export const newLevels = () => ({ peak: [FLOOR_DB, FLOOR_DB], over: 0, overNow: 0, overHeard: false });

/** The loudest sample of each channel of a window (getDeviceScope's or getTap's shape), or null for none. */
export function windowPeaks(win) {
  if (!win?.interleaved || !win.channels) return null;
  const { interleaved: s, channels: n } = win, out = new Array(n).fill(0);
  for (let i = 0; i < s.length; i++) { const a = Math.abs(s[i]); if (a > out[i % n]) out[i % n] = a; }
  return out;
}

/**
 * One step of the meter.
 * @param st the meter, from newLevels
 * @param out the output's newest peak per channel, or null when no new sound has come (the bar falls)
 * @param pre the limiter's input's newest peak, or null when no new window of it has come (it holds its last)
 * @param ms time since the last step
 * @param ceilingDb where the limiter holds the output, as the output's window has it: 0, less what Volume takes off
 *   after the limiter (the output is read after Volume)
 * @returns whether anything is lit
 */
export function stepLevels(st, out, pre, ms, ceilingDb = 0) {
  const fall = (FALL_DB_PER_S * Math.min(MOST_STEP_MS, Math.max(0, ms))) / 1000;
  let heard = false;
  for (let ch = 0; ch < 2; ch++) {
    const now = out ? toDb(out[Math.min(ch, out.length - 1)]) : FLOOR_DB;
    if (now > FLOOR_DB + 0.5) heard = true;
    let p = Math.max(FLOOR_DB, st.peak[ch] - fall);
    if (now > p) p = now;
    st.peak[ch] = p < FLOOR_DB + SNAP_DB ? FLOOR_DB : p;
  }
  if (pre != null) { st.overNow = Math.min(OVER_MOST_DB, Math.max(0, toDb(Math.max(...pre)))); st.overHeard = true; }
  if (st.overHeard) {
    st.over = Math.max(heard ? st.overNow : 0, st.over - fall);
    // the limiter cutting holds the output at the ceiling: once the level has fallen away from it, nothing is cut
    if (Math.max(...st.peak) < ceilingDb - 1 || st.over < OVER_LEAST_DB) st.over = 0;
  }
  return st.peak[0] > FLOOR_DB || st.peak[1] > FLOOR_DB || st.over > 0;
}

/**
 * The meter on a canvas, sized by its CSS box: two rows of cells, as native's, with Volume's fader on it. The fader
 * stands where the output can reach at most (the limiter's ceiling, less what Volume takes off), so the level's cells
 * end at it; the cells just short of it light in the hot colour by how hard the limiter is cutting, the last of them
 * whenever it cuts at all. A cell not lit is a faint neutral, in every theme. The fader is taller than the rows, top
 * to bottom of the box.
 * @param colours { level, hot, off, fader } as CSS colours
 * @param fader where the fader is along its travel, 0 to 1 (faderAt)
 * @param look the cells' width and the gap between them, how strong an unlit cell is, and whether the fader is drawn:
 *   the narrow page's toggle for the strip has the meter in small, without it (main.js metroMeter)
 */
export function drawLevels(canvas, st, { level, hot, off, fader: faderColour }, fader = 1, { cellW = 3, cellGap = 1.5, offAlpha = 0.18, faderBar = true } = {}) {
  const dpr = globalThis.devicePixelRatio || 1, w = canvas.clientWidth, h = canvas.clientHeight;
  if (!w || !h) return;
  // the rows short of the box's top and bottom, for the fader to stand taller; without it, the whole height
  const edge = faderBar ? Math.round(h * 0.16) : 0, rows = h - 2 * edge, gap = Math.max(1, Math.round(rows * 0.2)), barH = (rows - gap) / 2;
  const cells = Math.max(1, Math.floor((w + cellGap) / (cellW + cellGap)));
  // The fader's travel is the whole run, and Volume full is its far end. The output never passes the fader, so the
  // overdrive is shown under it: the cells up to the fader turn hot, further back the harder the limiter works (as
  // many as the overdrive had past 0 dB when the run ended at WALL). The last cell short of the fader is hot whenever
  // the limiter cuts at all (OVER_LEAST_DB): a run of few cells, the toggle's, would show a light cut with none.
  const ceiling = Math.min(1, Math.max(0, fader)), hotFrom = st.over > 0 ? ceiling - Math.min(1, st.over / OVER_MOST_DB) * (1 - WALL) : Infinity;
  const lastIn = Math.floor(ceiling * cells - 0.5);
  // each cell: hot, lit, unlit, or unlit past the fader. Drawn only when a cell, the box or a colour has changed: a
  // level falls through a cell over several frames, and the meter drew every one of them the same (14 Dec 2026)
  let looks = "";
  for (let ch = 0; ch < 2; ch++) {
    const lit = Math.min(ceiling, dbToFrac(st.peak[ch]) / WALL);
    for (let i = 0; i < cells; i++) {
      const frac = (i + 0.5) / cells, past = frac > ceiling, isHot = !past && (frac > hotFrom || (st.over > 0 && i === lastIn)), on = isHot || (!past && st.peak[ch] > FLOOR_DB && frac <= lit);
      looks += on ? (isHot ? "h" : "l") : past ? "p" : "o";
    }
  }
  const drawn = [w, h, dpr, cellW, cellGap, offAlpha, faderBar, ceiling, level, hot, off, faderColour, looks].join();
  if (canvas.sp_drawn === drawn) return;
  canvas.sp_drawn = drawn;
  if (canvas.width !== Math.round(w * dpr) || canvas.height !== Math.round(h * dpr)) { canvas.width = Math.round(w * dpr); canvas.height = Math.round(h * dpr); }
  const ctx = canvas.getContext("2d");
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  ctx.clearRect(0, 0, w, h);
  for (let ch = 0; ch < 2; ch++) {
    const top = edge + ch * (barH + gap);
    for (let i = 0; i < cells; i++) {
      const look = looks[ch * cells + i];
      ctx.fillStyle = look === "h" ? hot : look === "l" ? level : off;
      ctx.globalAlpha = look === "h" || look === "l" ? 1 : look === "p" ? (offAlpha * 0.08) / 0.18 : offAlpha;   // past the fader, its travel still to go: fainter (0.08 in the strip)
      ctx.fillRect(i * (cellW + cellGap), top, cellW, barH);
    }
  }
  ctx.globalAlpha = 1;
  if (!faderBar) return;
  ctx.fillStyle = faderColour;
  ctx.fillRect(Math.min(w - 4, Math.max(0, ceiling * w - 4)), 0, 4, h);   // its right edge on the level it sets: at full, the run's end
}
