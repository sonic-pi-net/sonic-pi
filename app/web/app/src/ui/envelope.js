// SPDX-License-Identifier: AGPL-3.0-or-later
// Draws a synth's amplitude envelope from its compiled synthdef, using the opt values the card sends. Synths build
// their envelopes differently: most use core.clj shaped-adsr with env_curve as the shape, bass_foundation uses linear
// stages, organ_tonewheel sine stages, piano and tech_saws pass env_curve as a curve value, rhodey frees the synth
// with a plain ADSR while longer envelopes keep sounding under it, and an sc808 drum has a single decay. So we don't
// assume ADSR: we read the levels, times and shapes from the synthdef's EnvGen and compute each shape with EnvGen's
// formulas.
const SVG = "http://www.w3.org/2000/svg";
const ENV_OPTS = /^(attack|decay|sustain|release)$/;
// SuperCollider operator numbers (the special index of BinaryOpUGen and UnaryOpUGen) that envelope inputs use
const BINARY = { 0: "+", 1: "-", 2: "*", 4: "/", 6: "==", 7: "!=", 8: "<", 9: ">", 10: "<=", 11: ">=", 12: "min", 13: "max" };
const UNARY = { 0: "neg", 5: "abs" };

// Convert a UGen input to an expression: a number, a control name, or [op, …args]. Throws on any other UGen (Rand,
// in kalimba's fixed envelope), since its value doesn't come from the opts.
function expr(def, [u, k], controls) {
  if (u === -1) return def.constants[k];
  const g = def.ugens[u];
  if (/^(Audio|Trig|Lag)?Control$/.test(g.cls)) {
    const at = g.special + k, named = def.names.find(([, i]) => i === at);
    if (!named) throw new Error(`control ${at} has no name`);
    controls[named[0]] = def.values[at];
    return named[0];
  }
  const args = g.inputs.map((x) => expr(def, x, controls));
  if (g.cls === "BinaryOpUGen" && BINARY[g.special]) return [BINARY[g.special], ...args];
  if (g.cls === "UnaryOpUGen" && UNARY[g.special]) return [UNARY[g.special], ...args];
  if (g.cls === "MulAdd") return ["+", ["*", args[0], args[1]], args[2]];
  if (g.cls === "Select" || g.cls === "Clip") return [g.cls.toLowerCase(), ...args];
  throw new Error(`${g.cls} in an envelope`);
}

/**
 * Find the EnvGen that the envelope opts control in a parsed synthdef (runtime.js parseSynthdef), or return null.
 * Only EnvGens with a stage time from attack, decay, sustain or release count. We prefer one that frees the synth
 * (doneAction 2) and uses the opts unchanged as times (rhodey frees with the first of five; the others scale decay),
 * then any that frees the synth, then the first (a bell frees on silence, and the opts set its loudest partial's
 * times). With a `prefix` it is the envelope those opts control instead ("cutoff_": cutoff_attack, cutoff_decay, …).
 * `opts` is the set of opt names the synth documents: a time control not in it doesn't count (sc808_clap's
 * decay control is for its click).
 * Returns { from, stages: [[level, time, shape, curve]], controls: { name: synthdef default } }.
 */
export function envelopeOf(def, opts = null, prefix = "") {
  const found = [];
  for (const g of def.ugens) {
    if (g.cls !== "EnvGen") continue;
    // EnvGen inputs: gate, levelScale, levelBias, timeScale, doneAction, then the Env: initial level, number of
    // stages, release node, loop node, and four inputs per stage (level, time, shape, curve)
    const fixed = (i) => (g.inputs[i][0] === -1 ? def.constants[g.inputs[i][1]] : NaN);
    if (fixed(0) !== 1 || fixed(7) !== -99 || fixed(8) !== -99) continue;   // skip gated, sustained or looping envelopes
    const controls = {};
    let from, stages = [];
    try {
      from = expr(def, g.inputs[5], controls);
      for (let i = 9; i + 3 < g.inputs.length; i += 4) stages.push([0, 1, 2, 3].map((j) => expr(def, g.inputs[i + j], controls)));
    } catch { continue; }
    const opted = (t) => (typeof t === "string" && t.startsWith(prefix) && ENV_OPTS.test(t.slice(prefix.length)) && (!opts || opts.has(t))) || (Array.isArray(t) && t.slice(1).some(opted));
    if (!stages.some((s) => opted(s[1]))) continue;
    found.push({ frees: fixed(4) === 2, plain: stages.every((s) => !Array.isArray(s[1])), env: { from, stages, controls } });
  }
  return (found.find((f) => f.frees && f.plain) ?? found.find((f) => f.frees) ?? found[0])?.env ?? null;
}

/** Evaluate an expression, reading each control with `get` (times in seconds). */
export function evaluate(x, get) {
  if (typeof x === "number") return x;
  if (typeof x === "string") return get(x);
  const [op, ...a] = x, v = a.map((y) => evaluate(y, get));
  switch (op) {
    case "+": return v[0] + v[1];
    case "-": return v[0] - v[1];
    case "*": return v[0] * v[1];
    case "/": return v[1] === 0 ? 0 : v[0] / v[1];
    case "==": return v[0] === v[1] ? 1 : 0;
    case "!=": return v[0] !== v[1] ? 1 : 0;
    case "<": return v[0] < v[1] ? 1 : 0;
    case ">": return v[0] > v[1] ? 1 : 0;
    case "<=": return v[0] <= v[1] ? 1 : 0;
    case ">=": return v[0] >= v[1] ? 1 : 0;
    case "min": return Math.min(v[0], v[1]);
    case "max": return Math.max(v[0], v[1]);
    case "neg": return -v[0];
    case "abs": return Math.abs(v[0]);
    case "clip": return Math.min(v[2], Math.max(v[1], v[0]));
    case "select": return v[1 + Math.max(0, Math.min(v.length - 2, Math.trunc(v[0])))];   // Select.kr(which, [a, b, …])
    default: throw new Error(`no ${op}`);
  }
}

const signedRoot = (x, n) => Math.sign(x) * Math.abs(x) ** (1 / n);
// As Clockwork's EnvGen does (SuperSonic LFUGens.cpp sc_exp_safe): an exponential stage from or to 0 uses ±1e-4
// (-80 dB) instead, with the sign of the other end
const expSafe = (x, other) => (x === 0 ? (other < 0 ? -1e-4 : 1e-4) : x);

/** The level at fraction x (0…1) through a stage from a to b with the given shape and curve, computed as SuperSonic's
 *  LFUGens.cpp EnvGen_nextSegment and EnvGen_perform do in Clockwork's guest build. */
export function levelAt(a, b, shape, curve, x) {
  switch (shape) {
    case 0: return b;                                    // step: jumps to the end level at the start of the stage
    case 1: return a + (b - a) * x;                      // linear
    case 2: { const s = expSafe(a, b), e = expSafe(b, s); return s * (e / s) ** x; }   // exponential
    case 3: return a + (b - a) * (1 - Math.cos(Math.PI * x)) / 2;                       // sine
    case 4: return b >= a ? a + (b - a) * Math.sin(Math.PI / 2 * x) : b + (a - b) * Math.cos(Math.PI / 2 * x);   // welch
    case 5: return Math.abs(curve) < 0.001 ? a + (b - a) * x : a + (b - a) * (1 - Math.exp(curve * x)) / (1 - Math.exp(curve));   // curve
    case 6: { const y = signedRoot(a, 2) + (signedRoot(b, 2) - signedRoot(a, 2)) * x; return y * Math.abs(y); }   // squared
    case 7: { const y = Math.cbrt(a) + (Math.cbrt(b) - Math.cbrt(a)) * x; return y * y * y; }                    // cubed
    default: return a;                                   // hold (8), and any shape EnvGen doesn't know: stays at a
  }
}

/** Compute the envelope's stages as { t0, t1, a, b, shape, curve }, times in seconds. `value(name, synthdefDefault)`
 *  returns the value the synth is sent for a control (seconds for a time). EnvGen runs a stage shorter than two
 *  samples as one linear sample, so we draw it as a jump. */
export function stagesOf(env, value) {
  const get = (n) => value(n, env.controls[n]);
  const out = [];
  let t = 0, level = evaluate(env.from, get);
  for (const [lv, tm, sh, cv] of env.stages) {
    const b = evaluate(lv, get), dur = Math.max(0, evaluate(tm, get));
    const shape = dur * 48000 < 2 ? 1 : Math.trunc(evaluate(sh, get));
    out.push({ t0: t, t1: t + dur, a: level, b, shape, curve: evaluate(cv, get) });
    t += dur;
    level = shape === 2 ? expSafe(b, expSafe(level, b)) : b;
  }
  return out;
}

/** Points [seconds, level] along the stages, enough to draw each shape smoothly. */
export function pointsOf(stages) {
  const pts = [];
  for (const s of stages) {
    if (s.shape === 0) { pts.push([s.t0, s.a], [s.t0, s.b], [s.t1, s.b]); continue; }
    if (s.shape === 1 || s.t1 === s.t0) { pts.push([s.t0, s.a], [s.t1, s.b]); continue; }
    if (s.shape >= 8) { pts.push([s.t0, s.a], [s.t1, s.a], [s.t1, s.b]); continue; }
    // a stage cut short (upTo) is drawn along the part of its whole shape that is left
    const [whole, part] = s.cut ?? [s, 1];
    for (let i = 0; i <= 48; i++) pts.push([s.t0 + (s.t1 - s.t0) * i / 48, i === 48 ? s.b : levelAt(whole.a, whole.b, whole.shape, whole.curve, part * i / 48)]);
  }
  return pts;
}

/** When the envelope falls silent for good, in seconds: the last moment its level is above -80 dB of its peak, the
 *  level the engine itself takes for nothing (expSafe). Most envelopes reach it as they end, and this is their end.
 *  A drum whose long decay is curved hard (an SC-808 cowbell: 9.5 s, curve -90) is silent in a tenth of that. */
export function audibleEnd(stages) {
  const end = stages.at(-1)?.t1 ?? 0;
  const floor = Math.max(...stages.flatMap((s) => [Math.abs(s.a), Math.abs(s.b)]), 0) * 1.0001e-4;
  if (!(floor > 0)) return end;
  for (let i = stages.length - 1; i >= 0; i--) {
    const s = stages[i];
    if (Math.abs(s.b) > floor) return s.t1;
    if (Math.abs(s.a) <= floor || s.t1 === s.t0) continue;
    let lo = 0, hi = 1;   // above the floor at lo, at or under it at hi
    for (let k = 0; k < 40; k++) { const x = (lo + hi) / 2; if (Math.abs(levelAt(s.a, s.b, s.shape, s.curve, x)) > floor) lo = x; else hi = x; }
    const t = s.t0 + (s.t1 - s.t0) * hi;
    return t > end * 0.98 ? end : t;
  }
  return end;
}
// the stages up to `end`, the one it falls in cut short there
const upTo = (stages, end) => stages.filter((s) => s.t0 < end).map((s) => {
  if (s.t1 <= end) return s;
  const x = (end - s.t0) / (s.t1 - s.t0);
  return { ...s, t1: end, b: levelAt(s.a, s.b, s.shape, s.curve, x), cut: [s, x] };
});
// the names of the controls an expression reads
const controlsIn = (x) => (typeof x === "string" ? [x] : Array.isArray(x) ? x.slice(1).flatMap(controlsIn) : []);

// true when only shapes or curves differ between two stage lists: same count, times and levels
const reshaped = (a, b) => a.length === b.length && a.some((s, i) => s.shape !== b[i].shape || s.curve !== b[i].curve)
  && a.every((s, i) => s.t0 === b[i].t0 && s.t1 === b[i].t1 && s.a === b[i].a && s.b === b[i].b);
// 49 points per stage whatever its shape, so two drawings of the same stages can be interpolated point by point
const samplesOf = (stages) => stages.flatMap((s) => Array.from({ length: 49 }, (_, i) => [s.t0 + (s.t1 - s.t0) * i / 48, i === 0 ? s.a : i === 48 ? s.b : levelAt(s.a, s.b, s.shape, s.curve, i / 48)]));

const secondsText = (t) => `${t < 10 ? +t.toFixed(2) : Math.round(t)} s`;
const beatsText = (b) => `${b < 10 ? +b.toFixed(2) : Math.round(b)} beat${Math.abs(b - 1) < 1e-9 ? "" : "s"}`;

/**
 * The envelope drawing, as wide as its module and hidden until `load()` resolves with the parsed synthdef (runtime.js
 * parseSynthdef). `offered()` returns the synth's opt names (for envelopeOf), `value` is passed to stagesOf, and
 * `beat()` returns the current beat length in seconds, and `follows(name)` says whether a control's time follows the tempo. Call repaint() after a dial changes.
 */
export function envelopeView(load, offered, value, beat, prefix = "", follows = () => true) {
  const root = document.createElement("div");
  root.className = "pg-env";
  root.setAttribute("aria-hidden", "true");   // decorative: the dials carry the values for screen readers
  const svg = document.createElementNS(SVG, "svg");
  svg.setAttribute("viewBox", "0 0 100 40");
  svg.setAttribute("preserveAspectRatio", "none");
  const area = document.createElementNS(SVG, "path"), line = document.createElementNS(SVG, "path"), marks = document.createElementNS(SVG, "path");
  area.setAttribute("class", "pg-env-area"); line.setAttribute("class", "pg-env-line"); marks.setAttribute("class", "pg-env-marks");
  svg.append(marks, area, line);
  const length = document.createElement("span");   // the envelope's length in beats; the caller places it
  length.className = "pg-env-length";
  root.append(svg);
  let env = null, was = null, frame = 0, tempoed = true;
  const draw = (pts, X, Y) => {
    const d = pts.map(([t, v], i) => `${i ? "L" : "M"}${X(t).toFixed(3)} ${Y(v).toFixed(3)}`).join("");
    line.setAttribute("d", d);
    area.setAttribute("d", `${d}L100 38L0 38Z`);
  };
  function repaint() {
    if (!env) return;
    // drawn, and its length given, up to where it falls silent: the rest of a long, hard-curved decay is a flat line
    const whole = stagesOf(env, value), end = audibleEnd(whole);
    const stages = end < (whole.at(-1)?.t1 ?? 0) ? upTo(whole, end) : whole, pts = pointsOf(stages);
    const top = Math.max(1, ...pts.map((p) => p[1]));
    root.hidden = length.hidden = !(end > 0);
    cancelAnimationFrame(frame);
    const from = was;
    was = stages;
    if (root.hidden) return;
    const X = (t) => (t / end) * 100, Y = (v) => 38 - (Math.max(0, v) / top) * 34;
    marks.setAttribute("d", stages.slice(0, -1).filter((s) => s.t1 > 0 && s.t1 < end).map((s) => `M${X(s.t1).toFixed(3)} 2V38`).join(""));
    // in beats where its times follow the tempo, in seconds where they do not (an SC-808 drum's decay)
    length.textContent = tempoed ? beatsText(end / beat()) : secondsText(end);
    // When only a shape changed (env_curve), animate from the old drawing to the new one over 200 ms. Any other
    // change, such as a dial being dragged, redraws at once.
    if (!from || stages !== whole || !reshaped(from, stages) || matchMedia("(prefers-reduced-motion: reduce)").matches) return draw(pts, X, Y);
    const a = samplesOf(from), b = samplesOf(stages), t0 = performance.now();
    const step = (now) => {
      const k = Math.min(1, (now - t0) / 200), e = 1 - (1 - k) ** 3;
      if (k >= 1) return draw(pts, X, Y);
      draw(b.map(([t, v], i) => [t, a[i][1] + (v - a[i][1]) * e]), X, Y);
      frame = requestAnimationFrame(step);
    };
    frame = requestAnimationFrame(step);
  }
  root.hidden = length.hidden = true;
  load().then((def) => { env = def ? envelopeOf(def, offered(), prefix) : null; tempoed = !env || env.stages.flatMap((st) => controlsIn(st[1])).some(follows); repaint(); }, () => {});
  return { root, length, repaint };
}
