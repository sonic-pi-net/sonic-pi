// SPDX-License-Identifier: AGPL-3.0-or-later
// Two pictures of a scale or a chord from music theory, drawn from its intervals (the completion data's
// scaleIntervals, chordIntervals): the pitch-class clock and the step pattern. The completion list draws the clock as a
// scale's or chord's badge, and its docs lead with the clock, the step pattern beside it and the keyboard under them
// (completion/cm.js detailFor; Sam, 13 Dec 2026: "clock as focus, and keyboard matching our new style"). And a note's
// three: written on the grand staff, its frequency and a wave as long as its period, its place on a piano's 88 keys,
// which the note list's docs show (Sam, same day, "perfect").

import { G_CLEF, F_CLEF, NOTEHEAD, SHARP, FLAT } from "./bravura.js";

const SVG = "http://www.w3.org/2000/svg";
const svg = (tag, attrs = {}, cls) => {
  const e = document.createElementNS(SVG, tag);
  for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
  if (cls) e.setAttribute("class", cls);
  return e;
};
const pitchClasses = (intervals) => [...new Set(intervals.map((i) => ((i % 12) + 12) % 12))].sort((a, b) => a - b);
const fix = (v) => +v.toFixed(2);

// A scale's or chord's notes named as music writes them (Sam, 13 Dec 2026, "are you sure they're all accurate": named
// all in sharps or all in flats, D harmonic minor's B♭ had been an A♯, C augmented's G♯ an A♭).
// A scale: each note a letter of its own, climbing from the tonic's, so a seven-note scale is one letter a degree (D
// harmonic minor D E F G A B♭ C♯, G♯ harmonic minor's seventh F𝄪); one of fewer notes skips letters (C minor
// pentatonic C E♭ F G B♭), one of more repeats as few as it must; the chromatic scale in plain sharps from a natural
// or sharp tonic, in plain flats from a flat one (C C♯ D …, E♭ E F G♭ …). Of the spellings
// that leaves, the one whose notes are the plainer intervals over the tonic (a minor third, not an augmented second:
// C minor pentatonic's E♭, not D♯), then the one with the fewest and smallest accidentals, then the one not mixing
// sharps and flats, then sharps.
// A chord: each note the letter of its degree over the root by its semitones, a third two letters up, a fifth four, a
// seventh six, a ninth one…: an augmented fifth (8) a sharpened fifth, not a flat sixth; a diminished seventh's 9 its
// double-flat seventh, a sixth chord's its sixth. The tonic as the code spells it (:cs4 C♯, :db4 D♭); given as a
// number, whichever of its two names leaves the fewer accidentals (D♭ major, C♯ minor). Notes between the semitones
// (a makam's) have no letter name here: null.
const LETTERS = "CDEFGAB", NATURAL = [0, 2, 4, 5, 7, 9, 11], MARKS = { [-2]: "𝄫", [-1]: "♭", 0: "", 1: "♯", 2: "𝄪" };
const accidental = (letter, pc) => { const a = (((pc - NATURAL[letter % 7]) % 12) + 12) % 12; return a > 6 ? a - 12 : a; };
const noteName = (letter, acc) => LETTERS[letter % 7] + MARKS[acc];
const RARE = new Set(["E♯", "B♯", "F♭", "C♭"]);   // written only where a key needs them
// a spelling's cost: its accidentals, a double one more, a rare one half more, half for each it mixes in of the other
// kind, and a hundredth a flat, so that of two spellings as good, the sharps
const cost = (names, accs) => {
  let c = 0, sharps = 0, flats = 0;
  accs.forEach((a, i) => { c += Math.abs(a) + (Math.abs(a) === 2 ? 1 : 0) + (RARE.has(names[i]) ? 0.5 : 0); if (a > 0) sharps++; if (a < 0) flats++; });
  return c + 0.5 * Math.min(sharps, flats) + 0.01 * flats;
};
// a chord tone's degree over its root, in letters, by its semitones over it (0 to 24), and where a chord's name says
// otherwise
const CHORD_DEGREE = [0, 1, 1, 2, 2, 3, 4, 4, 4, 5, 6, 6, 7, 8, 8, 8, 9, 10, 10, 11, 12, 12, 13, 13, 14];
const CHORD_DEGREE_BY_NAME = { dim7: { 9: 6 }, diminished7: { 9: 6 }, "7-10": { 15: 9 } };
// the plain intervals over a tonic, by letters up from it: a second's minor and major, … a fourth's perfect and
// augmented, a fifth's diminished and perfect (the tritone either way) …
const PLAIN = [[0], [1, 2], [3, 4], [5, 6], [6, 7], [8, 9], [10, 11]];
const pcOf = (t) => (((NATURAL[t.letter] + t.acc) % 12) + 12) % 12;
const SHARP_NAMES = ["C", "C♯", "D", "D♯", "E", "F", "F♯", "G", "G♯", "A", "A♯", "B"];
const FLAT_NAMES = ["C", "D♭", "D", "E♭", "E", "F", "G♭", "G", "A♭", "A", "B♭", "B"];
function scaleSpelling(pcs, tonic) {
  const from = pcOf(tonic);
  if (pcs.length === 12) {
    const names = tonic.acc < 0 ? FLAT_NAMES : SHARP_NAMES;
    return { cost: Math.abs(tonic.acc), byPc: new Map(pcs.map((p) => [p, p === 0 ? noteName(tonic.letter, tonic.acc) : names[(from + p) % 12]])) };
  }
  let best = null;
  // each note the last one's letter or one further up, within the octave's seven. A repeated letter costs 10 in a
  // seven-note scale, one letter a degree (but where that takes three double sharps, as B enigmatic's E𝄪 F𝄪 G𝄪,
  // a repeat reads better); in any other 2, as a blues scale's two notes on F or on G are written. A
  // note that is not a plain interval over the tonic costs 1.6, more than an accidental and a rare one together
  // (E♭ hex phrygian's C♭, not B).
  const repeat = pcs.length === 7 ? 10 : 2;
  const walk = (i, last, letters, accs, extra) => {
    if (best && extra >= best.cost) return;
    if (i === pcs.length) {
      const names = letters.map((l, k) => noteName(l, accs[k])), c = extra + cost(names, accs);
      if (!best || c < best.cost) best = { cost: c, names };
      return;
    }
    for (let d = last; d <= 6; d++) {
      const l = tonic.letter + d, a = accidental(l, (from + pcs[i]) % 12);
      if (Math.abs(a) <= 2) walk(i + 1, d, [...letters, l], [...accs, a], extra + (d === last ? repeat : 0) + (PLAIN[d].includes(pcs[i]) ? 0 : 1.6));
    }
  };
  walk(1, 0, [tonic.letter], [tonic.acc], 0);
  return best && { cost: best.cost, byPc: new Map(pcs.map((p, i) => [p, best.names[i]])) };
}
function chordSpelling(intervals, tonic, chord) {
  const from = pcOf(tonic), over = CHORD_DEGREE_BY_NAME[chord] ?? {}, byPc = new Map(), names = [], accs = [];
  for (const i of intervals) {
    const d = over[i] ?? CHORD_DEGREE[i];
    if (d == null) return null;
    const l = tonic.letter + d, a = accidental(l, (from + i) % 12);
    if (Math.abs(a) > 2) return null;
    const name = noteName(l, a), pc = ((i % 12) + 12) % 12;
    if (!byPc.has(pc)) byPc.set(pc, name);
    names.push(name); accs.push(a);
  }
  return { cost: cost(names, accs), byPc };
}
/** The names of a scale's or chord's notes, one for each of its pitch classes low to high (as the clock places them),
 * from the tonic `tonic` (a MIDI note) spelled as `name` gives it (":cs4"); `chord` the chord's name, for a chord.
 * Null for notes between the semitones. */
export function spellNotes(intervals, tonic, { name = null, chord = null } = {}) {
  if (intervals.some((i) => i !== Math.round(i))) return null;
  const pcs = pitchClasses(intervals), t = ((tonic % 12) + 12) % 12;
  const m = /^:?([a-g])([sb]?)-?\d*$/i.exec(name ?? ""), given = m && { letter: LETTERS.indexOf(m[1].toUpperCase()), acc: { s: 1, b: -1 }[m[2].toLowerCase()] ?? 0 };
  const tonics = given && pcOf(given) === t ? [given] : NATURAL.includes(t) ? [{ letter: NATURAL.indexOf(t), acc: 0 }]
    : [{ letter: NATURAL.indexOf(t - 1), acc: 1 }, { letter: NATURAL.indexOf((t + 1) % 12), acc: -1 }];
  let best = null;
  for (const tn of tonics) {
    const r = chord != null ? chordSpelling(intervals, tn, chord) : scaleSpelling(pcs, tn);
    if (r && (!best || r.cost < best.cost)) best = r;
  }
  return best && pcs.map((p) => best.byPc.get(p));
}

/** The pitch-class clock (the chromatic circle): the twelve notes of an octave round a clock face, the tonic at the top,
 * the notes of the scale or chord joined into a shape, so each has a shape of its own: a major triad and a minor one
 * are mirror images, a diminished seventh a square. Fewer than three notes make no shape: a chord of one ('1') or two
 * ('5') is drawn as a clock's hands, from the centre to each of its notes, a fifth's two hands closing a wedge. Without
 * `tonic` it is the badge: the shape and its places, no names. With it, each of its notes is named outside the face.
 * Drawn in currentColor; the stylesheet colours it. */
export function pitchClock(intervals, { size = 20, tonic = null, name = null, chord = null } = {}) {
  const named = tonic != null, room = named ? 30 : size * 0.08;   // named: room outside the face for a name 13px high
  const r = size / 2 - room, round = (p, rr) => [fix(rr * Math.sin((p * Math.PI) / 6)), fix(-rr * Math.cos((p * Math.PI) / 6))];
  const on = pitchClasses(intervals), names = named ? spellNotes(intervals, tonic, { name, chord }) : null;
  const face = svg("svg", { viewBox: `${-size / 2} ${-size / 2} ${size} ${size}`, "aria-hidden": "true" }, `sp-clock${named ? " sp-clock-named" : ""}`);
  const corners = on.map((p) => round(p, r));
  face.append(svg("polygon", { points: (on.length < 3 ? [[0, 0], ...corners] : corners).map((c) => c.join(",")).join(" ") }, "sp-clock-shape"));
  // the places: the tonic's the largest, the notes' smaller, the rest of the twelve a speck (half widths: named 4.5, 3
  // and 1.5px; the badge's in its 20 units, 1.6, 1.1 and 0.55)
  const [tonicDot, noteDot, restDot] = named ? [4.5, 3, 1.5] : [1.6, 1.1, 0.55].map((d) => (d * size) / 20);
  for (let p = 0; p < 12; p++) {
    const [x, y] = round(p, r), lit = on.includes(p), d = p === 0 ? tonicDot : lit ? noteDot : restDot;
    face.append(svg("rect", { x: fix(x - d), y: fix(y - d), width: fix(2 * d), height: fix(2 * d) }, `sp-clock-place${lit ? " lit" : ""}${p === 0 ? " tonic" : ""}`));
    if (names && lit) {
      const [lx, ly] = round(p, r + 17), label = svg("text", { x: lx, y: ly, "text-anchor": "middle", "dominant-baseline": "central" }, `sp-clock-name${p === 0 ? " tonic" : ""}`);
      label.textContent = names[on.indexOf(p)];
      face.append(label);
    }
  }
  // a makam's notes between the semitones: each placed where it falls, between the twelve
  for (const p of on) if (p !== Math.round(p)) {
    const [x, y] = round(p, r);
    face.append(svg("rect", { x: fix(x - noteDot), y: fix(y - noteDot), width: fix(2 * noteDot), height: fix(2 * noteDot) }, "sp-clock-place lit"));
  }
  return face;
}

/** The step pattern: the scale or chord climbed from its tonic, one tile a note, each as high as its distance from the
 * tonic, so a half step, a whole step and a leap are seen as the risers between them; under each tile but the first, the
 * semitones it climbs, or for a scale with notes between the semitones (a makam's) the commas, 53 to an octave, as
 * makam theory counts them (a whole tone 9). Tiles in the keyboard's style (style.css .sp-key): the tonic solid, the rest tinted. */
export function stepPattern(intervals, { width = 200, height = 120 } = {}) {
  const notes = [...new Set(intervals)].sort((a, b) => a - b), top = Math.max(12, notes[notes.length - 1]);
  const commas = notes.some((n) => n !== Math.round(n)), size = (step) => String(commas ? Math.round((step * 53) / 12) : step);
  // tiles no wider than a key and a half, so a chord's three are a stair and not three blocks; the tonic's a fifth of
  // the height, so the climb starts from a tile and not a sliver
  const under = 18, gap = 3, cut = 6, w = Math.min(30, (width - gap * (notes.length - 1)) / notes.length), floor = height - under;
  const stair = svg("svg", { viewBox: `0 0 ${width} ${height}`, "aria-hidden": "true" }, "sp-steps");
  notes.forEach((n, i) => {
    const x = i * (w + gap), h = floor * (0.2 + 0.8 * (n / top)), y = floor - h;
    stair.append(svg("polygon", { points: [[x, y], [x + w, y], [x + w, floor], [x + cut, floor], [x, floor - cut]].map(([a, b]) => `${fix(a)},${fix(b)}`).join(" ") }, `sp-step${n % 12 === 0 ? " tonic" : ""}`));
    if (i) {
      const label = svg("text", { x: fix(x + w / 2), y: floor + under / 2 + 1, "text-anchor": "middle", "dominant-baseline": "central" }, "sp-step-size");
      label.textContent = size(n - notes[i - 1]);
      stair.append(label);
    }
  });
  return stair;
}

// A glyph of Bravura's (ui/bravura.js) placed with its origin at x, y, a staff space `space` px
const glyph = (g, x, y, space, cls) => svg("path", { d: g.d, transform: `translate(${fix(x)} ${fix(y)}) scale(${space})` }, cls);

/** The note named `name` (Sonic Pi's: "e2", "cs4", "bb3", "cb3") written on the grand staff: the treble staff for
 * middle C and up, the bass staff below it, ledger lines out to it, its sharp or flat as its name spells it, so C♭3 is
 * on C3's line with a flat. A note further out than two ledger lines past C6 or below C2 is written an octave or more
 * nearer, with 8va, 15ma over it (or 8vb, 15mb under it) as printed music marks it. Null for a name it cannot read. */
export function grandStaff(name, { width = 300, space = 7 } = {}) {
  const m = /^([a-g])([sb]?)(-?\d+)$/.exec(name);
  if (!m) return null;
  const g = space, step0 = "cdefgab".indexOf(m[1]) + 7 * Number(m[3]), treble = step0 >= 28;   // a staff position: C0 0, C4 28
  // octaves written nearer: on the treble staff to two ledger lines over it (C6), on the bass to two under it (C2)
  let shift = 0;
  if (treble) while (step0 - 7 * shift > 42 && shift < 3) shift++;
  else while (step0 + 7 * shift < 14 && shift < 3) shift++;
  const step = treble ? step0 - 7 * shift : step0 + 7 * shift;
  // room over the staves for two ledger lines and an 8va over them; under, for two, and an 8vb only when there is one
  const lines = { top: 4.5 * g }, height = lines.top + 12 * g + (shift && !treble ? 4.5 : 2.5) * g;
  const bottom = treble ? lines.top + 4 * g : lines.top + 12 * g, base = treble ? 30 : 18;   // the staff's bottom line: E4, G2
  const at = (s) => bottom - ((s - base) * g) / 2;
  const out = svg("svg", { viewBox: `0 0 ${width} ${height}`, "aria-hidden": "true" }, "sp-staff");
  for (const b of [lines.top + 4 * g, lines.top + 12 * g]) for (let i = 0; i < 5; i++) out.append(svg("line", { x1: 0, x2: width, y1: b - i * g, y2: b - i * g }, "sp-staff-line"));
  out.append(svg("line", { x1: 0, x2: 0, y1: lines.top, y2: lines.top + 12 * g }, "sp-staff-line"));   // the system's line, joining the two
  out.append(glyph(G_CLEF, g * 0.6, lines.top + 3 * g, g, "sp-staff-clef"), glyph(F_CLEF, g * 0.6, lines.top + 9 * g, g, "sp-staff-clef"));   // on G4's line, on F3's
  const x = width * 0.58, head = NOTEHEAD.box.x2 * g, y = at(step), ledger = (s) => out.append(svg("line", { x1: fix(x - g * 0.45), x2: fix(x + head + g * 0.45), y1: fix(at(s)), y2: fix(at(s)) }, "sp-staff-line sp-staff-ledger"));
  if (treble) { for (let s = 28; s >= step; s -= 2) ledger(s); for (let s = 40; s <= step; s += 2) ledger(s); }
  else { for (let s = 16; s >= step; s -= 2) ledger(s); }
  const acc = m[2] === "s" ? SHARP : m[2] === "b" ? FLAT : null;
  if (acc) out.append(glyph(acc, x - g * 0.3 - acc.box.x2 * g, y, g, "sp-staff-note"));
  out.append(glyph(NOTEHEAD, x, y, g, "sp-staff-note"));
  if (shift) {
    // the sign starts where the note does, clear of its sharp or flat, as printed music writes it
    const mark = treble ? svg("text", { x: fix(x), y: fix(Math.min(y, lines.top) - 0.9 * g) }, "sp-staff-ottava")
      : svg("text", { x: fix(x), y: fix(Math.max(y, lines.top + 12 * g) + 0.9 * g), "dominant-baseline": "hanging" }, "sp-staff-ottava");
    mark.textContent = `${[8, 15, 22][shift - 1]}${treble ? (shift === 1 ? "va" : "ma") : (shift === 1 ? "vb" : "mb")}`;
    out.append(mark);
  }
  return out;
}

/** A note's frequency (A4 440 Hz, equal temperament, as Sonic Pi's midi_to_hz) and a wave as long as its period: each
 * octave up halves it, so E2's is about two and a half across the width and E5's twelve. */
export function frequencyWave(note, { width = 300, height = 24 } = {}) {
  const box = document.createElement("div");
  box.className = "sp-hz";
  const hz = 440 * 2 ** ((note - 69) / 12), says = document.createElement("div");
  says.className = "sp-hz-says";
  const num = document.createElement("b");
  num.textContent = hz.toFixed(2);
  says.append(num, " Hz");
  const period = Math.max(6, 40 * 2 ** ((60 - note) / 12));   // at least 6px: a high note's wave a dense band, not noise
  let d = `M0 ${height / 2}`;
  for (let x = 1; x <= width; x++) d += ` L${x} ${fix(height / 2 - (height / 2 - 3) * Math.sin((2 * Math.PI * x) / period))}`;
  const wave = svg("svg", { viewBox: `0 0 ${width} ${height}`, preserveAspectRatio: "none", "aria-hidden": "true" }, "sp-hz-wave");
  wave.append(svg("path", { d }));
  box.append(says, wave);
  return box;
}

/** A piano's 88 keys, A0 to C8, each C named under it and the note lit: where it is in the whole range. */
export function pianoRange(note, { width = 300, height = 16 } = {}) {
  const kw = width / 88, out = svg("svg", { viewBox: `0 0 ${width} ${height + 15}`, "aria-hidden": "true" }, "sp-range");
  for (let k = 21; k <= 108; k++) {
    const i = k - 21, black = [1, 3, 6, 8, 10].includes(k % 12);
    out.append(svg("rect", { x: fix(i * kw), y: 0, width: fix(kw - 0.6), height: black ? fix(height * 0.6) : height }, `sp-range-key${black ? " black" : ""}${k === note ? " lit" : ""}`));
    if (k % 12 === 0 && k < 108) {
      const c = svg("text", { x: fix(i * kw), y: height + 12 }, "sp-range-c");
      c.textContent = `C${k / 12 - 1}`;
      out.append(c);
    }
  }
  return out;
}
