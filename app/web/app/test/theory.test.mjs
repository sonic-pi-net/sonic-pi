// SPDX-License-Identifier: AGPL-3.0-or-later
// spellNotes (app/src/ui/theory.js): the names the completion docs' pitch-class clock gives a scale's or chord's notes,
// as music writes them (Sam, 13 Dec 2026, "are you sure they're all accurate": named all in sharps or all in flats,
// D harmonic minor's B♭ had been an A♯ and C augmented's G♯ an A♭). Each list is the notes' pitch classes low to high
// from the tonic, as the clock places them.
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { spellNotes } from "../src/ui/theory.js";

const data = JSON.parse(readFileSync(new URL("../../web/data/completion.json", import.meta.url)));
const scale = (name, tonic, spelled) => spellNotes(data.scaleIntervals[name], tonic, { name: spelled })?.join(" ");
const chord = (name, tonic, spelled) => spellNotes(data.chordIntervals[name], tonic, { name: spelled, chord: name })?.join(" ");

test("a seven-note scale is one letter a degree, its accidentals what that takes", () => {
  assert.equal(scale("harmonic_minor", 62), "D E F G A B♭ C♯");
  assert.equal(scale("melodic_minor", 67), "G A B♭ C D E F♯");
  assert.equal(scale("major", 66, ":fs4"), "F♯ G♯ A♯ B C♯ D♯ E♯");
  assert.equal(scale("major", 66, ":gb4"), "G♭ A♭ B♭ C♭ D♭ E♭ F");
  assert.equal(scale("minor", 63, ":eb4"), "E♭ F G♭ A♭ B♭ C♭ D♭");
  assert.equal(scale("harmonic_minor", 68, ":gs4"), "G♯ A♯ B C♯ D♯ E F𝄪");
});

test("every seven-note scale in every key, one letter a degree, but where that takes three double sharps", () => {
  const repeats = [];
  for (const [name, iv] of Object.entries(data.scaleIntervals)) {
    if (iv.some((i) => !Number.isInteger(i)) || new Set(iv.map((i) => i % 12)).size !== 7) continue;
    for (let t = 0; t < 12; t++) if (new Set(spellNotes(iv, 60 + t).map((n) => n[0])).size < 7) repeats.push(`${name} on ${t}`);
  }
  assert.deepEqual(repeats, ["enigmatic on 11", "leading_whole on 11"]);
});

test("the tonic as the code spells it, and given as a number the name with the fewer accidentals", () => {
  assert.equal(scale("major", 61, ":cs4"), "C♯ D♯ E♯ F♯ G♯ A♯ B♯");
  assert.equal(scale("major", 61), "D♭ E♭ F G♭ A♭ B♭ C");
  assert.equal(scale("minor", 61), "C♯ D♯ E F♯ G♯ A B");
});

test("a scale of fewer notes skips letters, keeping the plain intervals over its tonic", () => {
  assert.equal(scale("minor_pentatonic", 60), "C E♭ F G B♭");
  assert.equal(scale("major_pentatonic", 63, ":eb4"), "E♭ F G B♭ C");
  assert.equal(scale("blues_minor", 60), "C E♭ F G♭ G B♭");
  assert.equal(scale("hex_phrygian", 63, ":eb4"), "E♭ F♭ G♭ A♭ C♭ D♭");
});

test("the chromatic scale in plain sharps, or plain flats from a flat tonic", () => {
  assert.equal(scale("chromatic", 60), "C C♯ D D♯ E F F♯ G G♯ A A♯ B");
  assert.equal(scale("chromatic", 63, ":eb4"), "E♭ E F G♭ G A♭ A B♭ B C D♭ D");
});

test("a chord's notes are its degrees over its root", () => {
  assert.equal(chord("augmented", 60), "C E G♯");
  assert.equal(chord("augmented", 64, ":e3"), "E G♯ B♯");
  assert.equal(chord("diminished7", 60), "C E♭ G♭ B𝄫");
  assert.equal(chord("6", 60), "C E G A");
  assert.equal(chord("7-9", 63, ":eb4"), "E♭ F♭ G B♭ D♭");
  assert.equal(chord("7+9", 60), "C D♯ E G B♭");
  assert.equal(chord("11+", 60), "C D E F♯ G B♭");
});

test("a makam's notes fall between the semitones: no letter names", () => {
  assert.equal(scale("yegah", 60), undefined);
  assert.ok(data.scaleIntervals.yegah.some((i) => !Number.isInteger(i)), "the data keeps its steps unrounded");
});
