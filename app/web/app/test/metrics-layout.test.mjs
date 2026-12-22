// SPDX-License-Identifier: AGPL-3.0-or-later
// The Debug pane's metrics cards in columns (metrics-layout.js): heights as WebKit draws them.
import { test } from "node:test";
import assert from "node:assert/strict";
import { columnsOf, layoutOf } from "../src/metrics-layout.js";

const PLUGIN = { "OSC Out": 90, "OSC In": 90, "Engine Scheduler": 128, "Engine": 147, "Ring Buffer Level": 78, "Audio": 109, "Clock": 109, "Buffers & SynthDefs": 90 };
const WEB = { "OSC Out": 90, "OSC In": 109, "Engine Scheduler": 128, "Engine": 147, "Ring Buffer Level": 97, "AudioWorklet": 109, "Audio": 109, "Clock": 109, "Buffers & SynthDefs": 90 };
const lay = (cards, n) => columnsOf(Object.entries(cards).map(([title, height]) => ({ title, height })), n, 6).map((col) => col.map((c) => c.title));

test("the plugin's cards in four columns: each with the one it belongs with", () => {
  assert.deepEqual(lay(PLUGIN, 4), [["OSC Out", "OSC In"], ["Engine Scheduler", "Buffers & SynthDefs"], ["Engine", "Ring Buffer Level"], ["Audio", "Clock"]]);
});

test("the web's, which has AudioWorklet too, in four columns", () => {
  assert.deepEqual(lay(WEB, 4), [["OSC Out", "OSC In", "Buffers & SynthDefs"], ["Engine Scheduler", "Clock"], ["Engine", "Ring Buffer Level"], ["Audio", "AudioWorklet"]]);
});

test("the web's in five, as on a 1440px window: no taller than 224px, so none of it needs scrolling to", () => {
  assert.deepEqual(lay(WEB, 5), [["OSC Out", "OSC In"], ["Engine Scheduler", "Buffers & SynthDefs"], ["Engine"], ["Ring Buffer Level", "Audio"], ["AudioWorklet", "Clock"]]);
});

test("every card is laid out once, OSC Out first, no column empty, at every number of columns up to one a card", () => {
  for (const cards of [PLUGIN, WEB]) for (let n = 1; n < Object.keys(cards).length; n++) {
    const cols = lay(cards, n);
    assert.equal(cols.length, n);
    assert.ok(cols.every((c) => c.length > 0));
    assert.deepEqual(cols.flat().sort(), Object.keys(cards).sort());
    assert.equal(cols[0][0], "OSC Out");
  }
});

test("more columns than cards: one card each", () => {
  assert.equal(lay(PLUGIN, 12).length, 8);
});

test("a card this file does not name goes last, and is not lost", () => {
  assert.equal(lay({ "Something New": 50, ...PLUGIN }, 4).flat().at(-1), "Something New");
});

const laid = (cards, most) => layoutOf(Object.entries(cards).map(([title, height]) => ({ title, height })), most, 6).map((col) => col.map((c) => c.title));

test("the fewest columns that need no scrolling, however many there is room for: the plugin's four, the web's five", () => {
  for (const most of [4, 5, 6, 7]) assert.deepEqual(laid(PLUGIN, most), lay(PLUGIN, 4));
  for (const most of [5, 6, 7, 8]) assert.deepEqual(laid(WEB, most), lay(WEB, 5));
});

test("where every number of columns would scroll, as many as there is room for", () => {
  assert.deepEqual(laid(PLUGIN, 3), lay(PLUGIN, 3));
  assert.deepEqual(laid(WEB, 4), lay(WEB, 4));
});

test("with room for every card side by side, one row", () => {
  assert.deepEqual(laid(PLUGIN, 8), [["OSC Out"], ["OSC In"], ["Engine Scheduler"], ["Engine"], ["Ring Buffer Level"], ["Audio"], ["Clock"], ["Buffers & SynthDefs"]]);
  assert.deepEqual(laid(WEB, 10), [["OSC Out"], ["OSC In"], ["Engine Scheduler"], ["Engine"], ["Ring Buffer Level"], ["Audio"], ["AudioWorklet"], ["Clock"], ["Buffers & SynthDefs"]]);
});
