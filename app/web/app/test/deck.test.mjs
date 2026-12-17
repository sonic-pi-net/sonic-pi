// SPDX-License-Identifier: AGPL-3.0-or-later
// ui/deck.js: card.most, the number of runs a card can have sounding at once. Each key press on the plugin page's pluck
// is a run with its own reverb, which rings for 11 beats. Without a limit, sweeping the keys used every audio bus and the
// card showed an error (17 December 2026).
import { test } from "node:test";
import assert from "node:assert/strict";
import { createDeck } from "../src/ui/deck.js";

const bench = (most) => {
  const stopped = [];
  let job = 0;
  const deck = createDeck({ play: async () => ++job, stopRun: (j, fade) => stopped.push([j, fade]) });
  const card = { el: {}, key: "k", code: () => "play 60", most, setError() {}, setBooting() {}, setPlaying() {}, detach() {} };
  deck.add(card);
  return { deck, card, stopped };
};

test("past card.most runs, the deck fades out the oldest and no longer owns it", async () => {
  const { deck, card, stopped } = bench(3);
  for (let i = 0; i < 5; i++) await card.onRun();
  assert.deepEqual(stopped.map(([j]) => j), [1, 2]);
  assert.ok(stopped.every(([, fade]) => fade > 0), "faded, not cut");
  assert.deepEqual([1, 2, 3, 4, 5].map(deck.owns), [false, false, true, true, true]);
  deck.stop();
  assert.deepEqual(stopped.map(([j]) => j), [1, 2, 3, 4, 5], "Stop stops the rest, each once");
});

test("without card.most, a card keeps every run until Stop", async () => {
  const { card, stopped } = bench(undefined);
  for (let i = 0; i < 40; i++) await card.onRun();
  assert.deepEqual(stopped, []);
});
