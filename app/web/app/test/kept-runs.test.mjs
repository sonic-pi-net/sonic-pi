// What a plugin's page, made again when its window opens, takes back of the runs still going in its instance: a
// buffer's run by its group in the process table (src/run-owners.js), a card's by the label its deck gave the run,
// which the instance keeps and says to the new page (src/ui/deck.js). The session's part (each run's group, the
// labels heard) is checked in a browser (scripts/browser-check.mjs), the instance's in app/plugin/test/offline.rs.
import { test } from "node:test";
import assert from "node:assert/strict";
import { createDeck, keptCards, readLabel } from "../src/ui/deck.js";
import { bufferRuns, cardRuns, scopesDue, BUFFER_GROUP, CARDS_GROUP } from "../src/run-owners.js";

const fakeCard = (key, code = "play 60") => {
  const c = { key, job: null, playing: false, errors: [], flashed: [], el: { querySelector: () => ({ textContent: "" }) },
    code: () => code, setError(e) { c.errors.push(e); }, setBooting() {}, clearOutput() {}, setPlaying(on) { c.playing = on; }, flashLines(lines) { c.flashed.push(...lines.keys()); }, setHeld(lines) { c.held = [...lines]; }, detach() {} };
  return c;
};
// An instance, as far as a deck knows one: it numbers the runs, keeps each one's label, and says which are live.
// A page is a set of decks over it; a page made again is new decks over the same instance.
const instance = () => {
  const labels = new Map(), live = new Set(), stopped = [];
  let next = 7;
  const deck = (where) => createDeck({
    play: async (_code, { label }) => { const job = next++; if (label) labels.set(job, readLabel(JSON.stringify(label))); live.add(job); return job; },
    stopRun: (job) => { stopped.push(job); live.delete(job); },
    kept: () => keptCards(labels, [...live]),
  }, null, where);
  return { deck, labels, live, stopped, end: (job) => live.delete(job) };
};

test("a buffer's run is known by its group, a card's by the cards' group", () => {
  const runGroups = [[3, BUFFER_GROUP + 2], [4, CARDS_GROUP], [5, BUFFER_GROUP], [6, 0], [9, 999]];
  assert.deepEqual(bufferRuns(runGroups), [[3, 2], [5, 0]]);
  assert.deepEqual(cardRuns({ runs: [3, 4, 6], runGroups }), [4], "live, and in the cards' group");
});

test("a deck labels each run with its place, its card's key and the card's scope slot", async () => {
  const i = instance(), card = i.deck("examples.html").add(fakeCard("acid"));
  await card.onRun();
  await card.onRun();   // again while playing: both runs are the card's
  assert.deepEqual([...i.labels], [[7, { where: "examples.html", key: "acid", slot: 1 }], [8, { where: "examples.html", key: "acid", slot: 1 }]]);
  assert.deepEqual(keptCards(i.labels, [...i.live]), [{ where: "examples.html", key: "acid", jobs: [7, 8], last: 8, slot: 1 }]);
});

test("the cards the labels name are those with a live run, each with its live runs alone", () => {
  const labels = new Map([[3, { where: "a.html", key: "x", slot: 2 }], [4, { where: "a.html", key: "x", slot: 2 }], [5, { where: "docs", key: "y", slot: 3 }]]);
  assert.deepEqual(keptCards(labels, [9, 4]), [{ where: "a.html", key: "x", jobs: [4], last: 4, slot: 2 }], "run 9 has no label: nobody's");
  assert.deepEqual(keptCards(labels, []), []);
});

test("a deck made again takes a card back as playing once the instance says its run is live: its Stop stops the run, its lines flash", async () => {
  const i = instance();
  await i.deck("examples.html").add(fakeCard("acid")).onRun();
  // the window closed and opened: a new page, new decks, the same instance
  const deck = i.deck("examples.html");
  const other = deck.add(fakeCard("ocean")), card = deck.add(fakeCard("acid"));
  assert.equal(card.playing, true);
  assert.equal(other.playing, false);
  assert.equal(card.job, 7);
  assert.equal(deck.owns(7), true);
  deck.flashLines(7, new Map([[3, "sound"], [1, "sound"]]));
  assert.deepEqual(card.flashed, [2], "the card's own line, less the wrap's, and none of the wrap's");
  deck.setHeld([{ job: 7, line: 3, by: "block" }, { job: 99, line: 4, by: "sound" }]);
  assert.deepEqual(card.held, [[2, "block"]], "the lines it holds are its own run's, less the wrap's");
  card.onStop();
  assert.deepEqual(i.stopped, [7]);
  assert.equal(card.playing, false);
  deck.runs([]);
  assert.equal(card.playing, false, "its run is over: it is not taken back again");
});

test("a card there before the instance has said what runs is taken back when it does", async () => {
  const i = instance();
  await i.deck("examples.html").add(fakeCard("acid")).onRun();
  // the new page's cards are made before its session has heard the labels and the table: nothing is known yet
  const heard = { labels: new Map(), live: [] };
  const deck = createDeck({ play: async () => 99, stopRun() {}, kept: () => keptCards(heard.labels, heard.live) }, null, "examples.html");
  const card = deck.add(fakeCard("acid"));
  deck.runs([]);
  assert.equal(card.playing, false, "no run is known to be the card's");
  heard.labels = i.labels; heard.live = [7];
  deck.runs([7]);
  assert.equal(card.playing, true);
  assert.equal(deck.owns(7), true);
});

test("a card whose run ended while the window was closed stays at rest", async () => {
  const i = instance();
  await i.deck("examples.html").add(fakeCard("acid")).onRun();
  i.end(7);
  const deck = i.deck("examples.html"), card = deck.add(fakeCard("acid"));
  deck.runs([]);
  assert.equal(card.playing, false);
});

test("a card is taken back only in its own place, and only by a deck with nothing playing", async () => {
  const i = instance();
  await i.deck("examples.html").add(fakeCard("snippet-1")).onRun();
  const elsewhere = i.deck("tutorial-02.html"), same = elsewhere.add(fakeCard("snippet-1"));
  elsewhere.runs([7]);
  assert.equal(same.playing, false, "another page's card of the same key");
  const deck = i.deck(() => "examples.html");
  const busy = deck.add(fakeCard("other"));
  await busy.onRun();
  const late = deck.add(fakeCard("snippet-1"));
  deck.runs([7, 8]);
  assert.equal(late.playing, false, "the deck has a card playing: one at a time");
  assert.equal(busy.playing, true);
});

test("the next card played after one is taken back has a scope slot of its own", async () => {
  const i = instance();
  await i.deck("a.html").add(fakeCard("one")).onRun();   // slot 1
  const deck = i.deck("a.html");
  deck.add(fakeCard("one"));
  await deck.add(fakeCard("two")).onRun();
  assert.equal(i.labels.get(8).slot, 2, "not the slot the card taken back is on");
});

test("a label is read with care: it comes back from outside the page", () => {
  assert.deepEqual(readLabel('{"where":"a.html","key":"k","slot":3,"more":1}'), { where: "a.html", key: "k", slot: 3 });
  for (const bad of ["", "x", "7", "null", "[]", '{"key":"k","slot":1}', '{"where":"a","key":"k","slot":99}', '{"where":"a","key":7,"slot":1}', '{"where":"a","key":"k","slot":"1"}']) {
    assert.equal(readLabel(bad), null, bad);
  }
});

test("a deck with no kept hook labels nothing and takes nothing back (the web's: a page made again there has no runs)", async () => {
  const opts = [];
  const deck = createDeck({ play: async (_c, o) => { opts.push(o); return 1; }, stopRun() {} }, null, "examples.html");
  const card = deck.add(fakeCard("acid"));
  await card.onRun();
  deck.runs([1]);
  assert.equal(card.playing, true);
  assert.deepEqual(opts, [{ scopeSlot: 1 }]);
});

test("a card taken back and then stopped, or let go to the editor, is not taken back again while its run fades out", async () => {
  for (const how of ["stop", "release"]) {
    const i = instance();
    await i.deck("examples.html").add(fakeCard("acid")).onRun();
    const labels = i.labels;
    // the run stays live for a moment after its stop (its sounds fade), and for good after the editor takes it
    const deck = createDeck({ play: async () => 99, stopRun() {}, kept: () => keptCards(labels, [7]) }, null, "examples.html");
    const card = deck.add(fakeCard("acid"));
    assert.equal(card.playing, true, how);
    if (how === "stop") card.onStop(); else deck.release(7);
    deck.runs([7]);
    assert.equal(card.playing, false, how);
    deck.detach();
    assert.equal(deck.add(fakeCard("acid")).playing, false, `${how}: nor by its card made again`);
  }
});

test("a loop's scope from before the page waits for the table to say its run is going, and is let go if its run is not", () => {
  const waiting = [{ node: 11, job: 7 }, { node: 12, job: 8 }, { node: 13, job: 7 }];
  assert.deepEqual(scopesDue(waiting, [8]), { due: [{ node: 12, job: 8 }], waiting: [{ node: 11, job: 7 }, { node: 13, job: 7 }] });
  assert.deepEqual(scopesDue(waiting, [7, 8]), { due: waiting, waiting: [] });
  assert.deepEqual(scopesDue([], [7]), { due: [], waiting: [] });
});
