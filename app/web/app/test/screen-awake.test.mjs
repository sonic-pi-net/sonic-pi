// SPDX-License-Identifier: AGPL-3.0-or-later
// Keeping a phone's screen on while there is sound to lose (app/src/screen-awake.js).
import test from "node:test";
import assert from "node:assert/strict";
import { createScreenAwake } from "../src/screen-awake.js";

const settled = () => new Promise((r) => setImmediate(r));

/** A page and its browser's wake lock: `locks` are those given, `answer` replaces how the next are answered. */
function page() {
  const shown = [], locks = [];
  const doc = { hidden: false, addEventListener: (type, fn) => { if (type === "visibilitychange") shown.push(fn); } };
  const give = async () => {
    const lock = { released: false, ended: [], addEventListener: (_, fn) => lock.ended.push(fn),
      release: async () => { if (lock.released) return; lock.released = true; for (const fn of lock.ended) fn(); } };
    locks.push(lock);
    return lock;
  };
  const p = { doc, locks, asked: 0, answer: give, give, wakeLock: { request: (kind) => { assert.equal(kind, "screen"); p.asked++; return p.answer(); } },
    held: () => locks.filter((l) => !l.released).length,
    hide: async () => { doc.hidden = true; for (const l of locks) await l.release(); for (const fn of shown) fn(); await settled(); },   // the browser lets go of it itself
    show: async () => { doc.hidden = false; for (const fn of shown) fn(); await settled(); } };
  return p;
}

test("the screen is kept on while wanted, asked for once, and let go after", async () => {
  const p = page(), keep = createScreenAwake(p);
  keep(false); await settled();
  assert.equal(p.asked, 0);
  keep(true); keep(true); await settled(); keep(true); await settled();
  assert.deepEqual([p.asked, p.held()], [1, 1]);
  keep(false); await settled();
  assert.equal(p.held(), 0);
});

test("no longer wanted before the browser has answered, it is let go as it comes", async () => {
  const p = page(), keep = createScreenAwake(p);
  keep(true); keep(false); await settled();
  assert.deepEqual([p.asked, p.held()], [1, 0]);
});

test("the browser lets go as the page is hidden: asked for again once it shows, if still wanted", async () => {
  const p = page(), keep = createScreenAwake(p);
  keep(true); await settled();
  await p.hide(); keep(true); await settled();
  assert.deepEqual([p.asked, p.held()], [1, 0], "never asked for while hidden: it would be refused");
  await p.show();
  assert.deepEqual([p.asked, p.held()], [2, 1]);
  await p.hide(); keep(false); await p.show();
  assert.equal(p.asked, 2);
});

test("refused (Low Power Mode), it isn't asked for over and over, but is the next time it is wanted", async () => {
  const p = page(), refused = [], keep = createScreenAwake({ ...p, wakeLock: p.wakeLock, refused: (e) => refused.push(e.name) });
  p.answer = async () => { throw Object.assign(new Error("no"), { name: "NotAllowedError" }); };
  keep(true); await settled(); keep(true); await settled();
  assert.deepEqual([p.asked, refused], [1, ["NotAllowedError"]]);
  p.answer = p.give;
  keep(false); keep(true); await settled();
  assert.deepEqual([p.asked, p.held()], [2, 1]);
});

test("a browser with no wake lock is left alone", () => {
  const keep = createScreenAwake({ doc: page().doc, wakeLock: undefined });
  keep(true); keep(false);
});
