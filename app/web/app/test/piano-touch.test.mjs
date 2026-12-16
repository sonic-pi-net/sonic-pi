// SPDX-License-Identifier: AGPL-3.0-or-later
// Touches on the on-screen keyboard (ui/piano.js): which keys a finger plays, and that a lift the browser never tells
// of does not leave the keys dead (the plugin page's, on an iPhone, 16 December 2026).
import { test, mock } from "node:test";
import assert from "node:assert/strict";

mock.timers.enable({ apis: ["setTimeout"] });   // a key's .down goes after 150 ms: nothing here waits for it

// as much of a page as the keyboard uses
const listening = () => {
  const on = new Map();
  return {
    addEventListener: (type, fn) => { if (!on.has(type)) on.set(type, new Set()); on.get(type).add(fn); },   // the same one twice is one
    removeEventListener: (type, fn) => on.get(type)?.delete(fn),
    tell: (type, e) => { for (const fn of [...(on.get(type) ?? [])]) fn(e); },
    count: () => [...on.values()].reduce((n, s) => n + s.size, 0),
  };
};
const element = () => ({
  ...listening(), dataset: {}, children: [], className: "",
  style: { setProperty() {} }, classList: { add() {}, remove() {} },
  appendChild(c) { this.children.push(c); },
  contains(c) { return this.children.includes(c); },
  closest(sel) { return sel === ".sp-key" && /\bsp-key\b/.test(this.className) ? this : null; },
});
let under = null;   // the key under the finger
globalThis.document = { createElement: element, elementFromPoint: () => under };
globalThis.window = listening();
const { piano } = await import("../src/ui/piano.js");

function keyboard() {
  const played = [], keys = piano({ from: 60, to: 72, onKey: (n) => played.push(n) });
  const key = (n) => keys.children.find((k) => Number(k.dataset.note) === n);
  const at = (pointerId) => ({ pointerId, button: 0, clientX: 0, clientY: 0, preventDefault() {} });
  return {
    played,
    press: (finger, n) => keys.tell("pointerdown", { ...at(finger), target: key(n) }),
    slide: (finger, n) => { under = key(n); window.tell("pointermove", at(finger)); },
    lift: (finger) => window.tell("pointerup", at(finger)),
  };
}

test("a finger plays the key it presses and each one it slides onto, until it lifts", () => {
  const k = keyboard();
  k.press(1, 60); k.slide(1, 62); k.slide(1, 62); k.slide(1, 64); k.lift(1); k.slide(1, 65);
  assert.deepEqual(k.played, [60, 62, 64]);
  assert.equal(window.count(), 0, "nothing left listening once it has lifted");
});

test("a lift that is never told of does not stop the next touch from playing", () => {
  const k = keyboard();
  k.press(1, 62);   // and no lift
  k.press(2, 62);   // the same key
  k.press(3, 64);   // and another
  assert.deepEqual(k.played, [62, 62, 64]);
  k.lift(3);
  assert.equal(window.count(), 0, "nothing left listening for the lost fingers");
  k.press(4, 65); k.lift(4);
  assert.deepEqual(k.played, [62, 62, 64, 65]);
});

test("a second finger plays, and the keys follow it: the first one's slide and lift are no longer heard", () => {
  const k = keyboard();
  k.press(1, 60); k.press(2, 67);
  k.slide(1, 62); k.lift(1);
  k.slide(2, 69); k.lift(2);
  assert.deepEqual(k.played, [60, 67, 69]);
  assert.equal(window.count(), 0);
});
