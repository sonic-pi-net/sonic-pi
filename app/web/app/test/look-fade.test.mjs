// SPDX-License-Identifier: AGPL-3.0-or-later
// placeLookPatch (app/src/look-fade.js): where the light on a list element goes, in the editor and on a card.
import test from "node:test";
import assert from "node:assert/strict";
import { placeLookPatch } from "../src/look-fade.js";

const px = (v) => Number(v.replace("px", ""));

test("placeLookPatch makes the patch reach past the element's letters on every side, padded so its own letters sit on the element's", () => {
  const box = { left: 200, top: 40, width: 22, height: 22 };   // two characters of Hack at 18px
  const { style } = placeLookPatch({ style: {} }, box);
  const [y, x] = style.padding.split(" ").map(px);
  assert.ok(x >= 2 && y >= 2, `room: ${style.padding}`);
  assert.equal(px(style.left) + x, box.left);
  assert.equal(px(style.top) + y, box.top);
  assert.equal(px(style.width), box.width + 2 * x);
  assert.equal(px(style.height), box.height + 2 * y);
  assert.equal(style.lineHeight, "22px", "its letters on the element's line");
});

test("placeLookPatch leaves out the letter-spacing after the last letter, so the room is the same on both sides, and spaces its own letters the same", () => {
  const box = { left: 200, top: 40, width: 25, height: 22, track: 1.5 };   // two characters and their spacing
  const plain = placeLookPatch({ style: {} }, { ...box, track: 0, width: 22 }).style;
  const { style } = placeLookPatch({ style: {} }, box);
  assert.equal(style.left, plain.left);
  assert.equal(px(style.width), px(plain.width) + 1.5, "the box less the last letter's spacing, the room each side as without spacing");
  assert.equal(style.letterSpacing, "1.5px");
});

test("placeLookPatch's room grows with the letters' line, so a zoomed editor gets as much in proportion", () => {
  const room = (height) => px(placeLookPatch({ style: {} }, { left: 0, top: 0, width: 10, height }).style.padding.split(" ")[1]);
  assert.ok(room(44) >= 2 * room(22) - 1, `${room(22)} at 22px, ${room(44)} at 44px`);
});
