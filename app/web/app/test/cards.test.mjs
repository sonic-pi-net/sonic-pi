// SPDX-License-Identifier: AGPL-3.0-or-later
// How a code card looks is said once, in app/src/ui/card.css, for every page and width. Its code was three sizes, one
// for the site, one for the help panel and one for the panel on a phone, and a change to one left the others (23 Dec 2026).
import test from "node:test";
import assert from "node:assert/strict";
import { others, ownLooks, read } from "./looks.mjs";

const PARTS = [".qs-card", ".qs-card-head", ".qs-card-title", ".qs-card-body", ".qs-card-foot", ".qs-card-action", ".qs-transport", ".qs-scope"];
const cardLooks = (css) => ownLooks(css, PARTS, "background[\\w-]*|border[\\w-]*|box-shadow|color|font[\\w-]*|letter-spacing|--qs-[\\w-]+", /^(none|0|inherit)\b[^,]*$/);
// other things made with a card's parts: a synth's page and its dials, a course's or a way to support's picture and
// words, the quickstart's opening card
const OTHER = /^[^,]*\.(pg-card|course-card|support-card|qs-intro)\b[^,]*?: /;
// where a card may differ, and why
const MAY = [
  /^\[data-stay\] \.qs-card: /,   // the plugin page's: a line round each, on the page's own ground
  /^\.tut-page \.qs-transport: --qs-scope/,   // the tutorial's, zoomed with its words on a wide page: Play and Stop in proportion
  /^#intro \.qs-card-title, #hear \.qs-card-title: /,   // a title in the site's first sections, whose headings have a look of their own to undo
  /:where\(\.button, .*\): font-size: var\(--t-ui\)$/,   // the site's list of what is the body's size
];

test("a look of its own is found on a card's part, and not on what is in it", () => {
  assert.deepEqual(cardLooks(`.docs .qs-card { margin: 1em 0; } .qs-card .x { color: red; }
    #quickstart-pane .qs-card-body { font-size: 15px; } @media (max-width: 760px) { .qs-card { --qs-code-size: 15px; } }`),
  ["#quickstart-pane .qs-card-body: font-size: 15px", ".qs-card: --qs-code-size: 15px"]);
});

test("no code card has a look of its own outside card.css", () => {
  const found = cardLooks(others()).filter((look) => !OTHER.test(look));
  for (const may of MAY) assert.ok(found.some((look) => may.test(look)), `${may} is no longer in the styles: take it off the list`);
  assert.deepEqual(found.filter((look) => !MAY.some((may) => may.test(look))), []);
});

test("a card's code is one size, --t-code, set nowhere else", () => {
  assert.match(read("../src/ui/card.css"), /\.qs-card-body \{[^}]*font-size: var\(--t-code\)/);
  assert.equal([...others().replace(/\/\*[\s\S]*?\*\//g, "").matchAll(/--t-code:/g)].length, 2);   // shared.css: a wide page's and a phone's
});
