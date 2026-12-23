// SPDX-License-Identifier: AGPL-3.0-or-later
// How a bar looks is said once, in app/src/ui/second-bar.css, for every width (app/src/ui/STYLE.md). A phone's bars
// once kept an old look of their own under a width's @media rule while a wide page's changed (23 Dec 2026).
import test from "node:test";
import assert from "node:assert/strict";
import { others, ownLooks, read } from "./looks.mjs";

const BARS = ["#site-nav", "#site-strip", "#toolbar", "#editor-foot", ".link-bar", ".pref-head", ".ic-fold-bar", ".second-bar", ".bar-frost"];

/** Every colour, frost or line `css` gives a bar itself. Taking a line away, and a line that is the bars' own
    (--bar-line), are not looks. */
const barLooks = (css) => ownLooks(css, BARS, "background[\\w-]*|(?:-webkit-)?backdrop-filter|border(?:-(?:top|bottom))?|box-shadow", /^(none|0|var\(--bar-line\))\s*$/);

test("a look of its own is found on a bar, and not on what is in it, nor a line taken away", () => {
  assert.deepEqual(barLooks(`#toolbar { border-top: none; border-bottom: var(--bar-line); }
    #toolbar .x { background: red; }
    @media (max-width: 760px) { body #site-nav { background: white; } #toolbar::before { backdrop-filter: blur(2px); } }`),
  ["body #site-nav: background: white", "#toolbar::before: backdrop-filter: blur(2px)"]);
});

test("no bar has a look of its own outside second-bar.css", () => {
  const css = others();
  for (const bar of BARS.slice(0, 7)) assert.ok(css.includes(bar), `${bar} is no longer in the styles: take it off the list`);
  assert.deepEqual(barLooks(css), []);
});

test("second-bar.css says how a bar looks for every width at once", () => {
  const css = read("../src/ui/second-bar.css").replace(/\/\*[\s\S]*?\*\//g, "");
  assert.match(css, /backdrop-filter/);
  assert.doesNotMatch(css, /@media|@container/);
});
