// SPDX-License-Identifier: AGPL-3.0-or-later
// How a bar looks is said once, in app/src/ui/second-bar.css, for every width (app/src/ui/STYLE.md). A phone's bars
// once kept an old look of their own under a width's @media rule while a wide page's changed (23 Dec 2026).
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

const read = (path) => readFileSync(new URL(path, import.meta.url), "utf8");
const BARS = ["#site-nav", "#site-strip", "#toolbar", "#editor-foot", ".link-bar", ".second-bar", ".bar-frost"];

/** Every colour, frost or line `css` gives a bar itself (not what is in it), as "selector: declaration". Taking a line
    away, and a line that is the bars' own (--bar-line), are not looks. */
export function ownLooks(css) {
  const found = [], plain = css.replace(/\/\*[\s\S]*?\*\//g, "");
  for (const [, selector, body] of plain.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
    const subject = selector.trim().replace(/\s+/g, " ");
    if (!BARS.some((bar) => new RegExp(`${bar.replace(/[.#]/g, "\\$&")}(?![\\w-])[^\\s>+~]*(?=\\s*(,|\\)|$))`).test(subject))) continue;
    for (const [declaration, , value] of body.matchAll(/(?<![\w-])(background[\w-]*|(?:-webkit-)?backdrop-filter|border(?:-(?:top|bottom))?|box-shadow):\s*([^;]*)/g)) {
      if (!/^(none|0|var\(--bar-line\))\s*$/.test(value)) found.push(`${subject}: ${declaration.trim()}`);
    }
  }
  return found;
}

test("a look of its own is found on a bar, and not on what is in it, nor a line taken away", () => {
  assert.deepEqual(ownLooks(`#toolbar { border-top: none; border-bottom: var(--bar-line); }
    #toolbar .x { background: red; }
    @media (max-width: 760px) { body #site-nav { background: white; } #toolbar::before { backdrop-filter: blur(2px); } }`),
  ["body #site-nav: background: white", "#toolbar::before: backdrop-filter: blur(2px)"]);
});

test("no bar has a look of its own outside second-bar.css", () => {
  const css = ["style.css", "shared.css", "site.css", "ui/pagebar.css", "ui/submenu.css"].map((f) => read(`../src/${f}`)).join("\n") + read("../../site/css/landing.css");
  for (const bar of BARS.slice(0, 5)) assert.ok(css.includes(bar), `${bar} is no longer in the styles: take it off the list`);
  assert.deepEqual(ownLooks(css), []);
});

test("second-bar.css says how a bar looks for every width at once", () => {
  const css = read("../src/ui/second-bar.css").replace(/\/\*[\s\S]*?\*\//g, "");
  assert.match(css, /backdrop-filter/);
  assert.doesNotMatch(css, /@media|@container/);
});
