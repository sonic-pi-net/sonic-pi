// SPDX-License-Identifier: AGPL-3.0-or-later
// The interface has a few sizes, named in app/src/shared.css and explained in app/src/ui/STYLE.md. A bar or a control
// given a height of its own in pixels is how the app came to have six heights of control on one page. The parts moved
// over to the named sizes are listed here; any of them given a height in pixels fails.
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

const read = (path) => readFileSync(new URL(path, import.meta.url), "utf8");

/** Every height in pixels that `css` gives one of `parts`, as "selector: declaration". A part is matched as the last
    thing a selector names (its own box, not something inside it), its ::before with it but
    not its ::after (a mark drawn on it). Nought is not a size, nor is a named size with a little added. */
export function ownHeights(css, parts) {
  const found = [];
  const plain = css.replace(/\/\*[\s\S]*?\*\//g, "");
  for (const [, selector, body] of plain.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
    const subject = selector.trim().replace(/\s+/g, " ");
    const named = parts.some((part) => new RegExp(`${part.replace(/[.#]/g, "\\$&")}(?![\\w-])[^\\s>+~]*(?=\\s*(,|\\)|$))`).test(subject));
    if (!named || /::after$/.test(subject)) continue;
    for (const [declaration] of body.matchAll(/(?<![\w-])(min-|max-)?height:\s*[^;]*/g)) {
      if (!declaration.includes("var(--") && /(?<![\w.-])(?!0px)[\d.]+px/.test(declaration)) found.push(`${subject}: ${declaration.trim()}`);
    }
  }
  return found;
}

test("a height in pixels is found on a part, and a named size, nought and a height inside it are not", () => {
  const css = `
    /* .bar { height: 9px; } */
    .bar { min-height: 41px; }
    .bar { min-height: var(--bar-h); line-height: 20px; }
    .bar .inner { height: 12px; }
    .bar-other { height: 12px; }
    .bar::before { height: 24px; }
    .bar::after { height: 2px; }
    .bar { min-height: calc(var(--bar-h) + 2px); }
    :is(.other, .bar) { height: 30px; }
    @media (max-width: 760px) { #x > .bar:hover { height: 22px; min-height: 0; } }`;
  assert.deepEqual(ownHeights(css, [".bar"]), [".bar: min-height: 41px", ".bar::before: height: 24px", ":is(.other, .bar): height: 30px", "#x > .bar:hover: height: 22px"]);
});

const PARTS = [
  ".second-bar", "#toolbar", "#editor-foot", ".link-bar", ".pane-head",
  ".buffer-tab", ".set-chip", ".jam-toggle", ".metro-toggle", ".sp-edit-btn", ".icon-btn", ".lk-more",
];

test("the parts moved over to the style guide's sizes have no heights of their own", () => {
  const css = read("../src/style.css") + read("../src/shared.css") + read("../src/ui/second-bar.css");
  for (const part of PARTS) assert.ok(css.includes(part), `${part} is no longer in the styles: take it off the list`);
  assert.deepEqual(ownHeights(css, PARTS), []);
});

test("every size the guide names is set, at the size it says", () => {
  const css = read("../src/shared.css");
  const rows = [...read("../src/ui/STYLE.md").matchAll(/^\| `(--[\w-]+)` \| (\d+px) \|/gm)];
  assert.ok(rows.length >= 6, "the guide's table was not read");
  for (const [, name, size] of rows) assert.ok(css.includes(`${name}: ${size};`), `${name} is not ${size} in shared.css`);
});
