// SPDX-License-Identifier: AGPL-3.0-or-later
// The site's pages follow the colour theme their reader chose (app/src/theme.js): a colour in the site's styles is a
// CSS variable named for its role (--HighlightedBackground, --Foreground ...), which the theme sets. A colour with a
// hue written into the styles is one no theme can change, so a pink icon stays pink on a green page. Each of the few
// that are meant is listed here with why; any other fails.
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

const read = (path) => readFileSync(new URL(path, import.meta.url), "utf8");

/** Every colour with a hue that `css` writes out itself, as "selector: colour". A `var(--name, fallback)`'s fallback
    is not one (the theme sets the variable), nor is a grey, black or white (a shadow, a panel). */
export function fixedColours(css) {
  const found = [];
  const plain = css.replace(/\/\*[\s\S]*?\*\//g, "");
  for (const [, selector, body] of plain.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
    let own = body, before;
    do { before = own; own = own.replace(/var\(\s*--[\w-]+\s*,[^()]*\)/g, "var()"); } while (own !== before);
    for (const [colour] of own.matchAll(/#[0-9a-f]{3,8}\b|rgba?\([^()]*\)|hsla?\([^()]*\)/gi)) {
      if (hued(colour)) found.push(`${selector.trim().replace(/\s+/g, " ")}: ${colour}`);
    }
  }
  return found;
}

function hued(colour) {
  if (/^hsl/i.test(colour)) return parseFloat(colour.split(",")[1] ?? colour.split(/\s+/)[1]) > 0;
  let rgb;
  if (colour.startsWith("#")) {
    let h = colour.slice(1);
    if (h.length <= 4) h = [...h].map((c) => c + c).join("");
    rgb = [0, 2, 4].map((i) => parseInt(h.slice(i, i + 2), 16));
  } else {
    rgb = colour.slice(colour.indexOf("(") + 1).split(/[\s,/]+/).slice(0, 3).map(Number);
  }
  return !(rgb[0] === rgb[1] && rgb[1] === rgb[2]);
}

test("a colour with a hue is found, and a theme variable's fallback, a grey and a shadow are not", () => {
  const css = `
    /* a comment with #ff2d92 in it */
    .icon { color: #ff2d92; }
    .glow { filter: drop-shadow(0 0 30px rgba(255, 45, 146, 0.6)); }
    @media (hover: hover) { .a:hover { border-color: #0af; } }
    .themed { color: var(--HighlightedBackground, #ff1493); background: color-mix(in srgb, var(--WindowBackground, #000) 55%, transparent); }
    .panel { background: #fff; box-shadow: 0 2px 6px rgba(0, 0, 0, 0.1); border: 1px solid #5a5a5a; }
    .hsl { color: hsl(120, 80%, 50%); outline-color: hsl(0, 0%, 40%); }`;
  assert.deepEqual(fixedColours(css), [".icon: #ff2d92", ".glow: rgba(255, 45, 146, 0.6)", ".a:hover: #0af", ".hsl: hsl(120, 80%, 50%)"]);
});

test("the site's styles take their colours from the theme, but for the few listed", () => {
  const MEANT = {
    "../../site/css/landing.css": [
      // the plugin's own licence screen has this heart in this pink whatever the theme (app/src/style.css .licence-mark)
      ".site-heart: #ff2d92",
      ".site-heart: rgba(255, 45, 146, 0.6)",
      // the forum's screenshot, lit in the forum's own green
      "a:has(> #in_thread_img): rgba(0, 255, 0, 0.67)",
    ],
    "../src/site.css": [],
  };
  for (const [path, meant] of Object.entries(MEANT)) {
    const css = read(path);
    assert.ok(css.replace(/\/\*[\s\S]*?\*\//g, "").match(/\{/g).length > 150, `${path} was read: it has rules`);
    assert.ok(/var\(--HighlightedBackground\)/.test(css), `${path} names the theme's accent`);
    assert.deepEqual(fixedColours(css).sort(), [...meant].sort(), `${path}: a colour the theme cannot change`);
  }
});
