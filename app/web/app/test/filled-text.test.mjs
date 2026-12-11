// SPDX-License-Identifier: AGPL-3.0-or-later
// A filled button's text reads on it under the pointer, in every theme at every hue: the fill changes there, so the
// text that reads on the accent may not read on it (black on an orange that turns purple).
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { parseColour, transform, cssColour, contrastRatio, contrastingText, filledRoles } from "../src/theme.js";

const read = (path) => readFileSync(new URL(path, import.meta.url), "utf8");
const { schemes } = JSON.parse(read("../../web/theme/themes.json"));
const colourOf = (id, hue) => (key) => transform(parseColour(schemes[id].colours[key]), { hue, spread: 0, monochrome: false, invert: false });
const hovered = (id, hue) => { const c = colourOf(id, hue); return filledRoles({ hover: c("HoverButton"), fg: c("WindowForeground") }); };

test("a filled button's text reads at 3:1 or more when hovered, in every theme at every hue", () => {
  let looked = 0;
  for (const id of Object.keys(schemes)) for (let hue = 0; hue < 360; hue++) {
    const { filledHover, filledHoverText } = hovered(id, hue), ratio = contrastRatio(filledHoverText, filledHover);
    assert.ok(ratio >= 3, `${id}, hue ${hue}: ${ratio.toFixed(2)}:1`);
    looked++;
  }
  assert.equal(looked, Object.keys(schemes).length * 360);
});

test("the Light theme turned to orange: black on the button, white on the purple it turns", () => {
  const accent = colourOf("light", 60)("HighlightedBackground");
  assert.equal(cssColour(contrastingText(accent)), "#000000");
  assert.equal(cssColour(hovered("light", 60).filledHoverText), "#ffffff");
});

test("a rule that fills a button with the hovered or the pressed colour gives it that colour's text", () => {
  const rules = [...read("../src/shared.css").replace(/\/\*[\s\S]*?\*\//g, "").matchAll(/([^{}]+)\{([^{}]*)\}/g)];
  for (const [fill, text] of [["filledHover", "filledHoverText"], ["PressedButton", "accentContrastText"]]) {
    const filled = rules.filter(([, , body]) => new RegExp(`background:\\s*var\\(--${fill}\\)`).test(body));
    assert.ok(filled.length > 0, `no rule fills with --${fill}`);
    for (const [, selector, body] of filled) assert.match(body, new RegExp(`(^|[;\\s])color:\\s*var\\(--${text}\\)`), selector.trim());
  }
});
