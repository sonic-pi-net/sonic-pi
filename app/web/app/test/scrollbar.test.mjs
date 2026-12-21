// SPDX-License-Identifier: AGPL-3.0-or-later
// The scrollbar's thumb reads on every ground the page draws a bar over, the dialogs' surface included: the
// schemes' own greys do not (Light's #d3d3d3 on #eaeaea is 1.3:1).
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { parseColour, transform, blend, luma601, contrastRatio, scrollBarRole, whiteOrBlack } from "../src/theme.js";

const { schemes } = JSON.parse(readFileSync(new URL("../../web/theme/themes.json", import.meta.url), "utf8"));

test("the scrollbar's thumb reads at 3:1 on the page's grounds and the dialogs' surface, in every theme at every hue", () => {
  let looked = 0;
  for (const id of Object.keys(schemes)) for (let hue = 0; hue < 360; hue++) {
    const st = { hue, spread: 0, monochrome: false, invert: false };
    const c = (key) => transform(parseColour(schemes[id].colours[key]), st);
    const fg = c("WindowForeground"), pane = c("PaneBackground"), background = c("Background");
    const dark = luma601(pane) < 128;
    const grounds = [
      pane, background,
      blend(pane, fg, dark ? 0.06 : 0.03),   // surface1
      blend(pane, fg, dark ? 0.11 : 0.07),   // surface2
      blend(pane, fg, dark ? 0.18 : 0.11),   // surface3
      blend(pane, c("Foreground"), 0.11),    // the dialogs' --dialog-surface
    ];
    const thumb = scrollBarRole(c("ScrollBar"), whiteOrBlack(pane), grounds);
    for (const ground of grounds) {
      const ratio = contrastRatio(thumb, ground);
      assert.ok(ratio >= 3, `${id}, hue ${hue}: ${ratio.toFixed(2)}:1`);
    }
    looked++;
  }
  assert.equal(looked, Object.keys(schemes).length * 360);
});
