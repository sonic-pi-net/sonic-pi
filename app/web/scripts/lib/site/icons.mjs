// SPDX-License-Identifier: AGPL-3.0-or-later
// Tabler's icons (@tabler/icons), the set the app draws its own from, inline so they take the theme's ink: the outline
// ones, and with set="filled" the solid ones (Sonic Pi's heart).
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { paths as appPaths, has as appHas, solid as appSolid } from "../../../app/src/icons.js";

const TABLER = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../../../node_modules/@tabler/icons/icons");
// The site's own drawings (site/icons), each the inside of a 24 by 24 svg, taken before Tabler's of the same name. They
// are drawn in the shape of the site's boxes: straight lines, square ends, and the top right and bottom left corners cut.
const OWN = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../../../site/icons");

// class: tb-icon for a list's icon, dl-mark for a row's action, dl-glyph for a mark that means something.
// label: what the icon says, for one that is not decoration. set: outline, or filled (painted, with no line).
export function icon(name, { class: cls = "tb-icon", label, set = "outline" } = {}) {
  const filled = path.join(OWN, `${name}.solid.svg`);   // set="filled": the site's own solid drawing, when it has one
  const solid = fs.existsSync(filled) ? fs.readFileSync(filled, "utf8").trim() : appHas(name) ? appSolid(name) : null;   // or the app's (icons.js SOLID)
  if (set === "filled" && solid) return `<svg class="${cls}"${label ? ` role="img" aria-label="${label}"` : ' aria-hidden="true"'} viewBox="0 0 24 24" fill="currentColor" fill-rule="evenodd" stroke-width="2" stroke-miterlimit="2">${solid}</svg>`;
  // the site's own drawing, or the one the app draws too (its drawing, not a second copy). A filled drawing beside it
  // (name.solid.svg) is drawn as well, hidden: a row shows it in place of the line one while the pointer is over it
  // (landing.css)
  const own = path.join(OWN, `${name}.svg`);
  const line = set !== "outline" ? null : fs.existsSync(own) ? fs.readFileSync(own, "utf8").trim() : appHas(name) ? appPaths(name) : null;
  if (line) {
    const says = label ? ` role="img" aria-label="${label}"` : ' aria-hidden="true"';
    return `<svg class="${cls}"${says} viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="butt" stroke-linejoin="miter" stroke-miterlimit="2">${solid ? `<g class="ic-line">${line}</g><g class="ic-solid" display="none" fill="currentColor" fill-rule="evenodd" stroke="none">${solid}</g>` : line}</svg>`;
  }
  const f = path.join(TABLER, set, `${name}.svg`);
  if (!fs.existsSync(f)) throw new Error(`no Tabler icon ${set}/${name}`);
  const inner = fs.readFileSync(f, "utf8").replace(/<svg[^>]*>|<\/svg>/g, "").replace(/<path stroke="none" d="M0 0h24v24H0z" fill="none" \/>\s*/, "").trim();
  const says = label ? ` role="img" aria-label="${label}"` : "";
  const hidden = label ? "" : ' aria-hidden="true"';
  const paint = set === "filled" ? 'fill="currentColor"' : 'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"';
  // one of Tabler's with a filled drawing of the site's beside it (a brand's mark): drawn hidden too, for the pointer
  const both = set === "outline" && solid ? `<g class="ic-line">${inner}</g><g class="ic-solid" display="none" fill="currentColor" fill-rule="evenodd" stroke="none">${solid}</g>` : inner;
  return `<svg class="${cls}"${says} viewBox="0 0 24 24" ${paint}${hidden}>${both}</svg>`;
}
