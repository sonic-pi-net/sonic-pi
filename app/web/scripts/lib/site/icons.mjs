// SPDX-License-Identifier: AGPL-3.0-or-later
// Tabler's icons (@tabler/icons), the set the app draws its own from, inline so they take the theme's ink: the outline
// ones, and with set="filled" the solid ones (Sonic Pi's heart).
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const TABLER = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../../../node_modules/@tabler/icons/icons");

// class: tb-icon for a list's icon, dl-mark for a row's action, dl-glyph for a mark that means something.
// label: what the icon says, for one that is not decoration. set: outline, or filled (painted, with no line).
export function icon(name, { class: cls = "tb-icon", label, set = "outline" } = {}) {
  const f = path.join(TABLER, set, `${name}.svg`);
  if (!fs.existsSync(f)) throw new Error(`no Tabler icon ${set}/${name}`);
  const inner = fs.readFileSync(f, "utf8").replace(/<svg[^>]*>|<\/svg>/g, "").replace(/<path stroke="none" d="M0 0h24v24H0z" fill="none" \/>\s*/, "").trim();
  const says = label ? ` role="img" aria-label="${label}"` : "";
  const hidden = label ? "" : ' aria-hidden="true"';
  const paint = set === "filled" ? 'fill="currentColor"' : 'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"';
  return `<svg class="${cls}"${says} viewBox="0 0 24 24" ${paint}${hidden}>${inner}</svg>`;
}
