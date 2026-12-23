// SPDX-License-Identifier: AGPL-3.0-or-later
// Finding a look given to a part outside the one file that says how the part looks (bars.test.mjs, cards.test.mjs).
import { readFileSync } from "node:fs";

export const read = (path) => readFileSync(new URL(path, import.meta.url), "utf8");
/** Every stylesheet that is not a part's own. */
export const others = () => ["style.css", "shared.css", "site.css", "ui/pagebar.css", "ui/submenu.css"].map((f) => read(`../src/${f}`)).join("\n") + read("../../site/css/landing.css");

/** The declarations of `props` (a regular expression's source) that `css` gives one of `parts` itself, not what is in
    it, as "selector: declaration"; but for values that `fine` matches. */
export function ownLooks(css, parts, props, fine) {
  const found = [], plain = css.replace(/\/\*[\s\S]*?\*\//g, "");
  for (const [, selector, body] of plain.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
    const subject = selector.trim().replace(/\s+/g, " ");
    const named = subject.replace(/:not\((?:[^()]|\([^()]*\))*\)/g, "");   // what a rule leaves out it says nothing of
    if (!parts.some((part) => new RegExp(`${part.replace(/[.#]/g, "\\$&")}(?![\\w-])[^\\s>+~]*(?=\\s*(,|\\)|$))`).test(named))) continue;
    for (const [declaration, , value] of body.matchAll(new RegExp(`(?<![\\w-])(${props}):\\s*([^;]*)`, "g"))) {
      if (!fine.test(value)) found.push(`${subject}: ${declaration.trim()}`);
    }
  }
  return found;
}
