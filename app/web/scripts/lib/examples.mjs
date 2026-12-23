// SPDX-License-Identifier: AGPL-3.0-or-later
// The site's examples. Those that are its own have their code in site/data/example-cards.json. A track is one of Sonic
// Pi's own pieces, named there by its file in etc/examples and read from it, so there is one copy of it: the one the
// desktop app, load_example and the site all play. Its title and blurb are its card's (etc/examples/cards.json), or
// its file's name.
import fs from "node:fs";
import path from "node:path";

/** The site's data with every track read in: { own, wide, sets: [{ title, examples: [{ key, title, blurb, code }] }] }. `web` is app/web. */
export function siteExamples(web) {
  const pieces = path.join(web, "../../etc/examples"), cards = JSON.parse(fs.readFileSync(path.join(pieces, "cards.json"), "utf8"));
  const site = JSON.parse(fs.readFileSync(path.join(web, "site/data/example-cards.json"), "utf8"));
  const piece = (key) => {
    const dir = fs.readdirSync(pieces).find((d) => fs.existsSync(path.join(pieces, d, `${key}.rb`)));
    if (!dir) throw new Error(`example-cards.json: no ${key}.rb in etc/examples`);
    const title = key.split("_").map((w) => w[0].toUpperCase() + w.slice(1)).join(" ");
    return { key, title, ...cards[key], code: fs.readFileSync(path.join(pieces, dir, `${key}.rb`), "utf8") };
  };
  return { ...site, sets: site.sets.map((s) => ({ ...s, examples: s.examples.map((e) => (typeof e === "string" ? piece(e) : e)) })) };
}
