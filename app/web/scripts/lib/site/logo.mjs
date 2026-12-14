// SPDX-License-Identifier: AGPL-3.0-or-later
// Sonic Pi's mark, from native's square logo (app/gui/images/logo-square.svg), in the two forms the pages use:
//
//   punched  the hero's: native's splash treatment, the tile in the accent with the glyphs cut through it; a
//            picture of the name the hero's h1 says in words, so hidden from a screen reader
//   icon     the bar's Home on a phone (build-site.mjs tab): the tile in currentColor, the π and arcs on it in
//            --icon-ink, the wordmark left out and the glyphs enlarged, as the app's icon has them; plain paths with
//            no ids, so it sits in a document beside another copy of the logo (the home page's)
//   glyph    the π and arcs alone in currentColor, no tile
//
// Made from native's file at each build, so a change to the logo reaches the pages.
import fs from "node:fs";

export function logo(file) {
  if (!fs.existsSync(file)) return null;
  const svg = fs.readFileSync(file, "utf8").replace(/<\?xml[^>]*>\s*/, "");
  const open = /<svg[^>]*>/.exec(svg)[0].replace(/ (width|height)="\d+"/g, "");
  const defs = /<defs>[\s\S]*?<\/defs>/.exec(svg)[0];
  const tile = /<path[^>]*fill="rgb\(0%, 0%, 0%\)"[^>]*\/>/.exec(svg)[0];                    // the black square
  const glyphs = svg.slice(svg.indexOf(tile) + tile.length, svg.lastIndexOf("</svg>"));     // the white π, waves and wordmark
  const WHITE = /fill="rgb\(100%, 100%, 100%\)"/g;

  const holes = `<mask id="logo-holes" maskUnits="userSpaceOnUse" x="0" y="0" width="323" height="311"><rect width="323" height="311" fill="white"/>${glyphs.replace(WHITE, 'fill="black"')}</mask>`;
  const punched = `${open.replace("<svg ", '<svg class="logo-punched" aria-hidden="true" ')}${defs.replace("</defs>", `${holes}</defs>`)}${tile.replace(/fill="rgb\(0%, 0%, 0%\)"/, 'fill="currentColor" mask="url(#logo-holes)"')}</svg>`;

  // the mark alone, no tile: the π and its arcs in currentColor, cropped to them
  const bare = glyphs.replace(/<g fill="rgb\(100%, 100%, 100%\)" fill-opacity="1">\s*<use xlink:href="#glyph-4[\s\S]*?<\/g>/g, "").replace(WHITE, 'fill="currentColor"');
  const glyph = `${open.replace("<svg ", '<svg class="tb-icon logo-glyph" aria-hidden="true" ').replace(/viewBox="[^"]*"/, 'viewBox="64 33 192 151"')}${defs}${bare}</svg>`;

  // the π and its arcs as plain paths, with no ids, to draw inside another picture as many times as a page wants (the
  // home page's three ways in). inline({ x, y, width, height }) places it as a nested <svg> in the picture's units;
  // with pi: "no" it is the three arcs alone, cropped to them. The π is classed w-pi and the arcs w-wave w1 (the
  // smallest) to w3, so a page can colour and animate them
  const shapes = Object.fromEntries([...defs.matchAll(/<g id="(glyph-[0-3]-0)">\s*<path d="([^"]+)"/g)].map(([, id, d]) => [id, d]));
  const placed = [...bare.matchAll(/<use xlink:href="#(glyph-[0-3]-0)" x="([\d.]+)" y="([\d.]+)"\/>/g)].map(([, id, x, y]) => ({ id, x: Number(x), y: Number(y) }));
  if (placed.length !== 4 || placed.some((p) => !shapes[p.id])) throw new Error(`${file}: expected the π and three arcs (glyph-0-0 to glyph-3-0)`);
  const arcs = placed.filter((p) => p.id !== "glyph-0-0").sort((a, b) => a.x - b.x);
  const classOf = (p) => (p.id === "glyph-0-0" ? "w-pi" : `w-wave w${arcs.indexOf(p) + 1}`);
  const pathOf = (p) => `<path class="${classOf(p)}" transform="translate(${p.x} ${p.y})" d="${shapes[p.id]}"/>`;
  // the glyphs centred on the tile: their box's centre (159.9, 108.33 in the logo's units, measured with getBBox) at
  // the tile's (161.4, 155.9). The centre was (155, 94) at first, and they sat 19 units low and 6 to the right
  const icon = `${open.replace("<svg ", '<svg class="tb-icon logo-icon" aria-hidden="true" ')}<rect x="0.4" y="0.9" width="322" height="310" rx="70" fill="currentColor"/><g style="fill: var(--icon-ink, white)" transform="translate(161.4 155.9) scale(1.3) translate(-159.9 -108.33)">${placed.map((p) => `<path transform="translate(${p.x} ${p.y})" d="${shapes[p.id]}"/>`).join("")}</g></svg>`;
  const inline = ({ x = 0, y = 0, width, height, pi } = {}) => {
    const arcsOnly = pi === "no";
    const paths = (arcsOnly ? arcs : placed).map(pathOf).join("");
    return `<svg class="logo-mark" x="${x}" y="${y}"${width ? ` width="${width}"` : ""}${height ? ` height="${height}"` : ""} viewBox="${arcsOnly ? "128 33 128 151" : "64 33 192 151"}">${paths}</svg>`;
  };

  return { punched, icon, glyph, inline };
}
