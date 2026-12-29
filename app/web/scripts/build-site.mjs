#!/usr/bin/env node
// SPDX-License-Identifier: AGPL-3.0-or-later
// sonic-pi.net: every page a whole HTML document, the site's content in it as HTML and the app beside it, so a
// page reads with no script at all and Launch opens the editor in the same page (the engine starts in the tap).
//
//   site/pages/<page>.html    a page's sections, its {{…}} filled in (scripts/lib/site/template.mjs)
//   site/partials/*.html      what more than one page has, by {{include name}}
//   site/data/*.json          what the pages show that is data rather than prose
//   site/css/landing.css      the pages' stylesheet
//   site/media/               the images the pages use
//   app/src/index.html        the app: each page is it, with the page's content in its Info card
//
// A page is its sections, each one shape: a <div class="wrapper …"> holding an <article id> whose header's
// .sec-title names it (data-title says otherwise), data-icon its icon in the page's list, data-group the list's group
// it starts; then an optional <footer>. A page has one <h1>, its first section's title, and every other section's
// title is an <h2>, its headings within an <h3>: a screen reader's list of headings, and a search engine's, reads as
// the page's outline. The page's list is made from them here, and a section that breaks the shape stops the build. The tutorial is pages of its own, a page a chapter (tutorial.html, tutorial-02.html …), reached by the bar's book icon.
//
// Out: web/<page>.html (index.html is Home, code.html the editor), and web/site/ with what they use: css/, media/.
//
//   node scripts/build-site.mjs [--out web/site]      the pages go beside the directory given
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { execFileSync } from "node:child_process";
import { buildSync } from "esbuild";
import { render } from "./lib/site/template.mjs";
import { icon } from "./lib/site/icons.mjs";
import { icon as appIcon } from "../app/src/icons.js";
import { logo } from "./lib/site/logo.mjs";
import { patreonSupporters } from "./lib/supporters.mjs";
import { highlightHTML } from "../app/src/highlight.js";
import { cardHTML } from "../app/src/ui/card-html.js";
import { versionLine } from "../app/src/versions.js";
import { pageVersions } from "./lib/versions.mjs";
import { siteExamples } from "./lib/examples.mjs";
import { appData, pluginData, structuredDataTag } from "./lib/site/structured-data.mjs";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const arg = (name, fallback) => { const i = process.argv.indexOf(name); return i >= 0 && process.argv[i + 1] ? process.argv[i + 1] : fallback; };
const SITE = path.join(ROOT, "site");
const OUT = path.resolve(arg("--out", path.join(ROOT, "web/site")));
const PAGES_OUT = path.dirname(OUT);
const NATIVE = path.resolve(process.env.NATIVE_DIR || path.join(ROOT, "../.."));   // the Sonic Pi checkout around app/web
// what the build fetches (a video's thumbnail), kept so a build needs no network
const CACHE = path.join(SITE, "fetched");
const read = (...p) => fs.readFileSync(path.join(...p), "utf8");

// The desktop release the download rows offer
const RELEASE = "5.1.0";

// What is being built: the website (every page), or the plugin's own pages (--target plugin): only the pages marked
// plugin, so a page added to the site is not in a plugin until it says so.
const unescapeHtml = (t) => t.replace(/&(amp|lt|gt|quot|#39);/g, (_, e) => ({ amp: "&", lt: "<", gt: ">", quot: '"', "#39": "'" })[e]);
const TARGET = arg("--target", "site");
if (TARGET !== "site" && TARGET !== "plugin") throw new Error(`--target ${TARGET}: site or plugin`);

// What Sonic Pi is, in a line: how Home's description starts, and the free app's own (lib/site/structured-data.mjs)
const IN_A_LINE = "Sonic Pi is a free instrument that you play by writing code";

// ── the pages, in the order of the bar's tabs ──
const ALL_PAGES = [
  // Home's own title and words: what a search result shows for sonic-pi.net
  { key: "about", title: "Home", tip: "Discover Sonic Pi", file: "index.html", lead: "Discover", docTitle: "Sonic Pi - Live code music in your browser, desktop or DAW",
    description: `${IN_A_LINE}: compose, perform and learn in your browser or on your desktop, or use the plugin in your DAW.` },
  { key: "examples", plugin: true, title: "Examples", tip: "Pieces of music to play, change and learn from", file: "examples.html", list: "All examples", description: "Explore some of the different ways to work with Sonic Pi" },
  { key: "learn", title: "Learn", tip: "The tutorial, lessons, books and talks", file: "learn.html", lead: "Start here", description: "Learn Sonic Pi: the tutorial, the video course, the book, and Sonic Pi in the classroom." },
  { key: "support", title: "Support", tip: "Help keep Sonic Pi free for everyone", file: "support.html", lead: "Support", description: "Sonic Pi is free because it is supported by the community." },
  { key: "plugin", title: "Plugin", tip: "Sonic Pi as a plugin in your DAW", file: "plugin.html", lead: "Sonic Pi Plugin", docTitle: "Sonic Pi Plugin - Live code music in your DAW (VST3, Audio Unit)", card: "plugin", description: "Sonic Pi as a plugin for your DAW, a VST3 and an Audio Unit: live code music in time with your session." },
  // the terms the plugin is sold on: a page with no tab of its own, reached from the plugin's page, whose tab it lights
  { key: "plugin-terms", untabbed: true, tab: "plugin", title: "Plugin terms", file: "plugin-terms.html", lead: "Plugin terms", description: "The terms of sale, privacy notice and refund policy for Sonic Pi Plugin." },
  // where a buyer lands after the checkout: thanks, and what happens next
  { key: "plugin-thanks", untabbed: true, tab: "plugin", title: "Thank you", file: "plugin-thanks.html", lead: "Thank you", description: "Thank you for buying Sonic Pi Plugin: where your licence is and how to get started." },
  // where a buyer who has lost the licence email asks for it again
  { key: "plugin-licence", untabbed: true, tab: "plugin", title: "Your licence", file: "plugin-licence.html", lead: "Your licence", description: "Have your Sonic Pi Plugin licence and download links sent to you again." },
  // opt in to or out of release emails; opened from a link in an email, with no tab and no links from other pages
  { key: "plugin-news", untabbed: true, tab: "plugin", title: "Release news", file: "plugin-news.html", lead: "Release news", description: "Choose whether to be emailed when a new version of Sonic Pi Plugin is released." },
];

const PAGES = ALL_PAGES.filter((p) => TARGET === "site" || p.plugin);

// the editor's own document: the app with Home in its card, put away (the Code tab's, and the tutorial's, in its docs)
// where the site lives, for what must be absolute (a shared link's tags, below)
const SITE_ORIGIN = "https://sonic-pi.net/";
// Social media cards, the og:image and twitter:image of each page, all 2400×1260. scripts/build-social-card.mjs
// draws them into site/media/images/ (its CARDS). A page uses SOCIAL_CARDS[page.card], or SOCIAL_CARDS.site when
// it has no card field.
const SOCIAL_CARDS = {
  site: { file: "social-card.png", alt: "Sonic Pi's logo, a pink square with a π and three sound waves, above the name Sonic Pi and the address sonic-pi.net" },
  plugin: { file: "social-card-plugin.png", alt: "Sonic Pi's logo and the words Sonic Pi Plugin, VST3 and Audio Unit, beside the plugin's window playing a piece" },
};
const CODE = { file: "code.html", title: "Code · Sonic Pi", tip: "Open the Sonic Pi code editor", description: "Sonic Pi's code editor: write and live code music in your browser.",
  // what a link to the editor says where it is shared: nearly always a program someone has shared (the Share menu)
  shared: { title: "Sonic Pi Code Link", description: "Open to view, play and modify the code in this link." } };

// ── what the pages are filled in with ──
const mark = logo(path.join(NATIVE, "app/gui/images/logo-square.svg"));
if (!mark) throw new Error(`no logo at ${NATIVE}/app/gui/images/logo-square.svg (NATIVE_DIR=<a Sonic Pi checkout>)`);

// the tutorial's chapters, as the app's docs pane has them (scripts/gen-editor-data.rb): Learn's way straight in to each
const tutorialIndex = JSON.parse(read(ROOT, "web/data/tutorial/en/index.json")).chapters;

// ── the tutorial: a page a chapter, its sections the chapter's parts (scripts/gen-editor-data.rb writes each part's
// blocks: headings, prose, code, lists, pictures, lead lines and boxes) ──
// a part's chapter is its key's first word (02.1-Your-First-Beeps: 02; A.03-coded-beats: A); chapter 1 is tutorial.html
const chapterOf = (key) => key.split(/[.-]/)[0];
const tutId = (key) => `tut-${key.toLowerCase().replace(/[^a-z0-9]+/g, "-")}`;   // main.js makes the same, for the old #docs/tutorial/<key> links
const TUTORIAL = [];
// each chapter's mark in the list: what it is about, at a glance (Tabler's names)
const CHAPTER_ICON = { "01": "icosahedron", "02": "wave-saw-tool", "03": "vinyl", "04": "dice-5", "05": "brackets", "06": "fx-dial",
  "07": "adjustments-horizontal", "08": "list-details", "09": "repeat", "10": "clock", "11": "piano", "12": "network",
  "13": "device-speaker", "99": "flag", A: "article", B: "bulb" };
// a line of each chapter's own code, for Learn's way in to it; the last has no code, and is given what it ends on
const CHAPTER_LINE = { "01": "live_loop :flibble do", "02": "use_synth :prophet", "03": "sample :loop_amen", "04": "play rrand(50, 95)",
  "05": "if one_in(2)", "06": "with_fx :reverb do", "07": "control s, note: 65", "08": "(ring 52, 55, 59)", "09": "live_loop :arp do",
  "10": "set :intensity, 3000", "11": "midi_note_on :e3, 50", "12": 'osc "/hello/world"', "13": "live_audio :foo",
  "99": "There are no mistakes, only opportunities." };
for (const c of tutorialIndex) {
  const code = chapterOf(c.key);
  let t = TUTORIAL.find((x) => x.code === code);
  if (!t) {
    const [, n, name] = /^(\S+) (?:Appendix \S+ - )?(.+)$/.exec(c.title) ?? [null, code, c.title];
    const first = !TUTORIAL.length;
    t = { code, n, name, key: first ? "tutorial" : `tutorial-${code.toLowerCase()}`, file: first ? "tutorial.html" : `tutorial-${code.toLowerCase()}.html`, tab: "tutorial", chapter: true, parts: [] };
    t.title = first ? "Tutorial" : `${name} · Tutorial`;
    t.description = `The Sonic Pi tutorial${first ? ", from your first beep to live coding a set" : `: ${n} ${name}`}.`;
    TUTORIAL.push(t);
  }
  t.parts.push({ key: c.key, title: c.title, id: tutId(c.key) });
}
const tutorialPart = (key) => JSON.parse(read(ROOT, `web/data/tutorial/en/${key}.json`));
// a picture the text names where the tutorial's source keeps it (etc/doc/images) is the app's copy, under data/images
const tutImage = (src) => src.replace(/^(?:\.\.\/)*etc\/doc\/images\//, "data/images/");
// what the tutorial teaches that the web cannot do yet: said at the top of the part, which is the app's text as it is
const WEB_ONLY_NOTE = "your own sample files don't play here yet, only the built-in samples. " +
  "Everything in this section works in the <a href=\"index.html#get-sonic-pi\">Sonic Pi app</a> for Windows, macOS, Linux and Raspberry Pi.";
const WEB_NOTES = { "03.6-External-Samples": WEB_ONLY_NOTE, "03.7-Sample-Packs": WEB_ONLY_NOTE };
// the tutorial's code in its sentences (`amp:`, `play 60`), coloured as the editor colours it: written into the page, so
// it reads the same with no script at all
const unescape = (x) => x.replace(/&(amp|lt|gt|quot|#39);/g, (_, e) => ({ amp: "&", lt: "<", gt: ">", quot: '"', "#39": "'" })[e]);
const inlineCode = (html) => html.replace(/<code>([^<]*)<\/code>/g, (_, c) => `<code class="sp-inline">${highlightHTML(unescape(c))}</code>`);
// Every <pre class="sp-card"> of a page written as the card it becomes (app/src/ui/card-html.js), so the page looks as
// it will before its script has run and nothing moves when the script's card takes its place. The script reads it as
// it read the <pre>: its data-* and its code (app/src/site.js). An example (data-kind="example") is named as it is; a
// page's code block is numbered within its section, the page through, as site.js mountSnippets numbers it. A card's
// title is a heading a level under the one it sits under (a section's h2, a level's, a tutorial part's), and site.js
// keeps the level the build gave it.
function staticCards(html) {
  const counts = new Map();
  const heads = [...html.matchAll(/<h([1-6])\b/g)].map((m) => [m.index, Number(m[1])]);
  const under = (at) => heads.findLast(([i]) => i < at)?.[1] ?? 1;
  // an article its reader is to stay on (data-stay: a sales page) has cards with no Open in Sonic Pi
  const articles = [...html.matchAll(/<article\b[^>]*>/g)].map((m) => [m.index, /\sdata-stay\b/.test(m[0])]);
  const stays = (at) => articles.findLast(([i]) => i < at)?.[1] ?? false;
  return html.replace(/<pre class="sp-card"([^>]*)><code>([\s\S]*?)<\/code><\/pre>/g, (_, attrText, body, at) => {
    const a = {};
    for (const m of attrText.matchAll(/\s([\w-]+)(?:="([^"]*)")?/g)) a[m[1]] = m[2] != null ? unescape(m[2]) : true;
    const code = unescape(body.replace(/<[^>]+>/g, "")).replace(/^\n/, "").replace(/\n$/, "");
    const section = a["data-title"] ?? "Example";
    let title = section;
    if (a["data-kind"] !== "example") { const n = (counts.get(section) ?? 0) + 1; counts.set(section, n); if (n > 1) title = `${section} · ${n}`; }
    const wide = "data-wide" in a, still = "data-still" in a;
    return cardHTML({ title, code, id: a.id ?? null, blurb: a["data-blurb"] ?? "", wide, playable: !still, level: Math.min(under(at) + 1, 6), open: !stays(at), sizes: a["data-kind"] !== "example",   // an example's page gives it its height (the flip), and its code scrolls there
      attrs: { key: a["data-key"], title: section, blurb: a["data-blurb"], wide, still, kind: a["data-kind"] } });
  });
}

// top: the level of the part's own title, an h1 for the chapter's opening part and an h2 for the rest
function tutorialBlocks(part, top) {
  let n = 0, heading = part.title.replace(/^\S+ /, "");   // a card is named for the heading over it, the part's own at first
  const block = (b) => {
    if (b.type === "lead") return `<p class="tut-lead">${inlineCode(b.html)}</p>`;
    // a box: its label a kicker, then its paragraphs and lists, read straight through as the desktop's are (an aside
    // would be a landmark, three to a page inside its main)
    if (b.type === "box") return `<div class="tut-box">${b.label ? `<p class="kicker">${inlineCode(b.label)}</p>` : ""}${b.blocks.map(block).join("")}</div>`;
    if (b.type === "heading") { heading = b.text; const h = `h${Math.min(Math.max(b.level, 2), 4) + top - 1}`; return `<${h}>${esc(b.text)}</${h}>`; }   // under the part's title (its own # left out by DocBlocks.chapter): ## a level under it, and a # further on with them
    if (b.type === "prose") return inlineCode(b.html).replace(/(<img\b[^>]*\ssrc=")([^"]+)"/g, (_, pre, src) => `${pre}${tutImage(src)}" loading="lazy"`);
    if (b.type === "list") return `<${b.ordered ? "ol" : "ul"}>${b.items.map((x) => `<li>${inlineCode(x)}</li>`).join("")}</${b.ordered ? "ol" : "ul"}>`;
    if (b.type === "image") return `<img class="doc-image" src="data/images/${esc(b.path)}" alt="${esc(b.alt ?? "")}" loading="lazy">`;
    if (b.type === "code") return `<pre class="sp-card" data-key="${part.id}-${++n}" data-title="${esc(heading)}"${b.runnable ? "" : " data-still"}><code>${esc(b.source.replace(/\n$/, ""))}</code></pre>`;
    return "";
  };
  return tutorialPart(part.key).blocks.map(block).join("\n");
}
function tutorialBody(page) {
  // the list: every chapter and its parts, the other chapters' on their own pages
  const entries = [];
  for (const t of TUTORIAL) {
    // the chapter's own opening part IS the chapter: its entry heads the list's group, named as the chapter is, and
    // the group's own heading stays out of sight (the page bar still reads it, to name the chapter it steps through)
    entries.push({ group: `${t.n} ${t.name}`, hidden: true });
    for (const part of t.parts) {
      const opener = part === t.parts[0];
      entries.push({ id: part.id, title: opener ? `${t.n} ${t.name}` : part.title.replace(/^\S+ /, ""), icon: opener ? CHAPTER_ICON[t.code] ?? "book" : null,
                     cls: opener ? "docs-chapter" : "sub", file: t === page ? null : t.file });
    }
  }
  // the page bar: this chapter's parts
  bars.set(page.key, pageBar([{ group: `${page.n} ${page.name}` }, ...page.parts.map((part) => ({ id: part.id, title: part.title }))]));
  // the chapter's opening part is the page's h1 (it IS the chapter), its other parts h2s
  const main = page.parts.map((part, i) => `<div class="wrapper style1 tut-wrap"><article class="container tut-part" id="${part.id}" data-icon="book">\n<header><h${i ? 2 : 1} class="sec-title">${i ? "" : icon(CHAPTER_ICON[page.code] ?? "book", { class: "tb-icon tut-title-icon" })}${esc(part.title)}</h${i ? 2 : 1}></header>\n${WEB_NOTES[part.key] ? `<p class="tut-note"><strong>On the web:</strong> ${WEB_NOTES[part.key]}</p>\n` : ""}${tutorialBlocks(part, i ? 2 : 1)}\n</article></div>`).join("\n");
  // the way on, as a book's: the chapter before and the one after
  const at = TUTORIAL.indexOf(page), step = (t, cls, label) => (t ? `<a class="tut-step ${cls}" href="${t.file}"><span class="tut-step-k">${label}</span><span>${esc(`${t.n} ${t.name}`)}</span></a>` : "<span></span>");
  const way = `<div class="tut-foot"><nav class="tut-next" aria-label="The tutorial, before and after this chapter">${step(TUTORIAL[at - 1], "prev", "Previous chapter")}${step(TUTORIAL[at + 1], "next", "Next chapter")}</nav></div>`;
  return `<div class="ic-page ic-split" data-tab="tutorial">${sideList(entries, "The tutorial")}<main class="ic-main tut-page" id="${page.key}-content" tabindex="-1" aria-label="${esc(page.title)}">\n${staticCards(main)}\n${way}\n</main></div>`;
}

const supporters = patreonSupporters(NATIVE);
if (!supporters) console.warn("no Patreon supporters in native's CONTRIBUTORS.md");
const esc = (t) => String(t).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");

// Sonic Pi's history, counted at each build and rounded down (200+, 12k+) so a figure stays true until a milestone
function stats() {
  const git = (...args) => { try { return execFileSync("git", ["-C", NATIVE, ...args], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim(); } catch { return ""; } };
  const commits = Number(git("rev-list", "--count", "HEAD")) || 0;
  const contributors = (/^## Developer Contributions\n([\s\S]*?)(?=^## )/m.exec(read(NATIVE, "CONTRIBUTORS.md"))?.[1].match(/^\* /gm) ?? []).length;
  const atLeast = (x) => { const step = x >= 100 ? 50 : 10; const f = Math.floor(x / step) * step; return f > 0 ? `${f}+` : ""; };
  const figures = [["Since 2012", "open source"], [atLeast(contributors), "contributors"], [commits >= 1000 ? `${Math.floor(commits / 1000)}k+` : "", "commits"]];
  return `<dl class="os-stats">${figures.filter(([v]) => v).map(([v, what]) => `<div><dt>${v}</dt><dd>${what}</dd></div>`).join("")}</dl>`;
}

// The examples: the site's (data/example-cards.json), in their sets: patterns, one-shots, starters, and tracks,
// which are Sonic Pi's own pieces, read from etc/examples (lib/examples.mjs), written to take the tempo they are played
// at and to start on the bar, as a DAW needs (a test holds them to it: app/test/daw-examples.test.mjs). Each is its code in a <pre>, which
// the page's script makes a card to play and edit (site.js); without a script it is the code to read.
const norm = (s) => s.toLowerCase().replace(/[^a-z]/g, "");
let heroExample = null;
const exampleLevels = (() => {
  const site = siteExamples(ROOT);   // { own: [{ title, blurb, code }], sets: [{ title, examples: [{ key, title, blurb, code }] }], wide: [key] }
  const wide = new Set(site.wide);
  heroExample = { ...site.own[0], key: norm(site.own[0].title), wide: true };   // the home page's card: the first of the data's `own` cards, on no list
  return site.sets.map((g) => ({
    title: g.title,
    // a track's key is its file's name in etc/examples, which the pages and links name it by
    examples: g.examples.map((c) => { const key = c.key ?? norm(c.title); return { key, title: c.title, code: c.code, blurb: c.blurb ?? "", wide: wide.has(key) }; }),
  }));
})();
const example = (e, { id = true } = {}) => `<pre class="sp-card"${id ? ` id="example-${e.key}"` : ""} data-kind="example" data-key="${e.key}" data-title="${esc(e.title)}"${e.blurb ? ` data-blurb="${esc(e.blurb)}"` : ""}${e.wide ? " data-wide" : ""}><code>${esc(e.code.replace(/\n$/, ""))}</code></pre>`;
const levelId = (title) => `level-${title.toLowerCase().replace(/[^a-z0-9]+/g, "-")}`;

const videos = new Set();
// a video's still: WebP at the widths a card shows it (cwebp: brew install webp, apt install webp), else YouTube's JPEG
const YT_WIDTHS = [480, 960];
const YT_WEBP = (() => { try { execFileSync("cwebp", ["-version"], { stdio: "ignore" }); return true; } catch { console.warn("no cwebp: the videos' stills are YouTube's JPEGs (brew install webp, apt install webp)"); return false; } })();
const tick = icon("check");
// the plugin's facts, for its page and its structured data (lib/site/structured-data.mjs)
const PLUGIN = {
  price: 99,   // US dollars
  windows: ["10", "11"],
  screenshot: "site/media/plugin/screenshot.webp",   // the page's preview, playing Code Trap; in the structured data only
  features: JSON.parse(read(SITE, "data/plugin-features.json")),   // [{ icon, text }]
};
const helpers = {
  version: RELEASE,
  // the major versions: the desktop app's, and the web's and the plugin's, which are one number (versions.test.mjs)
  "desktop-generation": RELEASE.split(".")[0],
  generation: pageVersions(ROOT).version.split(".")[0],
  // the oldest macOS the plugin runs on, from its own build
  "plugin-macos": () => {
    const floor = /^MACOSX_DEPLOYMENT_TARGET = "([\d.]+)"$/m.exec(read(ROOT, "../plugin/.cargo/config.toml"))?.[1];
    if (!floor) throw new Error("no MACOSX_DEPLOYMENT_TARGET in app/plugin/.cargo/config.toml");
    return floor;
  },
  "plugin-windows": PLUGIN.windows.join(" or&nbsp;"),
  "plugin-features": () => PLUGIN.features.map((f) => `<li>${icon(f.icon)}<span>${esc(f.text)}</span></li>`).join("\n          "),
  // the plugin's price, as every page says it: written in PLUGIN and nowhere else. "price-before" is the price a sale is
  // off (struck through beside it); with no sale on, price is the plugin's price and price-before is not used
  price: `$${PLUGIN.price}`,
  "price-before": "$99",
  // how long Sonic Pi has been made, as the plugin's page says it: counted from 2012 when the site is built, so it is
  // never a year behind
  "sonic-pi-years": String(new Date().getFullYear() - 2012),
  // the plugin's checkout, Polar's (the seller of record): every Buy button goes straight to it, and a buyer comes
  // back to plugin-thanks.html. Written here and nowhere else
  checkout: "https://buy.polar.sh/polar_cl_EiREKfH1DNWN1bTqGRxTfv7E2FbXm6G77uQan49SnEI",
  // a Buy button's href and ping: {{buy top}}. The browser POSTs to buy-click?from=<where> when the button is
  // clicked, so the site's access log counts clicks per button (Firefox sends no ping by default)
  buy: (from) => {
    if (!/^[a-z-]+$/.test(from ?? "")) throw new Error(`{{buy}} needs the button's place, in lower case letters: ${from}`);
    return `href="${helpers.checkout}" ping="buy-click?from=${from}"`;
  },
  // the plugin's latest release, from the first entry of its changelog's list: {{plugin-release version}} is "v6.1.1",
  // {{plugin-release date}} "17th Dec, 2026"
  "plugin-release": (part) => {
    const m = /^- \[v([\d.]+)\]\(#v[\d.]+\), (.+)$/m.exec(read(ROOT, "../plugin/CHANGELOG.md"));
    if (!m) throw new Error("no \"- [v6.1.1](#v6.1.1), 17th Dec, 2026\" line in app/plugin/CHANGELOG.md");
    if (part !== "version" && part !== "date") throw new Error(`{{plugin-release}} takes version or date: ${part}`);
    return part === "version" ? `v${m[1]}` : m[2];
  },
  // what a page draws by a script before it is first seen (app/src/first-paint.js), in the page itself
  "first-paint": () => {
    const [{ text }] = buildSync({ entryPoints: [path.join(ROOT, "app/src/first-paint.js")], bundle: true, format: "iife", target: "es2022", minify: true, write: false }).outputFiles;
    return `<script>${text.trim().replaceAll("</script", "<\\/script")}</script>`;
  },
  icon: (name, opts) => icon(name, opts),
  logo: mark.punched,
  svg: (file) => read(SITE, file).trimEnd(),
  // only="site": left out of the plugin's own pages. Its reader has bought the plugin and is running Sonic Pi: they
  // are not asked for support, nor offered a copy
  // from: the partial's {{buy-here}} is {{buy <from>}}, so a Buy button in a partial is counted by where it was included.
  // beside: the partial's {{beside}} is that other partial, or nothing, so one include of it can hold more than another
  include: (name, opts = {}) => (opts.only && opts.only !== TARGET ? "" : render(read(SITE, "partials", `${name}.html`), {
    ...helpers,
    "buy-here": () => helpers.buy(opts.from),
    beside: () => (opts.beside ? helpers.include(opts.beside) : ""),
  }, `site/partials/${name}.html`)),
  stats,
  chapters: () => TUTORIAL.filter((t) => /^\d+$/.test(t.code)).map((t) => {
    const line = CHAPTER_LINE[t.code], blocks = t.parts.flatMap((p) => tutorialPart(p.key).blocks);
    const code = blocks.some((b) => b.type === "code" && b.source.split("\n").some((l) => l.trim() === line));
    if (!code && !blocks.some((b) => b.type === "prose" && line && b.html.includes(line))) throw new Error(`chapter ${t.code} of the tutorial does not have the line Learn shows for it: ${line}`);
    return `<a class="tut-chapter" href="${t.file}">${icon(CHAPTER_ICON[t.code] ?? "book", { class: "tb-icon tut-icon" })}<span class="tut-name">${esc(t.code.replace(/^0/, ""))} ${esc(t.name)}</span>${code ? `<code class="tut-line sp-inline" aria-hidden="true">${highlightHTML(line)}</code>` : `<span class="tut-line">${esc(line)}</span>`}</a>`;
  }).join(""),
  "supporters-intro": () => esc(supporters?.intro ?? "").replace(/\[([^\]]+)\]\(([^)]+)\)/g, '<a href="$2" rel="noopener" target="_blank">$1</a>'),
  supporters: () => (supporters?.names ?? []).map((n) => `          <li>${esc(n)}</li>`).join("\n"),
  // a live synth's own page of the reference, in the page (a <script type="application/json">): the home page's synth
  // made from it at once, not from the whole reference fetched (a megabyte, for one synth's keys and dials)
  "synth-page": (key) => {
    const page = JSON.parse(read(ROOT, "web/data/reference/synths.json")).pages.find((x) => x.key === key);
    if (!page) throw new Error(`synth-page: no synth ${key} in the reference`);
    return `<script type="application/json" class="synth-page">${JSON.stringify(page).replace(/</g, "\\u003c")}</script>`;
  },
  // the hero's example: Pentatonic Bleeps, the site's own first card
  "hero-example": () => example(heroExample, { id: false }),
  // one of the examples by its key, as the piece a showcase plays (site.js mountShowcase): its code, as JSON
  showcase: (key) => { const e = exampleLevels.flatMap((g) => g.examples).find((x) => x.key === key); if (!e) throw new Error(`showcase: no example ${key}`); return `<script type="application/json" class="showcase-code">${JSON.stringify({ code: e.code }).replace(/</g, "\\u003c")}</script>`; },
  // one of the examples by its key, as a card that plays in the page (the plugin page's)
  example: (key) => { const e = exampleLevels.flatMap((g) => g.examples).find((x) => x.key === key); if (!e) throw new Error(`example: no example ${key}`); return example({ ...e, wide: true }, { id: false }); },
  examples: () => exampleLevels.filter((g) => g.examples.length).map((g) => `<h2 class="qs-level" id="${levelId(g.title)}">${g.title}</h2>\n<div class="qs-grid">\n${g.examples.map((e) => example(e)).join("\n")}\n</div>`).join("\n"),
  // the App and Browser columns of the feature table
  yes: `<span class="conn-yes">${tick}<span class="sr-only">yes</span></span>`,
  no: `<span class="conn-no">${icon("minus")}<span class="sr-only">no</span></span>`,
  partly: (note) => `<span class="conn-yes">${tick}<span class="sr-only">yes</span></span><small class="conn-note">${note}</small>`,
  // YouTube cannot load under the cross-origin isolation the engine needs, so a video is its thumbnail and a play
  // disc, opening YouTube
  youtube: (id, title) => {
    videos.add(id);
    // the still an <img> (a background cannot wait until it is near the screen: every one on a page would load with
    // it), at the widths a card shows it (481px at most, 350 on a phone: YT_WIDTHS), in WebP where the build can
    const still = YT_WEBP ? `<img src="site/media/yt/${id}-${YT_WIDTHS[0]}.webp" srcset="${YT_WIDTHS.map((w) => `site/media/yt/${id}-${w}.webp ${w}w`).join(", ")}" sizes="(max-width: 520px) 90vw, 481px"` : `<img src="site/media/yt/${id}.jpg"`;
    return `<a class="yt-lite" href="https://www.youtube.com/watch?v=${id}" target="_blank" rel="noopener" data-yt="${id}" title="${title}">${still} alt="" loading="lazy" decoding="async"><span class="yt-play" aria-hidden="true"><svg viewBox="0 0 24 24"><path d="M6 4v16a1 1 0 0 0 1.524 .852l13 -8a1 1 0 0 0 0 -1.704l-13 -8a1 1 0 0 0 -1.524 .852z"/></svg></span><span class="sr-only">${title} (YouTube)</span></a>`;
  },
};

// ── a page's sections, as its list reads them ──
const attr = (tag, name) => { const m = new RegExp(`\\s${name}(?:="([^"]*)")?[\\s>]`).exec(tag); return m ? m[1] ?? "" : null; };
function sections(html, where) {
  const found = [];
  const articles = [...html.matchAll(/<article\b[^>]*>/g)];
  for (const [k, m] of articles.entries()) {
    const tag = m[0], id = attr(tag, "id");
    if (!id) throw new Error(`${where}: a section with no id — ${tag}`);
    const own = html.slice(m.index, articles[k + 1]?.index);
    const [, level, words] = /<(h[1-6])\b[^>]*\sclass="(?:[^"]*\s)?sec-title[\s"][^>]*>([\s\S]*?)<\/\1>/.exec(own) ?? [];
    if (!level) throw new Error(`${where}: #${id} has no title, an <h1 class="sec-title"> or <h2 class="sec-title">`);
    const want = k === 0 ? "h1" : "h2";
    if (level !== want) throw new Error(`${where}: #${id}'s title is an <${level}>: a page's first section's title is its one <h1>, every other section's an <h2>`);
    // the heading's words as text: its markup gone and its entities read (&amp; is &), since the list escapes its titles
    const title = attr(tag, "data-title") ?? unescapeHtml(words.replace(/<[^>]+>/g, "")).replace(/\s+/g, " ").trim();
    if (!title) throw new Error(`${where}: #${id}'s title has no words (or data-title) to name it`);
    const icon = attr(tag, "data-icon");
    if (!icon) throw new Error(`${where}: #${id} has no data-icon`);
    found.push({ id, title, icon, group: attr(tag, "data-group") });
  }
  return found;
}

// ── a page's list: its sections, down the left on a wide screen, folded behind a chip on a phone (ui/submenu.js) ──
const CHEVRON = '<svg class="tb-icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="butt" stroke-linejoin="miter" stroke-miterlimit="2" aria-hidden="true"><path d="M6 9l6 6l6 -6"/></svg>';
function sideList(entries, label) {
  const items = entries.map((e) => (e.id == null
    ? `<div class="docs-group"${e.hidden ? " hidden" : ""}>${esc(e.group)}</div>`
    : `<a class="docs-item${e.cls ? ` ${e.cls}` : ""}" href="${e.file ?? ""}#${e.id}" data-key="${e.id}">${e.icon === "logo" ? '<img class="tb-icon logo-icon logo-icon-plain" src="data/icon-256.png" alt=""><img class="tb-icon logo-icon logo-icon-lit" alt="">' : e.icon === "supersonic-logo" ? '<img class="tb-icon logo-icon logo-icon-spin logo-icon-plain" src="data/supersonic-logo.png" alt=""><img class="tb-icon logo-icon logo-icon-spin logo-icon-lit" alt="">' : e.icon ? icon(e.icon) : ""}<span>${esc(e.title)}</span></a>`));
  return `<div class="ic-fold-bar"><button class="ic-fold" type="button" aria-expanded="false"><span>${esc(label)}</span>${CHEVRON}</button><nav class="ic-side" aria-label="${esc(label)}"><div class="docs-list">${items.join("")}</div></nav></div>`;
}

function pageBody(page) {
  if (page.chapter) return tutorialBody(page);
  const where = `site/pages/${page.file === "index.html" ? "home.html" : page.file}`;
  const main = render(read(SITE, where.replace(/^site\//, "")), helpers, where);
  const entries = [];
  if (page.key === "examples") {
    for (const g of exampleLevels.filter((g) => g.examples.length)) { entries.push({ group: g.title }); for (const e of g.examples) entries.push({ id: `example-${e.key}`, title: e.title }); }
  } else {
    entries.push({ group: page.lead });
    for (const s of sections(main, where)) { if (s.group) entries.push({ group: s.group }); entries.push(s); }
  }
  if (page.key !== "examples") bars.set(page.key, pageBar(entries));   // the examples have their own, over their cards
  let body = staticCards(main);
  // the examples as they will be: a flip (app/src/ui/flip.js), one card at a time under its bar, the level and the count,
  // which flip.js takes over — so nothing moves or changes size when the page's script arrives
  if (page.key === "examples") {
    const count = entries.filter((e) => e.id != null).length;
    const bar = pageBar(entries).replace('class="pb pb-eased"', 'class="pb pb-eased flip-bar"').replace(/<span class="pb-main">[^<]*<\/span>/, `<span class="pb-main">1 of ${count}</span>`);
    if (!body.includes('<div class="qs-grid qs-levels" id="sp-live-cards">')) throw new Error("examples: no #sp-live-cards to flip");
    body = body.replace('<div class="qs-grid qs-levels" id="sp-live-cards">', `${bar}<div class="qs-grid qs-levels flip" id="sp-live-cards">`);
  }
  return `<div class="ic-page ic-split" data-tab="${page.key}">${sideList(entries, page.list ?? "Contents")}<main class="ic-main" id="${page.key}-content" tabindex="-1" aria-label="${esc(page.title)}">\n${body}\n</main></div>`;
}

// The page bar a page opens with (app/src/ui/pagebar.js makes the same, and takes this one over): at its first
// section, its group over it, ‹ with nowhere to go, and the line of its sections by group with the first filled.
// Written here so it is there at the first paint; made by the script it would arrive a moment late and move the page down.
const bars = new Map();
function pageBar(entries) {
  const groups = [];
  for (const e of entries) {
    if (e.id == null) groups.push({ title: e.group, n: 0 });
    else { if (!groups.length) groups.push({ title: "", n: 0 }); groups.at(-1).n++; }
  }
  const nonEmpty = groups.filter((g) => g.n);
  const first = entries.find((e) => e.id != null), eyebrow = groups.find((g) => g.n)?.title ?? "";
  let k = 0;
  const line = nonEmpty.map((g, i) => `<span class="pb-grp${i === 0 ? " here" : ""}" style="flex-grow: ${Math.max(1, g.n)};" title="${esc(g.title)}">${
    Array.from({ length: g.n }, () => `<button class="pb-tick" type="button" tabindex="-1" aria-hidden="true"><i style="width: ${k++ === 0 ? 100 : 0}%;"></i></button>`).join("")}</span>`).join("");
  return `<div class="pb pb-eased"><div class="pb-row">`
    + `<button class="pb-nav pb-prev" type="button" aria-label="Previous" disabled>${appIcon("chevron-left", "")}</button>`
    + `<button class="pb-now" type="button" aria-haspopup="true" aria-expanded="false">${appIcon("list", "pb-list")}<span class="pb-words"><span class="pb-eyebrow"${eyebrow ? "" : " hidden"}>${esc(eyebrow)}</span><span class="pb-main">${esc(first?.title ?? "")}</span></span>${appIcon("chevron-down", "pb-jump")}${appIcon("x", "pb-shut")}</button>`
    + `<button class="pb-nav pb-next" type="button" aria-label="Next">${appIcon("chevron-right", "")}</button>`
    + `<span class="pb-said" aria-live="polite"></span></div><div class="pb-extra"></div><div class="pb-line"${nonEmpty.length ? "" : " hidden"}>${line}</div></div>`;
}

// ── each page: the app's own document, the page in its Info card and the site bar's tabs as links ──
const shell = read(ROOT, "app/src/index.html");
const VERSION_LINE = versionLine(pageVersions(ROOT).version);
const pages = [...PAGES, ...TUTORIAL];
const bodies = new Map(pages.map((p) => [p.key, pageBody(p)]));
const idsOf = (html) => [...new Set([...html.replace(/<svg[\s\S]*?<\/svg>/g, "").matchAll(/\sid="([^"]+)"/g)].map((m) => m[1]))];   // an id inside a drawing (a mask, a glyph) is the drawing's own
// which page holds which anchor: an old link (sonic-pi.net/#mac, #learn) finds its page (main.js); and the editor's own
// address, code.html, the Code tab's (CODE)
const map = { pages: pages.map((p) => ({ key: p.key, file: p.file, ...(p.tab ? { tab: p.tab } : {}), ids: idsOf(bodies.get(p.key)) })), code: { file: CODE.file, title: CODE.title } };
// the pages a visitor has seen stay in the one document (info.js), so an id is the site's, not a page's
{ const seen = new Map(); for (const p of map.pages) for (const id of p.ids) { if (seen.has(id)) throw new Error(`#${id} is on both ${seen.get(id)} and ${p.file}: an id names one place on the site`); seen.set(id, p.file); } }

// the bar: the site's pages, then Code (the editor, code.html) — one row of tabs, lit alike (info.js lightTab)
// each tab says where it goes on hover (tooltip.js; a screen reader hears it as the link's description)
// Home is Sonic Pi's mark, as the app's icon draws it, at the row's start (the editor's code and the palette at its
// end are icons too)
const tab = (key, file, title, tip, current) => key === "about"
  ? `<a class="ic-tab ic-tab-home${key === current ? " active" : ""}" href="${file}" data-tab="${key}" title="${esc(`${title}: ${tip}`)}" aria-label="${esc(title)}"${key === current ? ' aria-current="page"' : ""}>${mark.icon}</a>`
  : `<a class="ic-tab${key === current ? " active" : ""}" href="${file}" data-tab="${key}" title="${esc(tip)}"${key === current ? ' aria-current="page"' : ""}>${title}</a>`;
function tabs(current) {
  // Home, Examples, Learn, the Tutorial (its first chapter; every chapter lights it; a wide screen's, and on a phone Learn is lit
  // in its place: style.css), Support, Plugin, and Code: the editor,
  // as the code icon beside the palette is (index.html); on a wide screen while the row has room (style.css, main.js fitCode)
  const tutorial = { key: "tutorial", file: TUTORIAL[0].file, title: "Tutorial", tip: "From your first beep to live coding a set" };
  // the plugin has no Learn page: its own few pages, then the tutorial
  const tabbed = PAGES.filter((p) => !p.untabbed), after = TARGET === "plugin" ? tabbed.length : tabbed.findIndex((p) => p.key === "learn") + 1;
  const row = [...tabbed.slice(0, after), tutorial, ...tabbed.slice(after)];
  const code = tab("code", CODE.file, "Code", CODE.tip, current).replace('class="ic-tab', 'class="ic-tab ic-tab-code');
  return row.map((p) => tab(p.key, p.file, p.title, p.tip, current)).join("") + code;
}

// the app's facts on Home and the plugin's on its page, for search engines and assistants
function structuredData(page, image) {
  if (page.key === "about") return [structuredDataTag(appData({ origin: SITE_ORIGIN, description: `${IN_A_LINE}.`, version: RELEASE, image }))];
  if (page.key === "plugin") return [structuredDataTag(pluginData({ ...PLUGIN, origin: SITE_ORIGIN, path: page.file, description: page.description, image,
    version: helpers["plugin-release"]("version").slice(1), macos: helpers["plugin-macos"](), features: PLUGIN.features.map((f) => f.text) }))];
  return [];
}

// a page's document, or the editor's (code.html): the same shell, the editor's with Home in its card, put away, so λ
// opens on it at once and the editor is in reach. Put away in a <template>, so the file as served has the
// editor's words and heading alone; the app takes Home out of it, still hidden, as it starts (info.js)
function document(page, { code = false } = {}) {
  const swap = (html, from, to) => { if (!html.includes(from)) throw new Error(`app/src/index.html has no ${from}`); return html.replace(from, () => to); };
  let html = shell;
  // Write the web status line into the HTML so it shows before main.js runs
  html = swap(html, '<span id="status-version" class="status-version"></span>', `<span id="status-version" class="status-version">${esc(VERSION_LINE)}</span>`);
  html = swap(html, "<title>Sonic Pi</title>", `<title>${esc(code ? CODE.title : page.docTitle ?? `${page.title} · Sonic Pi`)}</title>`);
  html = html.replace(/<meta name="description" content="[^"]*">/, `<meta name="description" content="${esc(code ? CODE.description : page.description)}">`);
  // Open Graph and X (twitter:) tags, for the preview a social network shows when someone posts a link to the page:
  // the page's title and description, and its card from SOCIAL_CARDS. code.html uses the site card: its program is
  // after the #, which crawlers never fetch. URLs are absolute because crawlers need them to be.
  {
    const title = code ? CODE.shared.title : page.docTitle ?? `${page.title} · Sonic Pi`;
    const words = code ? CODE.shared.description : page.description;
    const file = code ? CODE.file : page.file;
    const url = SITE_ORIGIN + (file === "index.html" ? "" : file);
    const card = SOCIAL_CARDS[(!code && page.card) || "site"];
    if (!card) throw new Error(`${page.file}: card ${page.card} is not in SOCIAL_CARDS`);
    const image = `${SITE_ORIGIN}site/media/images/${card.file}`;
    const meta = (k, v, attr = "property") => `<meta ${attr}="${k}" content="${esc(v)}">`;
    html = swap(html, "</head>", [
      meta("og:site_name", "Sonic Pi"), meta("og:type", "website"), meta("og:url", url), meta("og:title", title), meta("og:description", words),
      meta("og:image", image), meta("og:image:width", "2400"), meta("og:image:height", "1260"), meta("og:image:alt", card.alt),
      meta("twitter:card", "summary_large_image", "name"), meta("twitter:image", image, "name"), meta("twitter:image:alt", card.alt, "name"),
      // the one address the page is known by (index.html is also /). The plugin's pages are on no address
      ...(TARGET === "site" ? [`<link rel="canonical" href="${url}">`] : []),
      ...(code || TARGET !== "site" ? [] : structuredData(page, image)),
      "</head>"].join("\n"));
  }
  // a page's titles' font, asked for with the two every page has (index.html): the editor opens with nothing in it
  if (!code) html = swap(html, '<link rel="stylesheet" href="simple-keyboard.css">', '<link rel="preload" as="font" type="font/woff2" href="fonts/SpaceGrotesk-latin.woff2" crossorigin>\n<link rel="stylesheet" href="simple-keyboard.css">');
  // the page's own stylesheet ahead of the app's: the app's win a tie
  html = swap(html, '<link rel="stylesheet" href="app.css">', '<link rel="stylesheet" href="site/css/landing.css">\n<link rel="stylesheet" href="app.css">');
  const head = [`<script type="application/json" id="site-map">${JSON.stringify({ ...map, page: page.key })}</script>`];
  // a card's Play pressed before the page's script has run (a phone on a slow first load): which card is remembered
  // for the script to play once it has made the card (app/src/site.js), and it shows busy meanwhile, as a card starting
  // does. A few bytes, on the page itself, so it is there from the first paint.
  // and the audio context started in that press: iOS allows it only inside one, and the play itself runs once the
  // script has arrived (app/src/main.js audioInGesture takes this one); its options are SuperSonic's (48 kHz, the
  // latency preference, low unless the player turned it off)
  if (!code) head.push(`<script>addEventListener("click",function(e){var b=e.target.closest&&e.target.closest(".sp-card .qs-run:not(.qs-stop)");if(!b)return;window.spPendingPlay=b.closest(".sp-card").dataset.key;b.closest(".qs-transport").classList.add("busy");try{if(!window.spAudioContext){var l=null;try{l=JSON.parse(localStorage.getItem("sp-low-latency"))}catch(x){}window.spAudioContext=new AudioContext({latencyHint:l===false?"interactive":0,sampleRate:48000})}window.spAudioContext.resume()}catch(x){}},true)</script>`);
  html = swap(html, "</head>", `${head.join("\n")}\n</head>`);
  // the plugin's bar is its own, not the website's: its name, and the editor behind it
  if (TARGET === "plugin") {
    html = swap(html, '<a class="sn-brand" href="#about">sonic-pi.net</a>', `<a class="sn-brand" href="${CODE.file}">Sonic Pi</a>`);
    html = swap(html, '<nav id="site-nav" class="bar-frost" aria-label="sonic-pi.net">', '<nav id="site-nav" class="bar-frost" aria-label="Sonic Pi">');
  }
  html = swap(html, '<div class="ic-tabs" lang="en"></div>', `<div class="ic-tabs" lang="en">${tabs(code ? "code" : page.tab ?? page.key)}</div>`);
  if (code) html = swap(html, '<a class="sn-code"', '<a class="sn-code active" aria-current="page"');   // the bar's code icon, lit in the editor
  if (!code && bars.has(page.key)) html = swap(html, '<div id="site-strip" class="second-bar" lang="en">\n</div>', `<div id="site-strip" class="second-bar on" lang="en">${bars.get(page.key)}</div>`);
  html = swap(html, '<a class="skip-link" href="#app" data-i18n>', `<a class="skip-link" href="#${code ? "main" : `${page.key}-content`}" data-i18n>`);
  if (!code) {
    html = swap(html, "<body>", '<body class="info-open">');
    // the editor behind the page: out of reach of a keyboard and a screen reader while the page covers it (main.js
    // lifts this as the editor comes forward)
    for (const part of ['<div id="toolbar"', '<div id="main"', '<footer id="statusbar"']) html = swap(html, part, `${part} inert`);
    html = swap(html, '<div id="info-card" hidden>', '<div id="info-card">');
    // and its heading a part of the page's: the page's own title is the document's one <h1>
    html = swap(html, '<h1 class="sr-only" data-i18n>Sonic Pi: the code editor</h1>', '<h2 class="sr-only" data-i18n>Sonic Pi: the code editor</h2>');
  }
  // a tutorial chapter marked as one: the site's stylesheet (landing.css) is the other pages', the tutorial has its own
  // (site.css .tut-page)
  // its words are English, whatever language the app round it is in (app/src/i18n.js)
  html = swap(html, '<div id="info-body" class="ic-body"></div>', `<div id="info-body" class="ic-body">${code ? "<template>" : ""}<div class="site-body${page.chapter ? " site-tutorial" : ""}" lang="en">${bodies.get(page.key)}</div>${code ? "</template>" : ""}</div>`);
  if (!code) { const h1s = html.match(/<h1\b/g)?.length ?? 0; if (h1s !== 1) throw new Error(`${page.file}: ${h1s} <h1>s, where a page has one, its first section's title`); }
  return html;
}

// ── write it all ──
fs.rmSync(OUT, { recursive: true, force: true });
fs.mkdirSync(OUT, { recursive: true });
for (const p of pages) fs.writeFileSync(path.join(PAGES_OUT, p.file), document(p));
fs.writeFileSync(path.join(PAGES_OUT, CODE.file), document(pages.find((p) => p.key === "about") ?? pages[0], { code: true }));
// For search engines: every page there is a way to on the site. Those with no tab (a buyer's own pages) are not listed
if (TARGET === "site") {
  const files = [...PAGES.filter((p) => !p.untabbed), ...TUTORIAL, CODE].map((p) => (p.file === "index.html" ? "" : p.file));
  fs.writeFileSync(path.join(PAGES_OUT, "sitemap.xml"), `<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n${files.map((f) => `<url><loc>${SITE_ORIGIN}${f}</loc></url>`).join("\n")}\n</urlset>\n`);
  fs.writeFileSync(path.join(PAGES_OUT, "robots.txt"), `User-agent: *\nDisallow: /tmp/\nSitemap: ${SITE_ORIGIN}sitemap.xml\n`);
}

fs.cpSync(path.join(SITE, "css"), path.join(OUT, "css"), { recursive: true });
fs.cpSync(path.join(SITE, "media"), path.join(OUT, "media"), { recursive: true });

fs.mkdirSync(path.join(CACHE, "yt"), { recursive: true });
fs.mkdirSync(path.join(OUT, "media/yt"), { recursive: true });
for (const id of videos) {
  // YouTube's 1280×720 still where the video has one (a sharp poster on a wide card or a retina screen), else its
  // 480×360 (letterboxed, soft once it fills a card)
  const f = path.join(CACHE, "yt", `${id}-hd.jpg`);
  if (!fs.existsSync(f)) {
    for (const size of ["maxresdefault", "hqdefault"]) {
      const r = await fetch(`https://i.ytimg.com/vi/${id}/${size}.jpg`).catch(() => null);
      if (r?.ok) { fs.writeFileSync(f, Buffer.from(await r.arrayBuffer())); break; }
    }
  }
  if (!fs.existsSync(f)) { console.warn(`no thumbnail for video ${id}`); continue; }
  if (!YT_WEBP) { fs.copyFileSync(f, path.join(OUT, "media/yt", `${id}.jpg`)); continue; }
  for (const w of YT_WIDTHS) {
    const webp = path.join(CACHE, "yt", `${id}-${w}.webp`);
    if (!fs.existsSync(webp)) execFileSync("cwebp", ["-quiet", "-q", "72", "-resize", String(w), "0", f, "-o", webp]);
    fs.copyFileSync(webp, path.join(OUT, "media/yt", `${id}-${w}.webp`));
  }
}

// The tutorial's article pictures the pages show live in this repository, under etc/doc/images: taken from there
// rather than kept twice
const lost = [];
for (const body of bodies.values()) {
  for (const [rel] of body.matchAll(/site\/(media\/[A-Za-z0-9/._%-]+)/g).map((m) => [m[1]])) {
    const to = path.join(OUT, decodeURIComponent(rel));
    if (fs.existsSync(to)) continue;
    const from = path.join(NATIVE, "etc/doc/images", decodeURIComponent(rel).replace(/^media\/images\//, ""));
    if (fs.existsSync(from)) { fs.mkdirSync(path.dirname(to), { recursive: true }); fs.copyFileSync(from, to); }
    else lost.push(rel);
  }
}
if (lost.length) console.warn(`${lost.length} images the pages ask for are nowhere: ${lost.slice(0, 3).join(", ")}`);

console.log(`built ${pages.map((p) => p.file).join(", ")} in ${PAGES_OUT}, and ${OUT}; ${videos.size} videos`);
