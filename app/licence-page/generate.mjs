// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Writes the generated sections of LICENSE.md: the third-party components of every copy of Sonic Pi (the desktop app
// on macOS, Windows and Linux, the web app, the plugin on macOS and Windows), each listed once with its licence and
// its copyright notice, and then each licence's text once. The MIT, BSD and Apache licences each require their text
// and the component's copyright notice to go with a binary, and LICENSE.md is the page all three products show.
//
//   node app/licence-page/generate.mjs            rewrite the generated sections of LICENSE.md
//   node app/licence-page/generate.mjs --check    exit with an error if LICENSE.md is not what this would write
//   node app/licence-page/generate.mjs --covers <document>...
//                                                 exit with an error if a build's SBOM document lists a component
//                                                 that LICENSE.md does not (the Plugin workflow gives it the
//                                                 documents of the build it has just made)
//   --root <dir>        the repository (default: the one this file is in)
//   --clockwork <file>  Clockwork's scripts/sbom.mjs (default: the copy in the SuperSonic submodule)
//   --documents <dir>   keep the SBOM documents it reads there (default: a temporary folder)
//
// Where the components come from:
// - The engine, the web app's packages and the plugin: SBOM documents that Clockwork's scripts/sbom.mjs writes from
//   the component lists (Clockwork's, SuperSonic's, and the plugin's in app/plugin/docs/components.cdx.json), with
//   --notices, which adds each component's licence files and copyright lines. BUILDS below gives the options of each
//   build. The documents are written from the lists and lockfiles alone, so this needs no build, but it does need the
//   submodules, `npm ci` in app/web and app/external/supersonic, and cargo (which fetches the crates).
// - The desktop app's GUI, Ruby server and aubio_onset have no SBOM yet. components.json, beside this file, lists
//   their components by hand, and the components of the web app that no list has.
//
// LICENSE.md holds a pair of markers for each section, <!-- generated:NAME --> and <!-- /generated:NAME -->. The
// headings and the prose around them are written by hand. NAME is a part of Sonic Pi (PARTS below) or "texts".
//
// The AGPL's own text is not written here: COPYING holds it, and the pages built from LICENSE.md add it
// (app/web/scripts/lib/agpl-text.mjs, app/server/ruby/bin/qt-doc.rb).
import { execFileSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

// ---------------------------------------------------------------------------
// What is built, and where each component goes
// ---------------------------------------------------------------------------

const DESKTOP = ["desktop:macOS", "desktop:Windows", "desktop:Linux"];
const PLUGIN = ["plugin:macOS", "plugin:Windows"];

// The parts of Sonic Pi, in the order of the page: [marker name, the copies of Sonic Pi the part is in]. A component
// that several parts use is listed under the first of them.
export const PARTS = [
  ["engine", [...DESKTOP, "web", ...PLUGIN]],
  ["gui", DESKTOP],
  ["ruby", DESKTOP],
  ["onset", DESKTOP],
  ["web", ["web", ...PLUGIN]],
  ["plugin", PLUGIN],
  ["licence", PLUGIN],
];

// Each build the documents are written for: the project whose list is read, Clockwork's target names with the copy
// of Sonic Pi each is, and the engine's CMake options where they differ from Clockwork's defaults.
// - desktop: app/external/CMakeLists.txt builds SuperSonic with Link and Link Audio, and without plugin hosting.
// - plugin: app/plugin/.cargo/config.toml (CLOCKWORK_SYS_CMAKE_ARGS) and Clockwork's rust/clockwork-sys/build.rs,
//   which builds the engine as a library: no Rust umbrella and no plugin hosting.
// --covers checks these against a real build.
const BUILDS = [
  { root: "app/external/supersonic", variant: "desktop",
    targets: { "macos-arm64": "desktop:macOS", "macos-x64": "desktop:macOS", "windows-x64": "desktop:Windows", "linux-x64": "desktop:Linux", "linux-arm64": "desktop:Linux" },
    options: ["CLOCKWORK_LINK=ON", "CLOCKWORK_LINK_AUDIO=ON", "CLOCKWORK_PLUGINS=OFF"] },
  { root: "app/external/supersonic", targets: { web: "web" }, options: [] },
  { root: "app/plugin", variant: "plugin",
    targets: { "macos-arm64": "plugin:macOS", "macos-x64": "plugin:macOS", "windows-x64": "plugin:Windows", "windows-arm64": "plugin:Windows" },
    options: ["CLOCKWORK_DEVICE=OFF", "CLOCKWORK_MIDI=OFF", "CLOCKWORK_GAMEPAD=ON", "CLOCKWORK_OSC=OFF", "CLOCKWORK_LINK=OFF", "CLOCKWORK_LINK_AUDIO=OFF", "CLOCKWORK_RUST=OFF", "CLOCKWORK_PLUGINS=OFF"] },
];

// The projects whose documents hold the engine's components.
const ENGINE_PROJECTS = new Set(["clockwork", "supersonic"]);
// The plugin's own crates, and the part each is: a crate from crates.io goes where the crates that use it are
// (Clockwork's script names them in clockwork:used-by).
const PLUGIN_CRATE_PARTS = [[/^clockwork-/, "engine"], [/^sonic-pi-licence$/, "licence"], [/./, "plugin"]];
// The entries of the plugin's list that are the web app's code, which the plugin's page also runs. The web app has no
// list of its own yet.
const WEB_APP = new Set(["mruby", "prism", "zstd", "QR Code generator", "zlib", "Emscripten system libraries", "musl",
  "LLVM runtime libraries (libc++, libc++abi, compiler-rt, libunwind)", "dlmalloc"]);
// Not listed: Hack, the font, which LICENSE.md's prose covers, and JUCE, which is in the documents inside Smoothie,
// the fork of four of its modules that Clockwork builds and the page lists.
const NOT_LISTED = new Set(["Hack", "JUCE"]);
// A component whose licence file says more than its notice and the licence: the page shows the licence's standard
// text for it. Smoothie's file also describes the fork, in words that make no sense without its copyright lines, which
// the entry has.
const STANDARD_TEXT = new Set(["Smoothie"]);
// A component the page gives no version of its own: it is a fork of the component named here, and says so.
const FORK_OF = { Smoothie: "JUCE" };
// The licence texts LICENSE.md's prose links to, which the page has whether or not a component uses them, each first
// of its licence (so its anchor is t-<licence>, with no number).
const PROSE_TEXTS = [
  { id: "GPL-3.0", file: "app/external/aubio-0.4.9/COPYING" },
  { id: "EPL-2.0", file: "etc/synthdefs/designs/overtone/sonic-pi/LICENSE" },
  { id: "Hack", file: "app/web/web/fonts/Hack-License.md" },
];

// ---------------------------------------------------------------------------
// Licences
// ---------------------------------------------------------------------------

const NAMES = {
  "GPL-3.0": "GNU General Public License v3", "LGPL-3.0": "GNU Lesser General Public License v3",
  "LGPL-2.1": "GNU Lesser General Public License v2.1", MIT: "MIT License", "Apache-2.0": "Apache License 2.0",
  "Apache-2.0 WITH LLVM-exception": "Apache License 2.0 with LLVM Exception", "MPL-2.0": "Mozilla Public License 2.0",
  "BSD-3-Clause": "BSD 3-Clause License", "BSD-2-Clause": "BSD 2-Clause License", ISC: "ISC License",
  "Unicode-3.0": "Unicode License v3", Zlib: "zlib License", Ruby: "Ruby License", Scintilla: "Scintilla License",
  "EPL-2.0": "Eclipse Public License 2.0", "CC0-1.0": "CC0 1.0 Universal", "BSL-1.0": "Boost Software License 1.0",
  Hack: "Hack: MIT License and Bitstream Vera License", Rouge: "Rouge: MIT License and BSD 2-Clause License",
  libgit2: "libgit2: GNU GPL v2 with a linking exception, and the licences of the code it bundles",
  "OFL-1.1": "SIL Open Font License 1.1", LTC: "Linearly Transformed Cosines: BSD 2-Clause License with a reference to the paper",
};
// The order of the texts on the page. A licence that is not here comes after these, by name.
const ORDER = ["GPL-3.0", "LGPL-3.0", "LGPL-2.1", "MIT", "Apache-2.0", "Apache-2.0 WITH LLVM-exception", "MPL-2.0",
  "BSD-3-Clause", "BSD-2-Clause", "ISC", "Unicode-3.0", "Zlib", "Ruby", "Scintilla", "EPL-2.0", "Hack", "OFL-1.1", "Rouge", "libgit2", "LTC"];
// Texts shown whole. Any other text is shown without the copyright lines above its terms, since several components
// share it and each component's lines are in its entry.
const WHOLE = new Set(["GPL-3.0", "LGPL-3.0", "LGPL-2.1", "MPL-2.0", "EPL-2.0", "Hack", "OFL-1.1", "Rouge", "libgit2", "LTC"]);
// A dedication to the public domain, which asks for no notice: the entry names it and the page has no text for it.
const NO_TEXT = new Set(["CC0-1.0"]);

// Splits a licence expression at its top-level ANDs or ORs.
function splitAt(expression, word) {
  const parts = [];
  let depth = 0, from = 0;
  const re = new RegExp(`[()]|\\s+${word}\\s+`, "g");
  for (let m; (m = re.exec(expression)); ) {
    if (m[0] === "(") depth++;
    else if (m[0] === ")") depth--;
    else if (depth === 0) { parts.push(expression.slice(from, m.index)); from = re.lastIndex; }
  }
  parts.push(expression.slice(from));
  return parts.map((p) => p.trim().replace(/^\((.*)\)$/, "$1").trim());
}

// Returns the licences a component is used under, from its SPDX expression: one for each term joined by AND. From a
// term that offers several (OR), it is MIT where that is offered and the first otherwise, with `of` the choice it was
// made from. Each has the licence whose text the page shows (`text`: GPL-2.0-or-later code is used under GPL-3.0,
// and one text serves a GNU licence's -only and -or-later) and the words the entry shows (`label`).
export function pick(expression) {
  return splitAt(expression.replace(/\s*\/\s*/g, " OR "), "AND").map((term) => {
    const options = splitAt(term, "OR");
    const id = options.includes("MIT") ? "MIT" : options[0];
    const base = id.replace(/-(only|or-later)$/, "");
    const text = id === "GPL-2.0-or-later" ? "GPL-3.0" : base;
    return { id, text, label: id === "GPL-2.0-or-later" ? "GPL-2.0-or-later, used under GPL-3.0" : id, of: options.length > 1 ? options.join(" OR ") : null };
  });
}

// ---------------------------------------------------------------------------
// Licence texts, each once
// ---------------------------------------------------------------------------

const flatten = (t) => t.replace(/[“”]/g, '"').replace(/[‘’]/g, "'").replace(/\s+/g, " ").toLowerCase().trim();
const isTitle = (l) => /^\s*(the\s+)?mit\s+licen[cs]e(\s*\(mit\))?\s*$/i.test(l);

export class Texts {
  // ownCopyright: Clockwork's function, which returns the copyright lines above a licence's terms.
  constructor(ownCopyright) {
    this.ownCopyright = ownCopyright;
    this.byKey = new Map();
  }
  // A text without the copyright lines above its terms and without a title line: what two components' copies of one
  // licence have in common.
  body(raw) {
    const own = new Set(this.ownCopyright(raw));
    return raw.replace(/\r/g, "").split("\n")
      .filter((l) => !own.has(l.replace(/^[\s*#/-]+/, "").trim()) && !isTitle(l))
      .join("\n").replace(/\n{3,}/g, "\n\n").trim();
  }
  // The MIT licence's terms in a file that holds little else. Two such files are one text, whatever project name or
  // link each has above the terms. A file that adds other terms (Rouge's adds a BSD licence, musl's lists files under
  // other licences) is a text of its own.
  mitTerms(raw) {
    const terms = flatten(raw).match(/permission is hereby granted.*?dealings in the software/)?.[0];
    if (!terms) return null;
    const rest = flatten(this.body(raw)).replace(terms, "").replace(/https?:\S+/g, "").trim();
    return rest.length <= 120 ? terms : null;
  }
  // Adds a component's copy of a licence, and returns the text it is: one that is already here when the words match.
  add(id, raw, user) {
    const key = `${id}\u0000${(id === "MIT" && this.mitTerms(raw)) || flatten(this.body(raw))}`;
    if (!this.byKey.has(key)) this.byKey.set(key, { id, text: WHOLE.has(id) ? raw.replace(/\r/g, "").trim() : this.body(raw), users: [], fixed: false });
    const text = this.byKey.get(key);
    if (user && !text.users.includes(user)) text.users.push(user);
    return text;
  }
  // The text of a licence that the most components have: the one a component with no licence file of its own is
  // given.
  standard(id) {
    return [...this.byKey.values()].filter((t) => t.id === id).sort((a, b) => b.fixed - a.fixed || b.users.length - a.users.length)[0];
  }
  // The texts in page order, each with its anchor and title. The first text of a licence has the anchor t-<licence>;
  // another wording of it has a number, and names the components that use it.
  inOrder() {
    const rank = (t) => (ORDER.includes(t.id) ? ORDER.indexOf(t.id) : ORDER.length);
    const first = (t) => t.users[0]?.name.toLowerCase() ?? "";
    const all = [...this.byKey.values()].filter((t) => t.users.length || t.fixed).sort((a, b) =>
      rank(a) - rank(b) || (a.id < b.id ? -1 : a.id > b.id ? 1 : 0) || b.fixed - a.fixed || b.users.length - a.users.length || (first(a) < first(b) ? -1 : 1));
    const count = new Map();
    for (const t of all) {
      const n = (count.get(t.id) ?? 0) + 1;
      count.set(t.id, n);
      t.anchor = `t-${t.id.toLowerCase().replace(/[^a-z0-9]+/g, "-")}${n > 1 ? `-${n}` : ""}`;
      const who = t.users.slice(0, 3).map((u) => u.name).join(", ") + (t.users.length > 3 ? ", …" : "");
      t.title = (NAMES[t.id] ?? t.id) + (n > 1 ? ` (${who})` : "");
    }
    return all;
  }
}

// ---------------------------------------------------------------------------
// Components
// ---------------------------------------------------------------------------

const flat = (cs) => (cs ?? []).flatMap((c) => [c, ...flat(c.components)]);
const property = (c, name) => c.properties?.find((p) => p.name === `clockwork:${name}`)?.value;
const isPackage = (c) => /^pkg:(cargo|npm)\//.test(c.purl ?? "");
const expressionOf = (c) => (c.licenses ?? []).map((l) => l.expression ?? l.license?.id ?? l.license?.name).join(" AND ");

// The components of the page, each once: a package by its name and version, anything else by its name.
export class Components {
  constructor() {
    this.byKey = new Map();
    // The crates that build a copy of Sonic Pi and are not in it (scope "excluded"), which the page does not list.
    this.buildOnly = new Set();
  }
  note(key, name, part, copies, source) {
    if (!this.byKey.has(key)) this.byKey.set(key, { name, parts: new Set(), copies: new Set(), versions: new Set(), ...source });
    const c = this.byKey.get(key);
    c.parts.add(part);
    for (const x of copies) c.copies.add(x);
    return c;
  }
  // Adds the components of one SBOM document. `project` is the project the document is for, `copy` the copy of Sonic
  // Pi its target is, `ownVersion` the version the documents were written with (a component that is the project's own
  // code has it, and the page shows none), `skip` the names of the projects themselves.
  addDocument(doc, project, copy, ownVersion, skip, problems) {
    for (const c of flat(doc.components)) {
      if (c.scope === "excluded") this.buildOnly.add(`${c.name}@${c.version}`);
      if (c.scope === "excluded" || skip.has(c.name) || NOT_LISTED.has(c.name)) continue;
      const engine = ENGINE_PROJECTS.has(project);
      let parts, copies = [copy];
      if (engine) parts = ["engine"];
      else if (/^pkg:cargo\//.test(c.purl ?? "")) {
        const users = (property(c, "used-by") ?? "").split(",").filter(Boolean);
        if (!users.length) { problems.push(`${c.name} ${c.version}: no clockwork:used-by, so no part of the plugin to list it under`); continue; }
        parts = users.map((u) => PLUGIN_CRATE_PARTS.find(([re]) => re.test(u))[1]);
      } else if (/^pkg:npm\//.test(c.purl ?? "") || WEB_APP.has(c.name)) { parts = ["web"]; copies = [copy, "web"]; }
      else parts = ["plugin"];
      for (const part of parts) {
        const entry = this.note(isPackage(c) ? `${c.name}@${c.version}` : c.name, c.name, part, copies, { sbom: c });
        const inner = FORK_OF[c.name] && c.components?.find((x) => x.name === FORK_OF[c.name]);
        if (inner) entry.versions.add(`from ${inner.name} ${inner.version}`);
        // A project's own code (clockwork:own) has the project's version, which in a pinned project is its commit: the
        // page gives none, or it would change with every commit of the engine.
        else if (c.version && c.version !== ownVersion && !property(c, "own")) entry.versions.add(c.version);
      }
    }
  }
  // Adds the entries of components.json. An entry with `also` adds its part and copies to a component a document
  // has (aubio: the plugin's list has it, and the desktop's aubio_onset is built from it).
  addByHand(entries, problems) {
    for (const e of entries) {
      const copies = e.copies ?? DESKTOP;
      if (e.also) {
        const c = this.byKey.get(e.name);
        if (!c) { problems.push(`components.json: ${e.name} is "also", but no document lists a component of that name`); continue; }
        c.parts.add(e.part);
        for (const x of copies) c.copies.add(x);
        continue;
      }
      const c = this.note(e.name, e.name, e.part, copies, { hand: e });
      if (e.version) c.versions.add(e.version);
    }
  }
}

// Cuts a part out of a file that holds more than a licence: from the first `from` (included), or after the first
// `after`, up to the next `to`.
function cut(text, { from, after, to }, where, problems) {
  let at = 0;
  if (from ?? after) {
    at = text.indexOf(from ?? after);
    if (at < 0) { problems.push(`${where}: no "${from ?? after}"`); return text; }
    if (after) at += after.length;
  }
  const end = to ? text.indexOf(to, at) : -1;
  return text.slice(at, end < 0 ? undefined : end);
}

// Works out each component's entry: the licences it is used under, the text of each, and its copyright lines.
// `read` reads a file of the repository. Returns the components sorted by name.
export function resolveAll(components, texts, read, problems) {
  const list = [...components.byKey.values()].sort((a, b) => {
    const x = a.name.toLowerCase(), y = b.name.toLowerCase();
    return x < y ? -1 : x > y ? 1 : [...a.versions].join() < [...b.versions].join() ? -1 : 1;
  });
  const wanted = [];   // [component, term]: a licence with no file in the component, given a standard text below
  for (const c of list) {
    c.terms = [];
    if (c.sbom) {
      const s = c.sbom;
      const files = (s.evidence?.licenses ?? []).map((l) => ({ ids: (l.license.properties?.[0]?.value ?? "").split(",").filter(Boolean), content: l.license.text.content }));
      for (const term of pick(expressionOf(s))) {
        const need = term.id.split(" WITH ");
        const match = files.filter((f) => need.every((id) => f.ids.includes(id.replace(/-(only|or-later)$/, ""))));
        if (match.length && !STANDARD_TEXT.has(c.name)) term.textOf = texts.add(term.text, match.map((f) => f.content).join("\n\n"), c);
        else if (!NO_TEXT.has(term.text)) wanted.push([c, term]);
        c.terms.push(term);
      }
      const names = (s.authors ?? []).map((a) => a.name);
      if (!names.length && s.author) names.push(s.author);
      // A package with no copyright line in its files: the page names its authors, and not a notice it never wrote.
      c.copyright = s.copyright ? [s.copyright]
        : s.evidence?.copyright?.length ? s.evidence.copyright.map((x) => x.text)
        : names.length ? [`Authors: ${names.join(", ")}`] : [];
    } else {
      const e = c.hand;
      const raws = [];
      for (const t of e.texts ?? []) {
        const raw = cut(read(t.file), t, `${e.name}: ${t.file}`, problems);
        raws.push(raw);
        c.terms.push({ id: t.id, text: t.id, label: t.id, of: null, textOf: texts.add(t.id, raw, c) });
      }
      for (const id of e.standard ?? []) {
        const term = { id, text: id, label: id, of: null };
        c.terms.push(term);
        wanted.push([c, term]);
      }
      c.label = e.licence;
      c.copyright = e.copyright ?? [...new Set([...raws, ...(e.notices ?? []).map((f) => read(f))].flatMap((t) => texts.ownCopyright(t)))];
    }
  }
  for (const [c, term] of wanted) {
    term.textOf = texts.standard(term.text);
    if (!term.textOf) { problems.push(`${c.name}: ${term.id}, and no component on the page has that licence's text`); continue; }
    if (!term.textOf.users.includes(c)) term.textOf.users.push(c);
  }
  for (const c of list) c.part = PARTS.map(([name]) => name).find((name) => c.parts.has(name));
  return list;
}

// ---------------------------------------------------------------------------
// The page
// ---------------------------------------------------------------------------

// Says which copies of Sonic Pi a component is in, for an entry whose copies are not all of its part's.
export function where(copies) {
  const os = (all) => all.filter((x) => copies.has(x)).map((x) => x.split(":")[1]);
  const d = os(DESKTOP), p = os(PLUGIN), w = copies.has("web");
  if (d.length === DESKTOP.length && w && p.length === PLUGIN.length) return "all three";
  if (d.length && p.length && !w && d.join() === p.join()) return `desktop and plugin on ${d.join(" and ")}`;
  const on = (xs, all) => (xs.length === all.length ? "" : ` on ${xs.join(" and ")}`);
  return [d.length ? `desktop${on(d, DESKTOP)}` : "", w ? "web app" : "", p.length ? `plugin${on(p, PLUGIN)}` : ""].filter(Boolean).join(", ");
}

// Text from a file, as Markdown that shows it as written. The @ of an e-mail address is written as an entity, so that
// no renderer makes the address a link.
const md = (s) => String(s).replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;").replaceAll("@", "&#64;").replace(/([\\`*_[\]])/g, "\\$1");

function entry(c, partCopies) {
  const link = (term, label) => (term.textOf ? `[${md(label)}](#${term.textOf.anchor})` : md(label));
  let licence;
  if (c.hand) {
    licence = c.terms.length === 1 ? link(c.terms[0], c.label) : c.terms.length ? c.terms.map((t) => link(t, t.id)).join(" and ") : md(c.label);
  } else {
    licence = c.terms.map((t) => link(t, t.label) + (t.of ? ` (of ${md(t.of)})` : "")).join(" and ");
  }
  const same = c.copies.size === partCopies.length && partCopies.every((x) => c.copies.has(x));
  const versions = [...c.versions].sort().join(", ");
  return `- **${md(c.name)}**${versions ? ` ${md(versions)}` : ""} · ${licence}${same ? "" : ` · ${where(c.copies)}`}${c.copyright.map((l) => `<br>${md(l)}`).join("")}`;
}

// A licence's text as a section: a heading the entries link to, and the text, folded away, exactly as written. The
// anchor has a name as well as an id, because the desktop's QTextBrowser scrolls to <a name>. markdown="1" tells
// Kramdown, which builds the desktop's page, to read the Markdown inside the <details>.
function textSection(t) {
  const fence = "~".repeat(Math.max(4, ...[...t.text.matchAll(/^~+/gm)].map((m) => m[0].length + 1)));
  return `### <a id="${t.anchor}" name="${t.anchor}"></a>${md(t.title)}\n\n<details markdown="1"><summary>${t.text.split("\n").length} lines</summary>\n\n${fence}\n${t.text}\n${fence}\n\n</details>`;
}

// Returns the generated sections by marker name: a list for each part that has components, and "texts".
export function sections(list, texts) {
  const shown = texts.inOrder();
  const out = {};
  for (const [name, copies] of PARTS) {
    const entries = list.filter((c) => c.part === name);
    if (entries.length) out[name] = entries.map((c) => entry(c, copies)).join("\n");
  }
  out.texts = shown.map(textSection).join("\n\n");
  return out;
}

const marker = (name) => new RegExp(`(<!-- generated:${name} -->)[\\s\\S]*?(<!-- /generated:${name} -->)`);

// Returns LICENSE.md with each section between its markers. A section with no markers in the page is a problem, and
// so is a pair of markers with no section.
export function fill(page, parts, problems) {
  for (const [name, text] of Object.entries(parts)) {
    if (!marker(name).test(page)) { problems.push(`LICENSE.md has no <!-- generated:${name} --> ... <!-- /generated:${name} --> for the ${name} section`); continue; }
    page = page.replace(marker(name), (_, open, close) => `${open}\n${text}\n${close}`);
  }
  for (const m of page.matchAll(/<!-- generated:([a-z]+) -->/g)) if (!(m[1] in parts)) problems.push(`LICENSE.md has markers for "${m[1]}", which has no components`);
  return page;
}

// Every link of the page to a place within it must have that place.
export function brokenLinks(page) {
  const anchors = new Set([...page.matchAll(/<a id="([^"]+)"/g)].map((m) => m[1]));
  return [...new Set([...page.matchAll(/\]\(#([^)]+)\)/g)].map((m) => m[1]))].filter((a) => !anchors.has(a));
}

// ---------------------------------------------------------------------------
// Running it
// ---------------------------------------------------------------------------

function fail(problems) {
  for (const p of problems) console.error(`licence-page: ${p}`);
  process.exit(1);
}

// Writes the SBOM documents of every build in BUILDS to `out`, and returns [document, project, copy] for each.
function writeDocuments(root, clockwork, out, version) {
  const read = [];
  for (const b of BUILDS) {
    for (const [target, copy] of Object.entries(b.targets)) {
      const args = [clockwork, "--root", join(root, b.root), "target", target, out, version, "--notices",
        ...(b.variant ? ["--variant", b.variant] : []), ...b.options.flatMap((o) => ["--option", o])];
      try {
        execFileSync(process.execPath, args, { stdio: ["ignore", "pipe", "inherit"] });
      } catch (e) {
        process.exit(e.status ?? 1);   // Clockwork's script has printed why
      }
      const suffix = `-${target}${b.variant ? `-${b.variant}` : ""}.cdx.json`;
      for (const f of readdirSync(out).filter((f) => f.endsWith(suffix))) {
        const entry = [JSON.parse(readFileSync(join(out, f), "utf8")), f.slice(0, -suffix.length), copy, f];
        if (!read.some((r) => r[3] === f)) read.push(entry);
      }
    }
  }
  return read;
}

async function main() {
  const here = dirname(fileURLToPath(import.meta.url));
  const argv = process.argv.slice(2);
  const take = (name) => {
    const at = argv.indexOf(name);
    if (at < 0) return null;
    if (argv[at + 1] === undefined) fail([`${name} takes a value`]);
    return argv.splice(at, 2)[1];
  };
  const flag = (name) => (argv.includes(name) ? (argv.splice(argv.indexOf(name), 1), true) : false);
  const root = resolve(take("--root") ?? join(here, "..", ".."));
  const clockwork = resolve(take("--clockwork") ?? join(root, "app", "external", "supersonic", "clockwork", "scripts", "sbom.mjs"));
  const kept = take("--documents");
  const check = flag("--check");
  const covers = flag("--covers") ? argv.splice(0) : null;
  if (argv.length) fail([`unknown argument ${argv[0]}`]);
  if (!existsSync(clockwork) || !readFileSync(clockwork, "utf8").includes("--notices")) {
    fail([`${clockwork} has no --notices option: update SuperSonic's Clockwork pin, or pass --clockwork <path to a newer scripts/sbom.mjs>`]);
  }
  const { ownCopyright } = await import(pathToFileURL(clockwork).href);
  const pagePath = join(root, "LICENSE.md");
  const problems = [];
  // A file components.json names that is not there is a problem to report with the others, not a crash.
  const read = (f) => {
    if (existsSync(join(root, f))) return readFileSync(join(root, f), "utf8");
    problems.push(`${f}: no such file`);
    return "";
  };

  const out = kept ? resolve(kept) : mkdtempSync(join(tmpdir(), "licence-page-"));
  mkdirSync(out, { recursive: true });
  const ownVersion = "0";
  const components = new Components();
  try {
    const documents = writeDocuments(root, clockwork, out, ownVersion);
    const projects = new Set(documents.map(([, project]) => project));
    for (const [doc, project, copy] of documents) components.addDocument(doc, project, copy, ownVersion, projects, problems);
  } finally {
    if (!kept) rmSync(out, { recursive: true, force: true });
  }
  components.addByHand(JSON.parse(readFileSync(join(here, "components.json"), "utf8")), problems);
  const texts = new Texts(ownCopyright);
  for (const t of PROSE_TEXTS) texts.add(t.id, read(t.file), null).fixed = true;
  const list = resolveAll(components, texts, read, problems);
  const page = fill(readFileSync(pagePath, "utf8"), sections(list, texts), problems);
  for (const a of brokenLinks(page)) problems.push(`LICENSE.md links to #${a}, which is not on the page`);
  if (problems.length) fail(problems);

  if (covers) {
    const missing = [];
    for (const f of covers) {
      for (const c of flat(JSON.parse(readFileSync(f, "utf8")).components)) {
        // A build's own documents are written without --notices, so they do not mark the crates that only build it.
        if (c.scope === "excluded" || components.buildOnly.has(`${c.name}@${c.version}`) || NOT_LISTED.has(c.name) || /^(clockwork|supersonic)$/.test(c.name)) continue;
        const on = components.byKey.get(isPackage(c) ? `${c.name}@${c.version}` : c.name);
        if (!on) missing.push(`${f}: ${c.name} ${c.version ?? ""} is in this build and not on the License page`);
      }
    }
    if (missing.length) fail(missing);
    console.log(`licence-page: LICENSE.md lists every component of ${covers.length} document${covers.length === 1 ? "" : "s"}`);
    return;
  }
  if (check) {
    if (page !== readFileSync(pagePath, "utf8")) fail(["LICENSE.md is out of date: run node app/licence-page/generate.mjs and commit the result"]);
    console.log("licence-page: LICENSE.md is up to date");
    return;
  }
  writeFileSync(pagePath, page);
  console.log(`licence-page: LICENSE.md, ${list.length} components and ${texts.inOrder().length} licence texts`);
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) await main();
