// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Tests of generate.mjs on small documents written here: no SBOM is generated and LICENSE.md is not read.
//   node --test app/licence-page/test/generate.test.mjs
// CLOCKWORK_SBOM names another copy of Clockwork's scripts/sbom.mjs than the one in the SuperSonic submodule.
import assert from "node:assert/strict";
import { dirname, join } from "node:path";
import { test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";
import { Components, Texts, brokenLinks, fill, pick, resolveAll, sections, where } from "../generate.mjs";

const here = dirname(fileURLToPath(import.meta.url));
const clockwork = process.env.CLOCKWORK_SBOM ?? join(here, "..", "..", "external", "supersonic", "clockwork", "scripts", "sbom.mjs");
const { ownCopyright } = await import(pathToFileURL(clockwork).href);

const MIT = "Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated documentation files (the \"Software\"), to deal in the Software without restriction.\n\nTHE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND. IN NO EVENT SHALL THE AUTHORS BE LIABLE FOR ANY CLAIM ARISING FROM THE USE OR OTHER DEALINGS IN THE SOFTWARE.\n";
const ISC = "Permission to use, copy, modify, and/or distribute this software for any purpose with or without fee is hereby granted, provided that the above copyright notice and this permission notice appear in all copies.\n";
const file = (name, ids, content) => ({ license: { name: `file: ${name}`, text: { contentType: "text/plain", content }, properties: [{ name: "clockwork:licences", value: ids }] } });
const crate = (name, version, expression, more = {}) => ({ type: "library", name, version, purl: `pkg:cargo/${name}@${version}`, licenses: [{ expression }], ...more });
const usedBy = (value) => ({ properties: [{ name: "clockwork:used-by", value }] });

// The page for some documents ([document, project, copy]) and hand entries: its sections and the problems found.
function page(documents, hand = [], files = {}) {
  const problems = [];
  const components = new Components();
  const projects = new Set(documents.map(([, project]) => project));
  for (const [doc, project, copy] of documents) components.addDocument(doc, project, copy, "0", projects, problems);
  components.addByHand(hand, problems);
  const texts = new Texts(ownCopyright);
  const list = resolveAll(components, texts, (f) => files[f] ?? (problems.push(`${f}: no such file`), ""), problems);
  return { parts: sections(list, texts), problems, list };
}

test("pick: MIT from a choice that offers it, the first otherwise, and one licence for each term joined by AND", () => {
  assert.deepEqual(pick("MIT"), [{ id: "MIT", text: "MIT", label: "MIT", of: null }]);
  assert.deepEqual(pick("Apache-2.0 OR MIT").map((t) => [t.id, t.of]), [["MIT", "Apache-2.0 OR MIT"]]);
  assert.deepEqual(pick("MIT/Apache-2.0").map((t) => [t.id, t.of]), [["MIT", "MIT OR Apache-2.0"]]);
  assert.deepEqual(pick("Zlib OR Apache-2.0").map((t) => t.id), ["Zlib"]);
  assert.deepEqual(pick("(MIT OR Apache-2.0) AND Unicode-3.0").map((t) => t.id), ["MIT", "Unicode-3.0"]);
  // GPL-2.0-or-later code is used under GPL-3.0, and the entry says so
  assert.deepEqual(pick("GPL-2.0-or-later"), [{ id: "GPL-2.0-or-later", text: "GPL-3.0", label: "GPL-2.0-or-later, used under GPL-3.0", of: null }]);
  assert.deepEqual(pick("GPL-3.0-or-later").map((t) => [t.text, t.label]), [["GPL-3.0", "GPL-3.0-or-later"]]);
  assert.deepEqual(pick("Apache-2.0 WITH LLVM-exception").map((t) => t.text), ["Apache-2.0 WITH LLVM-exception"]);
});

test("where: the copies of Sonic Pi a component is in", () => {
  const w = (...copies) => where(new Set(copies));
  assert.equal(w("desktop:macOS", "desktop:Windows", "desktop:Linux", "web", "plugin:macOS", "plugin:Windows"), "all three");
  assert.equal(w("desktop:macOS", "desktop:Windows", "desktop:Linux"), "desktop");
  assert.equal(w("desktop:Linux"), "desktop on Linux");
  assert.equal(w("desktop:Windows", "plugin:Windows"), "desktop and plugin on Windows");
  assert.equal(w("web", "plugin:macOS", "plugin:Windows"), "web app, plugin");
  assert.equal(w("desktop:macOS", "desktop:Linux", "web"), "desktop on macOS and Linux, web app");
  assert.equal(w("plugin:macOS"), "plugin on macOS");
});

test("two crates with the MIT licence share one text, each entry has its own copyright lines, and the text has none", () => {
  const a = crate("alpha", "1.0.0", "MIT", { evidence: { licenses: [file("LICENSE", "MIT", `MIT License\n\nCopyright (c) 2020 Alpha Author\n\n${MIT}`)], copyright: [{ text: "Copyright (c) 2020 Alpha Author" }] } });
  const b = crate("beta", "2.0.0", "Apache-2.0 OR MIT", { evidence: { licenses: [file("LICENSE-MIT", "MIT", `The MIT License (MIT)\n\nCopyright 2021 Beta <b@example.org>\n\n${MIT}`)], copyright: [{ text: "Copyright 2021 Beta <b@example.org>" }] } });
  const { parts, problems } = page([[{ components: [a, b] }, "clockwork", "web"]]);
  assert.deepEqual(problems, []);
  assert.equal(parts.engine,
    "- **alpha** 1.0.0 · [MIT](#t-mit) · web app<br>Copyright (c) 2020 Alpha Author\n" +
    "- **beta** 2.0.0 · [MIT](#t-mit) (of Apache-2.0 OR MIT) · web app<br>Copyright 2021 Beta &lt;b&#64;example.org&gt;");
  assert.equal(parts.texts, `### <a id="t-mit" name="t-mit"></a>MIT License\n\n<details markdown="1"><summary>3 lines</summary>\n\n~~~~\n${MIT.trim()}\n~~~~\n\n</details>`);
});

test("a component with no licence file is given the text other components carry, and it is a problem when none does", () => {
  const withFile = crate("alpha", "1.0.0", "MIT", { evidence: { licenses: [file("LICENSE", "MIT", MIT)] }, authors: [{ name: "Alpha Author" }] });
  const without = { type: "library", name: "Listed", version: "3", licenses: [{ expression: "MIT" }], copyright: "Copyright (c) 2019 Listed Author" };
  const isc = { type: "library", name: "Lonely", version: "1", licenses: [{ expression: "ISC" }] };
  const { parts, problems } = page([[{ components: [withFile, without, isc] }, "clockwork", "web"]]);
  // a package whose files have no copyright line names its authors
  assert.match(parts.engine, /^- \*\*alpha\*\* 1\.0\.0 · \[MIT\]\(#t-mit\) · web app<br>Authors: Alpha Author$/m);
  assert.match(parts.engine, /^- \*\*Listed\*\* 3 · \[MIT\]\(#t-mit\) · web app<br>Copyright \(c\) 2019 Listed Author$/m);
  assert.deepEqual(problems, ["Lonely: ISC, and no component on the page has that licence's text"]);
});

test("a file with more than the licence is a text of its own, named after the component that has it", () => {
  const plain = crate("alpha", "1.0.0", "MIT", { evidence: { licenses: [file("LICENSE", "MIT", MIT)] } });
  const longer = crate("beta", "1.0.0", "MIT", { evidence: { licenses: [file("LICENSE", "MIT", `${MIT}\nThe files below are under other terms, each described in this paragraph, which is long enough to be more than a title or a link above the licence's own words.\n`)] } });
  const { parts } = page([[{ components: [plain, longer] }, "clockwork", "web"]]);
  assert.match(parts.engine, /\*\*alpha\*\* 1\.0\.0 · \[MIT\]\(#t-mit\)/);
  assert.match(parts.engine, /\*\*beta\*\* 1\.0\.0 · \[MIT\]\(#t-mit-2\)/);
  assert.match(parts.texts, /^### <a id="t-mit-2" name="t-mit-2"><\/a>MIT License \(beta\)$/m);
});

test("a plugin crate goes under the part of the plugin's own crates that use it, and one that only builds the plugin is left out", () => {
  const doc = { components: [
    crate("decoder", "1.0.0", "ISC", { ...usedBy("clockwork-audio-decode"), evidence: { licenses: [file("LICENSE", "ISC", ISC)] } }),
    crate("signer", "1.0.0", "ISC", usedBy("sonic-pi-licence")),
    crate("window", "1.0.0", "ISC", usedBy("sonic-pi-plugin")),
    crate("shared", "1.0.0", "ISC", usedBy("clockwork-sys,sonic-pi-plugin")),
    crate("macro", "1.0.0", "ISC", { scope: "excluded" }),
    { type: "library", name: "zstd", version: "1.5.7", licenses: [{ expression: "ISC" }] },
    // the engine's own code, whose version is the engine's commit: listed with no version
    { type: "library", name: "Renderer", version: "abc1234", licenses: [{ expression: "ISC" }], properties: [{ name: "clockwork:own", value: "yes" }] },
    { type: "library", name: "clockwork", version: "abc1234" },
  ] };
  const { list, problems } = page([[doc, "sonic-pi-plugin", "plugin:macOS"], [{ components: [] }, "clockwork", "plugin:macOS"]]);
  assert.deepEqual(problems, []);
  assert.deepEqual(Object.fromEntries(list.map((c) => [c.name, c.part])), { decoder: "engine", Renderer: "plugin", shared: "engine", signer: "licence", window: "plugin", zstd: "web" });
  assert.deepEqual([...list.find((c) => c.name === "Renderer").versions], []);
  assert.deepEqual([...list.find((c) => c.name === "zstd").versions], ["1.5.7"]);
  // the web app's code is in the web app too
  assert.deepEqual([...list.find((c) => c.name === "zstd").copies], ["plugin:macOS", "web"]);
});

test("components.json: an entry's texts and notices are read from the repository, and \"also\" adds a part to a listed component", () => {
  const aubio = { type: "library", name: "aubio", version: "0.4.9", licenses: [{ expression: "ISC" }], copyright: "Copyright (C) 2003 Aubio Author", evidence: { licenses: [file("COPYING", "ISC", ISC)] } };
  const hand = [
    { part: "gui", name: "Widget", version: "2.0", licence: "MIT", texts: [{ id: "MIT", file: "vendor/widget/README", after: "== LICENSE:" }], copies: ["desktop:Windows"] },
    { part: "onset", name: "aubio", also: true },
  ];
  const { parts, problems, list } = page([[{ components: [aubio] }, "sonic-pi-plugin", "plugin:macOS"], [{ components: [] }, "clockwork", "plugin:macOS"]], hand,
    { "vendor/widget/README": `Widget does things.\n\n== LICENSE:\n\nCopyright (c) 2018 Widget Author\n\n${MIT}` });
  assert.deepEqual(problems, []);
  assert.equal(parts.gui, "- **Widget** 2.0 · [MIT](#t-mit) · desktop on Windows<br>Copyright (c) 2018 Widget Author");
  assert.equal(list.find((c) => c.name === "aubio").part, "onset");
  assert.match(parts.onset, /^- \*\*aubio\*\* 0\.4\.9 · \[ISC\]\(#t-isc\) · desktop, plugin on macOS<br>Copyright \(C\) 2003 Aubio Author$/);
  const missing = page([], [{ part: "gui", name: "Gone", licence: "MIT", texts: [{ id: "MIT", file: "vendor/gone/LICENSE" }] }, { part: "onset", name: "nothing", also: true }]);
  assert.deepEqual(missing.problems, ['components.json: nothing is "also", but no document lists a component of that name', "vendor/gone/LICENSE: no such file"]);
});

test("fill puts each section between its markers and leaves the rest of the page alone", () => {
  const before = "# Page\n\nProse.\n\n### Engine\n\n<!-- generated:engine -->\nold\n<!-- /generated:engine -->\n\nMore prose.\n\n<!-- generated:texts -->\n<!-- /generated:texts -->\n";
  const problems = [];
  const after = fill(before, { engine: "- one\n- two", texts: "TEXTS" }, problems);
  assert.equal(after, "# Page\n\nProse.\n\n### Engine\n\n<!-- generated:engine -->\n- one\n- two\n<!-- /generated:engine -->\n\nMore prose.\n\n<!-- generated:texts -->\nTEXTS\n<!-- /generated:texts -->\n");
  assert.deepEqual(problems, []);
  // filling it again changes nothing, which is what --check relies on
  assert.equal(fill(after, { engine: "- one\n- two", texts: "TEXTS" }, problems), after);
  fill(before, { engine: "x", texts: "y", ruby: "z" }, problems);
  fill(before, { texts: "y" }, problems);
  assert.deepEqual(problems, [
    "LICENSE.md has no <!-- generated:ruby --> ... <!-- /generated:ruby --> for the ruby section",
    'LICENSE.md has markers for "engine", which has no components',
  ]);
});

test("brokenLinks names each link within the page that has no place to go", () => {
  assert.deepEqual(brokenLinks('See [MIT](#t-mit) and [GPL](#t-gpl-3-0) and [a site](https://example.org/#x).\n\n### <a id="t-mit" name="t-mit"></a>MIT License\n'), ["t-gpl-3-0"]);
});
