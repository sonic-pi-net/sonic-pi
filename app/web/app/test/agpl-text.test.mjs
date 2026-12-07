// SPDX-License-Identifier: AGPL-3.0-or-later
// Tests for scripts/lib/agpl-text.mjs, which puts the AGPL's full text (the repository's COPYING) at the end of the
// built License page, where the Info dialog's in-page links reach it in the web app and the plugin alike.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { withAgplText, AGPL_ANCHOR } from "../../scripts/lib/agpl-text.mjs";

const COPYING = fs.readFileSync(path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../../../../COPYING"), "utf8");

test("adds the whole of COPYING at the end of the page, under a heading the anchor names", () => {
  const html = withAgplText("<h1>License</h1>\n<p>Sonic Pi is under the AGPL.</p>\n", COPYING);
  assert.ok(html.startsWith("<h1>License</h1>\n<p>Sonic Pi is under the AGPL.</p>\n"));
  const at = html.indexOf(`id="${AGPL_ANCHOR}"`);
  assert.ok(at > 0, "the section has the anchor's id");
  const pre = /<pre>([\s\S]*)<\/pre>\s*$/.exec(html.slice(at));
  assert.ok(pre, "the text is the last thing on the page, in a <pre>");
  const shown = pre[1].replaceAll("&lt;", "<").replaceAll("&gt;", ">").replaceAll("&amp;", "&");
  assert.equal(shown, COPYING.trimEnd(), "every line of COPYING, unchanged once unescaped");
  assert.match(shown, /GNU AFFERO GENERAL PUBLIC LICENSE\s+Version 3, 19 November 2007/);
});

test("escapes the text, so COPYING's <https://…> addresses show as text", () => {
  const html = withAgplText("", "see <https://www.gnu.org/licenses/> & more\n");
  assert.match(html, /<pre>see &lt;https:\/\/www\.gnu\.org\/licenses\/&gt; &amp; more<\/pre>/);
  assert.doesNotMatch(html, /<https:/);
});

test("turns the page's links to COPYING into links to the section, and leaves other links alone", () => {
  const html = withAgplText('<p>The full text is in <a href="COPYING">COPYING</a>. See <a href="LICENSE.md">this</a> and <a href="https://example.com/COPYING">that</a>.</p>\n', "text\n");
  assert.match(html, new RegExp(`<a href="#${AGPL_ANCHOR}">COPYING</a>`));
  assert.match(html, /<a href="LICENSE\.md">this<\/a>/);
  assert.match(html, /<a href="https:\/\/example\.com\/COPYING">that<\/a>/);
});
