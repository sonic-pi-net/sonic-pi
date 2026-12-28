// SPDX-License-Identifier: AGPL-3.0-or-later
// The app in a person's language (app/src/i18n.js): a text looked up by its English, the language chosen from a
// person's own, the texts collected from the source (scripts/lib/tr-scan.mjs) and the translators' files read,
// written and brought up to date (scripts/lib/po.mjs).
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { tr, trc, trn, useLanguage, language, pickLanguage, DEFAULT_LANGUAGE, translateDocument } from "../src/i18n.js";
import { scanJs, scanHtml } from "../../scripts/lib/tr-scan.mjs";
import { parsePo, writePo, mergePo, catalogue, isDone, pluralTable, keyOf } from "../../scripts/lib/po.mjs";
import { template, potFile, languageFiles, languageHeader, readPo } from "../../scripts/lib/lang.mjs";
import { readTs } from "../../scripts/import-ts.mjs";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "../..");

test("with no language loaded a text is its English, its values in their places", () => {
  useLanguage("en", null);
  assert.equal(tr("Run"), "Run");
  assert.equal(tr("%1 of %2", 3, 7), "3 of 7");
  assert.equal(tr("100%"), "100%");
  assert.equal(tr("%1 and %3", "a"), "a and %3");
  assert.equal(trc("sound card", "None"), "None");
});

test("a language's text is used, and may put the values in another order", () => {
  useLanguage("de", { Run: "Ausführen", "%1 of %2": "%2, davon %1", [keyOf("sound card", "None")]: "Keine", None: "Nichts" });
  assert.equal(language(), "de");
  assert.equal(tr("Run"), "Ausführen");
  assert.equal(tr("%1 of %2", 3, 7), "7, davon 3");
  assert.equal(trc("sound card", "None"), "Keine");
  assert.equal(tr("None"), "Nichts");
  assert.equal(tr("Stop"), "Stop", "what the language lacks is English");
  assert.equal(trc("elsewhere", "None"), "None", "a context's text is not another's");
  useLanguage("en", null);
});

test("the language is the one chosen, or English; with the system's chosen, the first of the person's own there is", () => {
  const have = ["en", "de", "pt", "pt-BR", "zh-Hans", "zh-Hant", "zh-Hant-HK"];
  assert.equal(pickLanguage("de", have, ["fr"]), "de");
  assert.equal(DEFAULT_LANGUAGE, "en");
  for (const none of [null, undefined, ""]) assert.equal(pickLanguage(none, have, ["de-DE"]), "en", "nothing chosen: English, whatever the browser asks for");
  assert.equal(pickLanguage("system", have, ["fr-FR", "de-AT", "en"]), "de");
  assert.equal(pickLanguage("system", have, ["pt-PT"]), "pt", "a kind of a language there is falls back to it, as v5");
  assert.equal(pickLanguage("system", have, ["pt-BR"]), "pt-BR");
  assert.equal(pickLanguage("system", have, ["pt_BR"]), "pt-BR", "v5's own way of writing a code");
  assert.equal(pickLanguage("system", have, ["zh-CN"]), "zh-Hans");
  assert.equal(pickLanguage("system", have, ["zh-TW"]), "zh-Hant");
  assert.equal(pickLanguage("system", have, ["zh-HK"]), "zh-Hant");
  assert.equal(pickLanguage("system", have, ["zh-Hant-HK"]), "zh-Hant-HK");
  assert.equal(pickLanguage("system", have, ["fr", "ja"]), "en");
  assert.equal(pickLanguage("ja", have, ["de"]), "en", "a chosen language that has gone is English, not a guess");
  assert.equal(pickLanguage("system", have, ["en-GB", "de"]), "en", "English first among a person's own is English");
});

test("a counted text takes the form its count does: English's two, and as many as a language has", () => {
  useLanguage("en", null);
  const lines = (n) => trn("%1 line", "%1 lines", n), dealt = (n, len) => trn("%2 of %1 card already dealt", "%2 of %1 cards already dealt", len, n);
  assert.deepEqual([0, 1, 2, 21].map(lines), ["0 lines", "1 line", "2 lines", "21 lines"]);
  assert.equal(dealt(3, 7), "3 of 7 cards already dealt");
  const polish = parsePo(writePo({ header: languageHeader("pl"), entries: [{ msgid: "%1 line", plural: "%1 lines", msgstrs: ["%1 wiersz", "%1 wiersze", "%1 wierszy"] }] }));
  useLanguage("pl", catalogue(polish));
  assert.deepEqual([0, 1, 2, 5, 12, 22, 25, 101, 102, 112, 1002, 1012].map(lines).map((s) => s.split(" ")[1]),
    ["wierszy", "wiersz", "wiersze", "wierszy", "wierszy", "wiersze", "wierszy", "wierszy", "wiersze", "wierszy", "wiersze", "wierszy"]);
  assert.equal(dealt(3, 7), "3 of 7 cards already dealt", "one it lacks is English's, by English's rule");
  useLanguage("ja", catalogue({ header: languageHeader("ja"), entries: [{ msgid: "%1 line", plural: "%1 lines", msgstrs: ["%1 行"] }] }));
  assert.deepEqual([1, 5].map(lines), ["1 行", "5 行"]);
  useLanguage("en", null);
});

test("every language's plural rule gives a form it has, for every count", () => {
  for (const code of ["ar", "cs", "de", "fr", "ga", "gd", "is", "ja", "lv", "pl", "pt-BR", "ro", "ru", "sl", "zh-Hans"]) {
    const header = languageHeader(code), forms = Number(/nplurals=(\d)/.exec(header)[1]), table = pluralTable(header);
    assert.equal(table.length, 200);
    assert.deepEqual([...new Set(table)].sort(), Array.from({ length: forms }, (_, i) => String(i)), code);
  }
  assert.throws(() => pluralTable("Plural-Forms: nplurals=2; plural=process.exit();"), /not one/);
});

test("a page's marked elements are translated: their titles and labels, and their text with what is inside it where the language puts it", () => {
  const text = (data) => ({ nodeType: 3, data });
  const made = (attrs, ...childNodes) => ({ nodeType: 1, attrs: { ...attrs }, childNodes, get children() { return this.childNodes.filter((c) => c.nodeType === 1); },
    getAttribute(a) { return this.attrs[a] ?? null; }, setAttribute(a, v) { this.attrs[a] = v; },
    replaceChildren(...to) { this.childNodes = to.filter((t) => t !== "").map((t) => (typeof t === "string" ? text(t) : t)); },
    get said() { return this.childNodes.map((c) => (c.nodeType === 1 ? `<${c.said}>` : c.data)).join(""); } });
  const run = made({ title: "Run the code", "aria-label": "Run", "data-tip-title": "Run" }), log = made({}, text("  Log\n")), box = made({ title: "Scope" }, text("\n  "), made({}, text("Log")), text("\n"));
  const add = made({}, text("Add")), step = made({}, text("Tap "), add, text(" to\n  confirm")), lost = made({}, text("Not "), made({}, text("in it")));
  const root = { documentElement: { lang: "en" }, querySelectorAll: () => [run, log, box, step, add, lost] };
  useLanguage("de", { "Run the code": "Code ausführen", Run: "Ausführen", Log: "Protokoll", Scope: "Oszilloskop", "Tap %1 to confirm": "Zum Bestätigen %1 antippen", Add: "Hinzufügen" });
  translateDocument(root);
  useLanguage("en", null);
  assert.equal(root.documentElement.lang, "de");
  assert.deepEqual(run.attrs, { title: "Code ausführen", "aria-label": "Ausführen", "data-tip-title": "Ausführen" });
  assert.equal(log.said, "Protokoll");
  assert.equal(box.said, "\n  <Log>\n", "an element with only elements in it keeps them as they are");
  assert.equal(box.attrs.title, "Oszilloskop");
  assert.equal(step.said, "Zum Bestätigen <Hinzufügen> antippen");
  assert.equal(step.children[0], add, "the element itself, not a copy: what the page knows of it still holds");
  assert.equal(lost.said, "Not <in it>", "a text the language lacks is left");
});

test("a module's texts are collected: tr and trc, whatever quotes, joined strings, and not what only looks like one", () => {
  const src = [
    'import { tr, trc } from "./i18n.js";',
    'const a = tr("Run"), b = tr(\'Stop all\', x), c = tr(`Plain`);',
    'const d = tr("A long tip, " +\n  "on two lines.", n);',
    'const e = trc("sound card", "None");',
    '// tr("in a comment")',
    'const f = "tr(\\"in a string\\")"; const g = `${tr("In a template")} and tr("not this")`;',
    'const tr2 = el("tr"); row.tr("a method"); const h = /tr\\("x"\\)/.test(s) ? 1 / 2 : tr("After a regex");',
    'const i = tr("Quote \\" and \\u00e9 and\\nline");',
  ].join("\n");
  assert.deepEqual(scanJs(src).map((m) => [m.context, m.text]), [
    [null, "Run"], [null, "Stop all"], [null, "Plain"], [null, "A long tip, on two lines."], ["sound card", "None"],
    [null, "In a template"], [null, "After a regex"], [null, 'Quote " and é and\nline'],
  ]);
  assert.equal(scanJs(src)[3].line, 3);
});

test("a counted text is collected with both its Englishes, and travels through a translators' file", () => {
  const [m] = scanJs('const a = trn("%1 line", "%1 lines", rows.length);');
  assert.deepEqual([m.text, m.plural], ["%1 line", "%1 lines"]);
  assert.throws(() => scanJs('trn("%1 line", many, n)'), /not written out/);
  const pot = parsePo('msgid ""\nmsgstr ""\n\nmsgid "%1 line"\nmsgid_plural "%1 lines"\nmsgstr[0] ""\nmsgstr[1] ""\n');
  const po = parsePo('msgid ""\nmsgstr "Language: de\\n"\n\nmsgid "%1 line"\nmsgid_plural "%1 lines"\nmsgstr[0] "%1 Zeile"\nmsgstr[1] "%1 Zeilen"\n');
  assert.equal(writePo(po), writePo(parsePo(writePo(po))));
  assert.ok(!isDone(pot.entries[0]) && isDone(po.entries[0]));
  assert.deepEqual(mergePo(po, pot).entries[0].msgstrs, ["%1 Zeile", "%1 Zeilen"]);
  const half = parsePo(writePo(po).replace("%1 Zeilen", ""));
  assert.deepEqual(catalogue(half), {}, "one with a form missing is not translated yet");
});

test("a text that is not written out in the call is refused, with its place", () => {
  assert.throws(() => scanJs("const a = 1;\nconst b = tr(name);", "x.js"), /x\.js:2: tr's text is not written out/);
  assert.throws(() => scanJs("tr(`Port ${n} is in use`)", "x.js"), /a value goes in by %1/);
  assert.throws(() => scanJs('tr("Port " + n)', "x.js"), /not written out/);
  assert.throws(() => scanJs('trc("only a context")', "x.js"), /a context and then its text/);
});

test("a page's texts are collected: a marked element's title, labels and its own text, entities read", () => {
  const html = '<!-- <b data-i18n>no</b> --><button id="run" title="Run the code &amp; go" aria-label="Run" style="--i: url(\'a>b\')" data-i18n><svg></svg></button>\n' +
    '<span data-i18n>Log &amp; cues</span><span>Unmarked</span><script>const x = "<p data-i18n>no</p>";</script><div title="Line one&#10;two" data-i18n><p>inner</p></div>';
  assert.deepEqual(scanHtml(html).map((m) => m.text), ["Run the code & go", "Run", "Log & cues", "Line one\ntwo"]);
  const mixed = '<li data-i18n>\n  Tap <svg viewBox="0 0 1 1" aria-label="Share" data-i18n><path d="M0 0"/><g><b>x</b></g></svg><!-- no --> then<br><strong data-i18n>Add</strong></li><p data-i18n> <b>only</b> </p>';
  assert.deepEqual(scanHtml(mixed).map((m) => m.text), ["Tap %1 then%2%3", "Share", "Add"], "an element in a text is a value of it, marked for itself");
});

test("a translators' file is read and written back the same, long and many-lined texts and all", () => {
  const text = ['# a comment', 'msgid ""', 'msgstr ""', '"Language: de\\n"', '"Content-Type: text/plain; charset=UTF-8\\n"', '',
    '#. for the translator', '#: app/src/main.js', '#, fuzzy', 'msgid "Run"', 'msgstr "Ausführen"', '',
    '#: app/src/a.js', '#: app/src/b.js', 'msgctxt "sound card"', 'msgid "None"', 'msgstr ""', '',
    '#: app/src/index.html', 'msgid ""', '"One\\n"', '"two \\"quoted\\"\\ttab"', 'msgstr ""', '"Eins\\n"', '"zwei"', ''].join("\n");
  const po = parsePo(text);
  assert.equal(po.header, "Language: de\nContent-Type: text/plain; charset=UTF-8\n");
  assert.deepEqual(po.entries.map((e) => [e.msgctxt, e.msgid, e.msgstr, e.fuzzy]), [[null, "Run", "Ausführen", true], ["sound card", "None", "", false], [null, 'One\ntwo "quoted"\ttab', "Eins\nzwei", false]]);
  assert.deepEqual(po.entries[1].refs, ["app/src/a.js", "app/src/b.js"]);
  assert.equal(writePo(po), text);
  assert.deepEqual(catalogue(po), { Run: "Ausführen", 'One\ntwo "quoted"\ttab': "Eins\nzwei" }, "what is translated, one needing a look too, as v5 shows them");
});

test("a language's file brought up to the template keeps its translations, takes the new texts and drops the gone", () => {
  const pot = parsePo('msgid ""\nmsgstr ""\n\n#: new.js\nmsgid "Run"\nmsgstr ""\n\nmsgid "New"\nmsgstr ""\n');
  const po = parsePo('# kept\nmsgid ""\nmsgstr "Language: de\\n"\n\n#: old.js\nmsgid "Gone"\nmsgstr "Weg"\n\n#: old.js\n#, fuzzy\nmsgid "Run"\nmsgstr "Ausführen"\n');
  const merged = mergePo(po, pot);
  assert.equal(merged.header, "Language: de\n");
  assert.deepEqual(merged.entries.map((e) => [e.msgid, e.msgstr, e.fuzzy, e.refs]), [["Run", "Ausführen", true, ["new.js"]], ["New", "", false, []]]);
});

test("v5's translations are read from its files: finished and unfinished, the obsolete and the empty left", () => {
  const ts = readTs(`<TS><context><name>A</name>
    <message><source>Run &amp; go</source><translation>Los &amp; weiter</translation></message>
    <message><source>Stop</source><translation type="unfinished">Stopp</translation></message>
    <message><source>Empty</source><translation type="unfinished"></translation></message>
    <message><source>Old</source><translation type="obsolete">Alt</translation></message>
    </context><context><name>B</name><message><source>Stop</source><translation>Halt</translation></message></context></TS>`);
  assert.deepEqual([...ts], [["Run & go", { text: "Los & weiter", finished: true }], ["Stop", { text: "Halt", finished: true }]]);
});

test("the template is what the source says, so a translator sees every marked text (node scripts/gen-pot.mjs)", () => {
  assert.equal(fs.readFileSync(potFile(ROOT), "utf8"), writePo(template(ROOT)));
});

test("every language's file has the template's texts and no others, and its values are the English's", () => {
  const pot = readPo(potFile(ROOT)), keys = pot.entries.map((e) => keyOf(e.msgctxt, e.msgid));
  const marks = (s) => [...s.matchAll(/%\d/g)].map((m) => m[0]).sort().join();
  for (const { code, file } of languageFiles(ROOT)) {
    const po = readPo(file);
    assert.deepEqual(po.entries.map((e) => keyOf(e.msgctxt, e.msgid)), keys, `${code}: run node scripts/gen-pot.mjs --update`);
    for (const e of po.entries) if (e.msgstr && !e.fuzzy) assert.equal(marks(e.msgstr), marks(e.msgid), `${code}: "${e.msgid}" is translated with other values: "${e.msgstr}"`);
    for (const e of po.entries) for (const form of e.plural && !e.fuzzy ? e.msgstrs.filter(Boolean) : []) assert.ok([marks(e.msgid), marks(e.msgid).replace(/%1,?/, "")].includes(marks(form)), `${code}: "${e.plural}" is translated with other values: "${form}"`);   // a form for one, or for two, may say the number in words
  }
});
