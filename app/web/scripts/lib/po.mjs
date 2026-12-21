// SPDX-License-Identifier: AGPL-3.0-or-later
// gettext's .po and .pot files, as far as the app's translations use them (lang/): read, written and merged.
// An entry is { msgctxt, msgid, msgstr, fuzzy, refs: ["file:line"], notes: ["for the translator"], comments: ["# a translator's own"] }.
// A text that changes with a count (i18n.js trn) has plural, its English for more than one, and msgstrs, the language's
// forms of it in the order its header's Plural-Forms counts them; its msgstr stays empty. The first entry of a file,
// with no msgid, is its header.

const unquote = (s) => s.replace(/\\(.)/g, (_, c) => ({ n: "\n", t: "\t", r: "\r" }[c] ?? c));
const quote = (s) => s.replace(/\\/g, "\\\\").replace(/"/g, '\\"').replace(/\t/g, "\\t").replace(/\r/g, "\\r");

/** The key a message is looked up by: its text, or its context and its text (gettext's own separator). */
export const keyOf = (msgctxt, msgid) => (msgctxt ? `${msgctxt}\u0004${msgid}` : msgid);

/** A .po file's text as { header, entries }: the header its first, id-less entry's msgstr. */
export function parsePo(text) {
  const entries = [];
  let e = null, field = null;
  const start = () => (e ??= { msgctxt: null, msgid: null, plural: null, msgstr: "", msgstrs: [], fuzzy: false, refs: [], notes: [], comments: [], flags: [] });
  const put = (text, more = false) => { const at = typeof field === "number" ? e.msgstrs : e; at[field] = (more ? at[field] : "") + text; };
  const end = () => { if (e && e.msgid !== null) entries.push(e); e = null; field = null; };
  for (const raw of text.split(/\r?\n/)) {
    const line = raw.trim();
    if (!line) { end(); continue; }
    if (line.startsWith("#~")) continue;   // an entry no longer used
    if (line.startsWith("#")) {
      if (e && e.msgid !== null) end();   // a comment after a message begins the next one
      start();
      if (line.startsWith("#:")) e.refs.push(...line.slice(2).trim().split(/\s+/).filter(Boolean));
      else if (line.startsWith("#.")) e.notes.push(line.slice(2).trim());
      else if (line.startsWith("#,")) {
        for (const f of line.slice(2).split(",").map((s) => s.trim()).filter(Boolean)) { if (f === "fuzzy") e.fuzzy = true; else e.flags.push(f); }
      } else if (!line.startsWith("#|")) e.comments.push(line);
      continue;
    }
    const m = /^(msgctxt|msgid_plural|msgid|msgstr)(?:\[(\d)\])?\s+"(.*)"$/.exec(line);
    if (m) {
      if ((m[1] === "msgctxt" || m[1] === "msgid") && e && e.msgid !== null) end();
      start();
      field = m[2] !== undefined ? Number(m[2]) : m[1] === "msgid_plural" ? "plural" : m[1];
      put(unquote(m[3]));
      continue;
    }
    const more = /^"(.*)"$/.exec(line);
    if (more && e && field !== null) { put(unquote(more[1]), true); continue; }
    throw new Error(`not a line of a .po file: ${raw}`);
  }
  end();
  const head = entries[0]?.msgid === "" ? entries.shift() : null;
  return { header: head?.msgstr ?? "", headerComments: head?.comments ?? [], entries };
}

const field = (name, s) => {
  const parts = s.split(/(?<=\n)/);
  if (parts.length <= 1) return `${name} "${quote(s).replace(/\n/g, "\\n")}"`;
  return [`${name} ""`, ...parts.map((p) => `"${quote(p).replace(/\n/g, "\\n")}"`)].join("\n");
};

/** { header, entries } as a .po file's text. */
export function writePo({ header, headerComments = [], entries }) {
  const out = [[...headerComments, field("msgid", ""), field("msgstr", header)].join("\n")];
  for (const e of entries) {
    const lines = [...(e.comments ?? []), ...(e.notes ?? []).map((n) => `#. ${n}`), ...(e.refs ?? []).map((r) => `#: ${r}`)];
    const flags = [...(e.fuzzy ? ["fuzzy"] : []), ...(e.flags ?? [])];
    if (flags.length) lines.push(`#, ${flags.join(", ")}`);
    if (e.msgctxt) lines.push(field("msgctxt", e.msgctxt));
    lines.push(field("msgid", e.msgid));
    if (e.plural) lines.push(field("msgid_plural", e.plural), ...(e.msgstrs?.length ? e.msgstrs : ["", ""]).map((t, i) => field(`msgstr[${i}]`, t ?? "")));
    else lines.push(field("msgstr", e.msgstr ?? ""));
    out.push(lines.join("\n"));
  }
  return out.join("\n\n") + "\n";
}

/** A header's "Name: value" lines as an object. */
export const headerFields = (header) => Object.fromEntries(header.split("\n").filter(Boolean).map((l) => { const at = l.indexOf(":"); return [l.slice(0, at), l.slice(at + 1).trim()]; }));

/**
 * A language's file brought up to the template (as msgmerge): the template's messages in its order with its places and
 * notes, each with the translation the file had for it. What the template no longer has is dropped.
 */
export function mergePo(po, pot) {
  const had = new Map(po.entries.map((e) => [keyOf(e.msgctxt, e.msgid), e]));
  const entries = pot.entries.map((t) => {
    const old = had.get(keyOf(t.msgctxt, t.msgid));
    // a text that has gained or lost its forms is another text: what the file had is not a translation of it
    const kept = old && !!old.plural === !!t.plural ? old : null;
    return { ...t, msgstr: kept?.msgstr ?? "", msgstrs: kept?.msgstrs ?? [], fuzzy: !!kept?.fuzzy && isDone(kept), comments: old?.comments ?? [] };
  });
  return { header: po.header, headerComments: po.headerComments, entries };
}

/** Whether a message has a translation: every form of it, for one that has forms. */
export const isDone = (e) => (e.plural ? e.msgstrs.length > 0 && e.msgstrs.every(Boolean) : !!e.msgstr);

// Which form each count takes, from a header's Plural-Forms (its rule is C, which is JavaScript here), for the counts 0
// to 199: every language's rule goes by a count's last two digits past that, so the page needs no rule, only this
// (app/src/i18n.js trn). As text, a digit a count.
export function pluralTable(header) {
  const said = headerFields(header)["Plural-Forms"] ?? "nplurals=2; plural=n != 1;";
  const rule = /plural\s*=\s*([^;]+)/.exec(said)?.[1] ?? "n != 1";
  if (!/^[n\d\s%=!<>&|?:()]+$/.test(rule)) throw new Error(`a plural rule that is not one: ${rule}`);
  const form = new Function("n", `return Number(${rule});`);
  return Array.from({ length: 200 }, (_, n) => form(n)).join("");
}

/** What the page loads for a language: every translated message by its key, one with forms as the list of them. One marked as needing a look is in, as native Sonic Pi v5 shows them. */
export function catalogue(po) {
  const done = po.entries.filter(isDone), table = Object.fromEntries(done.map((e) => [keyOf(e.msgctxt, e.msgid), e.plural ? e.msgstrs : e.msgstr]));
  if (done.some((e) => e.plural)) table[PLURAL_TABLE] = pluralTable(po.header);
  return table;
}
const PLURAL_TABLE = "\u0004plural";   // i18n.js FORMS
