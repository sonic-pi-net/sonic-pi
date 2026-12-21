// SPDX-License-Identifier: AGPL-3.0-or-later
// The app in a person's own language, as native Sonic Pi v5 is (app/gui/utils/sonicpi_i18n.cpp, Qt's tr()).
//
//   tr("Run")                         the text in the language in use; the English itself where there is none
//   tr("%1 of %2", at, count)         %1, %2 ... are the values after the text, as Qt's .arg()
//   trc("sound card", "None")         the same word in a place of its own: translated apart from any other "None"
//   trn("%1 line", "%1 lines", n)     a text that changes with a count: %1 is the count, %2 ... the values after it. A
//                                     language has as many forms of it as it needs (Polish three, Japanese one)
//
// The text given is English and is the message's name: scripts/gen-pot.mjs reads every tr, trc and trn
// in app/src into lang/sonic-pi.pot, and a translator sees exactly that text. So the text is always written out in
// the call (a string, not a name or a sum: gen-pot.mjs refuses anything else), and a value goes in by %1, never by
// joining pieces, since a language may put it elsewhere in the sentence.
//
// The page itself (index.html) marks an element with data-i18n: its text and its title, aria-label, placeholder and
// data-tip-title are then translated as it loads (translateDocument). An element inside the text is a %1, %2 ... of it
// ("Tap %1 to confirm", of Tap <strong>Add</strong> to confirm) and is marked for itself: a language puts it where it goes.
//
// A language is a file of the build, data/lang/<code>.json (scripts/build-lang.mjs, from lang/sonic-pi-<code>.po),
// and the languages there are, are the build's too (__SONIC_PI_LANGUAGES__). The one in use is fetched as this module
// is loaded and before any module that imports it runs, so a text asked for as a module is set up (a table of names)
// is translated like any other. English fetches nothing. A language chosen in the preferences is used the next time
// the app starts, as v5's is.
//
// main.js imports showcase.js before this, and showcase.js does not import it: a showcase's storage is in place
// before the language is read from it.

/** Where the chosen language is kept: a code, or "system" for the first of the person's own languages there is. */
export const LANGUAGE_KEY = "sp-language";
export const SYSTEM = "system";
/** The language until one is chosen: English, while the best of the others has a quarter of the app's texts (a page
 *  half in English is worse than one all in it). SYSTEM once they are ready: each person then has their own, as in v5. */
export const DEFAULT_LANGUAGE = "en";

const CONTEXT = "\u0004";   // gettext's own, between a context and its text
const FORMS = "\u0004plural";   // where a language's file says which of its forms a count takes (scripts/lib/po.mjs)
let messages = null, current = "en";

const fill = (text, args) => (args.length ? text.replace(/%(\d)/g, (all, n) => (Number(n) >= 1 && Number(n) <= args.length ? String(args[Number(n) - 1]) : all)) : text);

// the language's text for a key: one with forms (trn's) is not a text by itself, so its first is given
const own = (key) => { const got = messages?.[key]; return Array.isArray(got) ? got[0] : got; };

/** `text` in the language in use, its %1, %2 ... the values after it. */
export const tr = (text, ...args) => fill(own(text) ?? text, args);
/** As tr, for a text that means something of its own in one place: `context` says where, and is no part of what is shown. */
export const trc = (context, text, ...args) => fill(own(context + CONTEXT + text) ?? text, args);

/** A text that changes with the count `n`: `one` and `many` are the English for one and for any other number. %1 is n, %2 ... the values after it. */
export const trn = (one, many, n, ...args) => {
  const forms = messages?.[one];
  // which form a count takes, by its last two digits once it is past two hundred: every language's rule goes by those
  const at = Array.isArray(forms) ? Number(messages[FORMS]?.[n < 200 ? n : 100 + (n % 100)] ?? 0) : -1;
  return fill((at >= 0 && forms[at]) || (n === 1 ? one : many), [n, ...args]);
};

/** The language in use, as a code ("en", "pt-BR"). */
export const language = () => current;

/** Use `code` and its messages (null: English). For the loader below, and for tests. */
export function useLanguage(code, table) { current = code; messages = table && Object.keys(table).length ? table : null; }

/** The languages this build has, English first: [{ code, translated }], translated the share of the app's texts it has, 0 to 1. */
export const languages = () => [{ code: "en", translated: 1 }, ...(typeof __SONIC_PI_LANGUAGES__ === "undefined" ? [] : __SONIC_PI_LANGUAGES__)];

/** A language's name in the language itself ("Deutsch"), or its code where the browser has no name for it. */
export function languageName(code) {
  try {
    const name = new Intl.DisplayNames([code], { type: "language" }).of(code);
    return name && name !== code ? name.charAt(0).toLocaleUpperCase(code) + name.slice(1) : code;
  } catch { return code; }
}

const norm = (code) => String(code).replace(/_/g, "-").toLowerCase();
// A language asked for, among those there are: itself, or the language it is a kind of (pt-BR: pt), as v5 falls back
const among = (code, have) => {
  const parts = norm(code).split("-");
  for (let n = parts.length; n > 0; n -= 1) {
    const want = parts.slice(0, n).join("-"), found = have.find((h) => norm(h) === want);
    if (found) return found;
  }
  // Chinese is asked for by where it is spoken (zh-TW) and kept by how it is written (zh-Hant)
  if (parts[0] === "zh") {
    const script = /-(hant|tw|hk|mo)\b/.test(norm(code)) ? "zh-hant" : "zh-hans";
    return have.find((h) => norm(h) === script) ?? null;
  }
  return null;
};

/**
 * The language to use. `chosen` is the preference: a code, or "system" for the first of `own`, the person's languages
 * in their order (navigator.languages), that is among `have`; nothing chosen is DEFAULT_LANGUAGE. English where none is.
 */
export function pickLanguage(chosen, have, own = []) {
  chosen = chosen || DEFAULT_LANGUAGE;
  if (chosen !== SYSTEM) return among(chosen, have) ?? "en";
  for (const code of own) { const found = among(code, have); if (found) return found; }
  return "en";
}

const ATTRS = ["title", "aria-label", "placeholder", "data-tip-title"];
/** Translate what the page marks (data-i18n) under `root`, and say on the document which language it is in. The website's
 *  own words are English whatever that is, and their elements say so (lang="en": index.html, scripts/build-site.mjs). */
export function translateDocument(root = document) {
  const doc = root.ownerDocument ?? root;
  if (doc.documentElement) doc.documentElement.lang = current;
  if (!messages) return;
  for (const e of root.querySelectorAll("[data-i18n]")) {
    for (const a of ATTRS) { const v = e.getAttribute(a); if (v) e.setAttribute(a, own(v) ?? v); }
    const inside = [...e.children];
    let at = 0;
    const text = [...e.childNodes].map((c) => (c.nodeType === 1 ? `%${(at += 1)}` : c.nodeType === 3 ? c.data : "")).join("").replace(/\s+/g, " ").trim();
    const said = /[^\s%\d]/.test(text) ? own(text) : null;   // only elements, no words between them: nothing of its own to say
    if (said) e.replaceChildren(...said.split(/(%\d)/).map((s) => (/^%\d$/.test(s) ? inside[s[1] - 1] ?? "" : s)));
  }
}

// The language in use, loaded before any module that imports this one runs
if (typeof document !== "undefined" && typeof fetch === "function") {
  let chosen = null;
  try { chosen = JSON.parse(localStorage.getItem(LANGUAGE_KEY) ?? "null"); } catch {}
  const code = pickLanguage(chosen, languages().map((l) => l.code), globalThis.navigator?.languages ?? []);
  if (code !== "en") {
    try {
      const got = await fetch(new URL(`data/lang/${code}.json`, document.baseURI));
      if (got.ok) useLanguage(code, await got.json());
    } catch {}   // English, then
  }
  translateDocument(document);
}
