// SPDX-License-Identifier: AGPL-3.0-or-later
// Themes, as native Sonic Pi does them: a port of app/gui/model/sonicpitheme.cpp.
// A scheme is a map of named colours (web/theme/themes.json, read out of the
// native source by scripts/gen-themes.mjs). Every colour the page uses goes
// through the same global transforms native applies — invert, hue spread,
// hue rotation, monochrome — and lands as a CSS custom property named after
// its native key: --Foreground, --SymbolForeground, --Scope ...

import { FLASH_BRIGHTNESS } from "./flash.js";
import { tr } from "./i18n.js";

const PREFS_KEY = "sp-theme";
const VARS_KEY = "sp-theme-vars";   // the colours last applied, as CSS variables: a page puts them back before its first paint
const HUE_BUCKET = 15;
let themes = null;
const state = { scheme: "dark", hue: 0, spread: 0, monochrome: false, invert: false };
let spread = { base: -1, even: new Map() };
let derived = {};   // the roles apply() computes from the scheme (softForeground, subtleFill ...)
// The variables the theme paints on the page's root, and only those are saved for the next page (apply). The root holds
// others that are not colours: the code's size (editor.js), the keyboard's height. Saved with the colours, the code's
// size came back on every page, a showcase's frame too, where it is no one's to choose (11 December 2026).
const painted = new Map();   // name → value: what is on the root now
const paint = (name, value) => { painted.set(name, value); document.documentElement.style.setProperty(name, value); };
const listeners = new Set();

// ── Colours ───────────────────────────────────────────────────────────────

export function parseColour(s) {
  s = s.trim();
  if (s.startsWith("#")) {
    let h = s.slice(1);
    if (h.length === 3) h = h.split("").map((c) => c + c).join("");
    return { r: parseInt(h.slice(0, 2), 16), g: parseInt(h.slice(2, 4), 16), b: parseInt(h.slice(4, 6), 16), a: 1 };
  }
  const m = /rgba?\(\s*(\d+)\s*,\s*(\d+)\s*,\s*(\d+)\s*(?:,\s*([\d.]+))?\s*\)/.exec(s);
  if (!m) throw new Error(`theme: unreadable colour ${s}`);
  return { r: +m[1], g: +m[2], b: +m[3], a: m[4] === undefined ? 1 : +m[4] };
}

export const cssColour = ({ r, g, b, a }) => (a >= 1 ? `#${[r, g, b].map((n) => n.toString(16).padStart(2, "0")).join("")}` : `rgba(${r}, ${g}, ${b}, ${a})`);

function toHsv({ r, g, b }) {
  const max = Math.max(r, g, b), min = Math.min(r, g, b), d = max - min;
  let h = -1;
  if (d !== 0) {
    if (max === r) h = 60 * (((g - b) / d) % 6);
    else if (max === g) h = 60 * ((b - r) / d + 2);
    else h = 60 * ((r - g) / d + 4);
    h = Math.round(h);
    if (h < 0) h += 360;
    h %= 360;
  }
  return { h, s: max === 0 ? 0 : Math.round((d * 255) / max), v: max };
}

function fromHsv(h, s, v, a) {
  const S = s / 255, V = v / 255, C = V * S, X = C * (1 - Math.abs(((h / 60) % 2) - 1)), m = V - C;
  const [r, g, b] = h < 60 ? [C, X, 0] : h < 120 ? [X, C, 0] : h < 180 ? [0, C, X] : h < 240 ? [0, X, C] : h < 300 ? [X, 0, C] : [C, 0, X];
  return { r: Math.round((r + m) * 255), g: Math.round((g + m) * 255), b: Math.round((b + m) * 255), a };
}

export function blend(a, b, t) {
  return { r: Math.round(a.r * (1 - t) + b.r * t), g: Math.round(a.g * (1 - t) + b.g * t), b: Math.round(a.b * (1 - t) + b.b * t), a: 1 };
}

export const luma601 = (c) => 0.299 * c.r + 0.587 * c.g + 0.114 * c.b;
// WCAG's contrast ratio between two colours (its relative luminance, 1.4.3)
const lum = (c) => { const f = (x) => { x /= 255; return x <= 0.03928 ? x / 12.92 : ((x + 0.055) / 1.055) ** 2.4; }; return 0.2126 * f(c.r) + 0.7152 * f(c.g) + 0.0722 * f(c.b); };
export const contrastRatio = (a, b) => { const [x, y] = [lum(a), lum(b)].sort((m, n) => n - m); return (x + 0.05) / (y + 0.05); };
// the colour moved towards `toward` (the text colour) just far enough to read at `ratio` against every ground it sits
// on: unchanged where it already does, so a scheme that passes looks as it did
function legible(c, toward, grounds, ratio) {
  for (let t = 0; t <= 1; t += 0.02) { const x = blend(c, toward, t); if (grounds.every((g) => contrastRatio(x, g) >= ratio)) return x; }
  return toward;
}
const WHITE = { r: 255, g: 255, b: 255, a: 1 }, BLACK = { r: 0, g: 0, b: 0, a: 1 };
export const contrastingText = (bg) => (luma601(bg) >= 140 ? BLACK : WHITE);
// whichever of white and black stands out more on a ground: one of the two always reaches 4.5:1
export const whiteOrBlack = (ground) => (contrastRatio(WHITE, ground) >= contrastRatio(BLACK, ground) ? WHITE : BLACK);
// the words on a button filled with one of the code's colours (site.css .wc-go): the page's ground, or white or black where
// the ground reads on it at less than 3:1 (Light's orange)
const wordsOnFill = (fill, ground) => (contrastRatio(ground, fill) >= 3 ? ground : whiteOrBlack(fill));
// one of the code's colours as large words or icons on a card tinted with it (site.css .wc-face: 8% of it on the page's
// ground, 15% under the pointer): stepped darker or lighter only where it reads there at less than 3:1 (Light's orange)
const onItsTint = (c, ground) => legible(c, whiteOrBlack(ground), [blend(ground, c, 0.08), blend(ground, c, 0.15)], 3);
/** A scrollbar's thumb: the scheme's grey moved towards the text until it reads at 3:1 on every ground it is drawn
 *  over (3.05, so a colour rounded to whole channels stays over 3.0), unchanged where it already does. */
export function scrollBarRole(thumb, fg, grounds) {
  return legible(thumb, fg, grounds, 3.05);
}
/** A filled button hovered (shared.css): the colour it fills with, the hover colour a step towards the text's, and the
 *  text on it, white or black as on any fill, but never one that reads there at less than 3:1. */
export function filledRoles({ hover, fg }) {
  const filledHover = blend(hover, fg, 0.38), text = contrastingText(filledHover);
  return { filledHover, filledHoverText: contrastRatio(text, filledHover) >= 3 ? text : whiteOrBlack(filledHover) };
}

const bucketOf = (hue) => (Math.floor((hue + HUE_BUCKET / 2) / HUE_BUCKET) * HUE_BUCKET) % 360;
const hueDelta = (from, to) => ((to - from + 540) % 360) - 180;

function rebuildHueSpread(raw) {
  spread = { base: -1, even: new Map() };
  const accent = toHsv(parseColour(raw.HighlightedBackground));
  if (accent.h < 0 || accent.s <= 0) return;
  spread.base = accent.h;
  const buckets = new Set();
  for (const v of Object.values(raw)) {
    const c = toHsv(parseColour(v));
    if (c.h >= 0 && c.s >= 25) buckets.add(bucketOf(c.h));
  }
  if (!buckets.size) return;
  const pivot = bucketOf(spread.base);
  const ordered = [...buckets].sort((a, b) => ((a - pivot + 360) % 360) - ((b - pivot + 360) % 360));
  const n = ordered.length;
  ordered.forEach((bucket, i) => spread.even.set(bucket, i === 0 ? spread.base : (spread.base + Math.floor((i * 360) / n)) % 360));
}

function applyHueSpread(c, amount) {
  if (amount === 0 || spread.base < 0) return c;
  const { h, s, v } = toHsv(c);
  if (h < 0 || s <= 0) return c;
  let anchor = bucketOf(h), best = 360;
  for (const key of spread.even.keys()) {
    const d = Math.abs(hueDelta(h, key));
    if (d < best) { best = d; anchor = key; }
  }
  const even = spread.even.get(anchor) ?? h;
  const target = h + Math.round(hueDelta(h, even) * (amount / 100));
  return fromHsv(((target % 360) + 360) % 360, s, v, c.a);
}

/** Native's transform pipeline: invert, hue spread, hue rotation, monochrome. */
export function transform(c, st = state) {
  if (st.invert) c = { r: 255 - c.r, g: 255 - c.g, b: 255 - c.b, a: c.a };
  c = applyHueSpread(c, st.spread);
  if (st.hue % 360 !== 0) {
    const { h, s, v } = toHsv(c);
    if (h >= 0 && s > 0) c = fromHsv((h + st.hue) % 360, s, v, c.a);
  }
  if (st.monochrome) {
    const y = Math.round(0.2126 * c.r + 0.7152 * c.g + 0.0722 * c.b);
    c = { r: y, g: y, b: y, a: c.a };
  }
  return c;
}

/** A scheme's colour as it would show with the adjustments now in force (hue, spread, monochrome, invert): the
 * theme cards' previews, as native's refreshThemeCards re-previews them. The spread is the previewed scheme's own. */
export function preview(schemeId, key) {
  const raw = themes.schemes[schemeId]?.colours;
  if (!raw?.[key]) return null;
  const was = spread;
  rebuildHueSpread(raw);
  const c = cssColour(transform(parseColour(raw[key])));
  spread = was;
  return c;
}
/** Native's Reset Theme: hue, spread, monochrome and invert back to their defaults; the scheme is kept. */
export const resetMods = () => set({ hue: 0, spread: 0, monochrome: false, invert: false });

// ── The theme ─────────────────────────────────────────────────────────────

// Until a scheme is chosen in the preferences, the theme follows the OS: asking for more contrast is High Contrast,
// its dark mode Dark, its light mode Light, and a change while the page is open is followed too. A choice, once
// made, is kept and followed instead.
const osDark = typeof matchMedia === "function" ? matchMedia("(prefers-color-scheme: dark)") : null;
const osMore = typeof matchMedia === "function" ? matchMedia("(prefers-contrast: more)") : null;
let chosen = false;
const osScheme = () => (osMore?.matches ? "high_contrast" : osDark && !osDark.matches ? "light" : "dark");

export async function loadThemes(base = "./") {
  themes = await (await fetch(new URL("theme/themes.json", new URL(base, location.href)))).json();
  let saved = null;
  try { saved = JSON.parse(localStorage.getItem(PREFS_KEY) || "null"); } catch {}
  if (saved) { Object.assign(state, saved); chosen = !!saved.scheme; }
  if (!chosen) state.scheme = osScheme();
  if (!themes.schemes[state.scheme]) state.scheme = "dark";
  apply();
  for (const q of [osDark, osMore]) q?.addEventListener?.("change", () => { if (!chosen) { state.scheme = osScheme(); apply(); } });
  return themes;
}

// the schemes' names as shown, by their names in themes.json (test/theme-names.test.mjs: every one of them is here)
export const SCHEME_NAMES = { Light: tr("Light"), Dark: tr("Dark"), "High Contrast": tr("High Contrast"), "Mild Dark": tr("Mild Dark"), Phosphor: tr("Phosphor"), Signal: tr("Signal") };
export const schemes = () => Object.entries(themes.schemes).map(([id, s]) => ({ id, name: SCHEME_NAMES[s.name] ?? s.name, colours: s.colours }));
export const settings = () => ({ ...state });
export const onChange = (fn) => (listeners.add(fn), () => listeners.delete(fn));

/** A colour of the current scheme, transformed, as a {r,g,b,a}. */
export function colour(key) {
  const raw = themes.schemes[state.scheme].colours[key];
  return transform(parseColour(raw ?? "#808080"));
}

/** A colour as CSS: a scheme key, or one of the roles derived from them. */
export function css(key) {
  if (derived[key]) return cssColour(derived[key]);   // a role, or a scheme grey folded onto the ladder (apply)
  if (themes.schemes[state.scheme].colours[key] !== undefined) return cssColour(colour(key));
  return derived[key] ? cssColour(derived[key]) : "#808080";
}

/** A size of the house type scale (shared.css --t-*), for what a canvas draws, which the stylesheet cannot reach. */
const typeSizes = new Map();
export function typeSize(role) {
  let px = typeSizes.get(role);
  if (!px) {
    px = getComputedStyle(document.documentElement).getPropertyValue(`--t-${role}`).trim();
    if (px) typeSizes.set(role, px);
  }
  return px || "13px";
}

/** The keys the colour scheme is kept under: what a page framing another hands on, so the framed one opens in the same colours (site.js mountShowcase). */
export const KEPT_KEYS = [PREFS_KEY, VARS_KEY];
/** A scheme chosen elsewhere (the page that frames this one), as it was kept there: taken up here. */
export function take(kept) {
  let changes = null;
  try { changes = JSON.parse(kept); } catch {}
  if (changes && typeof changes === "object") set(changes);
}

export function set(changes) {
  chosen = true;   // a choice made in the preferences: kept from here on, the OS's mode no longer followed
  Object.assign(state, changes);
  state.hue = ((Math.round(state.hue) % 360) + 360) % 360;
  state.spread = Math.max(0, Math.min(100, Math.round(state.spread)));
  try { localStorage.setItem(PREFS_KEY, JSON.stringify(state)); } catch {}
  apply();
}

// how strongly a flash washes its line: native's Flash Brightness, a percent (main.js flashPrefs)
let flashBrightness = FLASH_BRIGHTNESS;
// Run's flash (run-kick.js): twice Flash Brightness, so Run lands harder than a sound, up to RUN_MOST of the accent:
// its outline is the accent itself, and a wash at full was the outline's colour, the outline lost in it (Sam, 12 Dec
// 2026: "just hard pink to the border" at a Flash Brightness of 50% and over)
const RUN_MOST = 0.7;
const runAlpha = () => Math.min(RUN_MOST, (2 * flashBrightness) / 100);
// The code's colours on a lit line, as --soft-<key> (a sound's flash in the Clockwork style, on its shape's faint fill:
// style.css .sp-lit), --lit-<key> (in the Standard style, on the wash itself: style.css .flash-standard) and
// --kick-<key> (Run's: style.css sp-ink): each of the code's colours moved just far enough to read on the line's wash,
// towards black or white, whichever reads better there. A colour that already reads stays as it is, and one that is
// the accent's own (a symbol drawn in the pink a flash washes its line in) no longer vanishes into it. Towards black or
// white and not the scheme's own ground or text: on Light's pink at full, neither of those reads at 4.5:1, and one of
// black and white reads at 4.58:1 or better on any ground.
const CODE_COLOURS = ["DefaultForeground", "KeywordForeground", "SymbolForeground", "NumberForeground", "DoubleQuotedStringForeground",
  "RegexForeground", "CommentForeground", "FunctionMethodNameForeground", "InstanceVariableForeground", "ClassNameForeground"];
const WASH_SHARE = 0.35, BEAM = 0.09;   // how much of the wash the editor's lit shape is filled with; the caret's line's beam at its strongest
const LIT_RATIO = 4.6;   // WCAG's for text, 4.5, and a little over, so a colour rounded to whole channels stays over it
const shownColour = (k) => derived[k] ?? colour(k);
const washGround = (key, alpha) => blend(shownColour("Background"), shownColour(key), alpha);
const paintLit = (prefix, grounds) => {
  const shown = shownColour, ground = grounds[0];
  const black = { r: 0, g: 0, b: 0, a: 1 }, white = { r: 255, g: 255, b: 255, a: 1 };
  const toward = contrastRatio(white, ground) > contrastRatio(black, ground) ? white : black;
  for (const k of CODE_COLOURS) paint(`--${prefix}-${k}`, cssColour(legible(shown(k), toward, grounds, LIT_RATIO)));
};
const paintFlashWash = () => {
  const a = colour("HighlightedBackground");
  paint("--flashWash", `rgba(${a.r}, ${a.g}, ${a.b}, ${flashBrightness / 100})`);
  const k = derived.KeywordForeground ?? colour("KeywordForeground");   // a block's wash (the Standard style's): the colour its do and end are written in
  paint("--flashWashBlock", `rgba(${k.r}, ${k.g}, ${k.b}, ${flashBrightness / 100})`);
  paint("--kickWash", `rgba(${a.r}, ${a.g}, ${a.b}, ${runAlpha()})`);   // style.css .sp-kick-shape
  // the Standard style's line: its shape filled with the wash itself, in the accent or, a block's, in the keyword's
  // colour (style.css .flash-standard)
  paintLit("lit", [washGround("HighlightedBackground", flashBrightness / 100), washGround("KeywordForeground", flashBrightness / 100)]);
  // the editor's line: its shape's faint fill (WASH_SHARE of the wash), in the accent or, a block's, in the keyword's
  // colour; or, on the caret's line, that line's beam with no fill over it (BEAM, editor.js .cm-activeLine::before)
  const faint = (flashBrightness / 100) * WASH_SHARE;
  paintLit("soft", [washGround("HighlightedBackground", faint), washGround("KeywordForeground", faint), washGround("HighlightedBackground", BEAM)]);
  paint("--flashFill", `rgba(${a.r}, ${a.g}, ${a.b}, ${faint})`);   // style.css .sp-flash-wash
  paint("--flashFillBlock", `rgba(${k.r}, ${k.g}, ${k.b}, ${faint})`);
  paintLit("kick", [washGround("HighlightedBackground", runAlpha())]);
};
/** Flash Brightness, a percent: the wash every flash lies in, Run's twice as strong. */
export function setFlashBrightness(percent) {
  flashBrightness = percent;
  if (themes) paintFlashWash();
}

/** The colours of the home page's Plugin and App cards (site.css .way-card), beside the Web's, the accent. The Plugin's is
 *  the scope's second, or on a light page the numbers', deeper there. The App's is the keywords', but in a theme of two
 *  colours, where that is the Plugin's too, the accent: so the Plugin's is never another card's. */
function cardRoles(accent) {
  const bg = colour("Background"), plugin = colour(luma601(bg) < 128 ? "Scope_2" : "NumberForeground"), keyword = colour("KeywordForeground");
  const app = cssColour(keyword) === cssColour(plugin) ? accent : keyword;
  return { pluginCard: plugin, onPluginCard: wordsOnFill(plugin, bg), appCard: app, onAppCard: wordsOnFill(app, bg), appCardOnTint: onItsTint(app, bg) };
}

function apply() {
  const scheme = themes.schemes[state.scheme];
  rebuildHueSpread(scheme.colours);
  for (const key of Object.keys(scheme.colours)) paint(`--${key}`, css(key));
  // Native's derived roles (SonicPiTheme::softForeground … accentContrastText)
  const fg = colour("WindowForeground"), pane = colour("PaneBackground"), accent = colour("HighlightedBackground");
  const roles = {
    softForeground: blend(fg, pane, 0.1), mutedForeground: blend(fg, pane, 0.3),
    faintForeground: blend(fg, pane, 0.62), ghostForeground: blend(fg, pane, 0.82),
    subtleFill: blend(pane, fg, 0.07), accentTint: blend(pane, accent, 0.06),
    accentTintStrong: blend(pane, accent, 0.14), accentContrastText: contrastingText(accent),
    tabSelectedText: contrastingText(colour("TabSelected")), hoverContrastText: contrastingText(colour("HoverButton")),
    ...filledRoles({ hover: colour("HoverButton"), fg }),
    onKeyword: wordsOnFill(colour("KeywordForeground"), colour("Background")), onAccent: wordsOnFill(accent, colour("Background")),
    onNumber: wordsOnFill(colour("NumberForeground"), colour("Background")),
    keywordOnTint: onItsTint(colour("KeywordForeground"), colour("Background")),
    ...cardRoles(accent),
    // a surface floating over the panels (the completion popup): a step towards the
    // foreground, a bigger one in the dark, where a shadow alone says nothing
    raisedSurface: blend(pane, fg, luma601(pane) < 128 ? 0.11 : 0.04),
  };
  // The surfaces, a ladder from the pane: every scheme the same three steps, so a column beside a band beside a
  // popup reads as three depths in the dark as in the light (a dark scheme needs bigger steps to be seen).
  //   surface1  a band of the page: every other section of a site page
  //   surface2  a column or strip beside the page: the submenu, the site's foot, bars (= raisedSurface)
  //   surface3  floating over the page: popups, tooltips, chips' fills
  const dark = luma601(pane) < 128;
  roles.surface1 = blend(pane, fg, dark ? 0.06 : 0.03);
  roles.surface2 = blend(pane, fg, dark ? 0.11 : 0.07);
  roles.surface3 = blend(pane, fg, dark ? 0.18 : 0.11);
  roles.raisedSurface = roles.surface2;
  // The controls' outline (Button: every chip and tab, every popup's border, the home page's App and Plugin): at
  // least WCAG's 3:1 for what tells a control apart, on every ground it sits on (the pane, the page's bands, a
  // popup's), stepped towards the text where the scheme's own falls short. Native colours Signal's and Phosphor's
  // buttons as their ground, and taken as they were the outlines vanished there (28 November 2026).
  roles.Button = legible(colour("Button"), fg, [pane, colour("Background"), roles.surface1, roles.surface2], 3);
  // The scrollbar's thumb: the schemes' own grey vanishes on the page and on the dialogs' surface (Light's #d3d3d3
  // on #eaeaea is 1.3:1), so it is stepped towards the text until it reads at 3:1 wherever a bar is drawn
  const dialogSurface = blend(pane, colour("Foreground"), 0.11);   // style.css --dialog-surface
  roles.ScrollBar = scrollBarRole(colour("ScrollBar"), whiteOrBlack(pane), [pane, colour("Background"), roles.surface1, roles.surface2, roles.surface3, dialogSurface]);
  // Text in the derived greys (faintText: faint as text, not as what is drawn — the piano roll's keys, the process
  // tree), and the line numbers. The schemes keep their own; High Contrast is the one whose every word reads at
  // WCAG's enhanced ratio (7:1) on every ground it has, stepped so faint < muted < soft stays true: the page's
  // conforming presentation, a click away in the palette (and the first one where the system asks for more contrast)
  roles.faintText = roles.faintForeground;
  roles.gutterText = colour("MarginForeground");
  if (state.scheme === "high_contrast") {
    const grounds = [pane, colour("Background"), roles.surface1];
    roles.faintText = legible(roles.faintForeground, fg, grounds, 7);
    roles.mutedForeground = legible(roles.mutedForeground, fg, grounds, 7.5);
    roles.softForeground = legible(roles.softForeground, fg, grounds, 8);
    roles.gutterText = legible(roles.gutterText, fg, [colour("MarginBackground")], 7);
  }
  // One palette of greys: the ground, the three surfaces, and the controls' outline (Button). Every other grey a
  // scheme or a rule would bring folds onto a step of the ladder, so no two near-greys ever sit side by side:
  //   a well in the page (a faceplate's group, the editor's current line, a chip's fill)   surface1
  //   a bar or a line (the drawer's divider, the pane's header, every 1px border)          surface2
  roles.subtleFill = roles.surface1;
  roles.CaretLineBackground = roles.surface1;
  roles.WindowBorder = roles.surface2;
  // A keyboard's keys (style.css .sp-key): tiles with the ground between them, the black keys the darker in every
  // scheme, as on a piano, and each colour one the scheme already has (Sam, 13 Dec 2026: "sticking to the colour
  // theme's colour scheme where possible rather than inventing new shades of grey"). On a dark ground the white keys
  // are the controls' outline (Button) and the black keys the first surface, Button 3:1 from it by its own rule above;
  // on a light ground the white keys are the third surface, edged in the faint text grey a step darker (the surface
  // alone is all but the page's white), and the black keys the controls' outline. keyWhiteEdge is the white keys'
  // edge: their own colour on a dark ground, where they stand out unedged. The letters on them 4.5:1 on their key,
  // towards whichever of white and black stands out more. Native's keys (SonicPiTheme::keyColours) are still the
  // earlier ones.
  const ground = colour("Background"), ink = colour("Foreground");
  const darkGround = luma601(ground) < 128;
  const far = darkGround ? WHITE : BLACK;
  if (darkGround) {
    roles.keyWhite = roles.Button;
    roles.keyWhiteEdge = roles.keyWhite;
    roles.keyBlack = roles.surface1;
  } else {
    roles.keyWhite = roles.surface3;
    roles.keyWhiteEdge = roles.faintForeground;
    roles.keyBlack = roles.Button;
  }
  roles.keyWhiteLabel = legible(blend(roles.keyWhite, ink, 0.6), whiteOrBlack(roles.keyWhite), [roles.keyWhite], 4.5);
  roles.keyBlackLabel = legible(blend(roles.keyBlack, ink, 0.6), whiteOrBlack(roles.keyBlack), [roles.keyBlack], 4.5);
  // A title's colour (the site's headings, site.css): the window's text stepped towards the scheme's far end until it
  // reads at 10:1 on the page and its bands, darker than the words under it. A light scheme's text is a mid grey
  // (#5e5e5e, 6.4:1 on white), and a title in it at the display size read as a grey mass (8 December 2026); a dark
  // scheme's is there already (#ededed on black, 17:1).
  roles.titleForeground = legible(colour("WindowForeground"), far, [ground, roles.surface1], 10);
  const sel = colour("SelectionBackground");
  paint("--selectionWash", `rgba(${sel.r}, ${sel.g}, ${sel.b}, 0.4)`);
  derived = roles;
  for (const [k, v] of Object.entries(roles)) paint(`--${k}`, cssColour(v));
  paintFlashWash();
  const bg = colour("Background");
  document.documentElement.style.colorScheme = luma601(bg) < 128 ? "dark" : "light";
  document.documentElement.dataset.scheme = state.scheme;
  document.documentElement.dataset.ground = document.documentElement.style.colorScheme;   // light or dark as it shows: a scheme inverted is the other
  // the colour over the page at the top of a phone's screen, for a browser that reads theme-color: the bars', as the page's
  // own ground has it (ui/second-bar.css). Safari 26 reads none, and takes it from there
  const themeColor = (typeof getComputedStyle === "function" ? plainColour(getComputedStyle(document.body).backgroundColor) : null) ?? painted.get("--WindowBackground");
  document.querySelector('meta[name="theme-color"]')?.setAttribute("content", themeColor);
  updateDocCss(scheme.doc);
  // what was just applied, for the next page's head to put back before it paints (app/src/index.html)
  try { localStorage.setItem(VARS_KEY, JSON.stringify({ scheme: state.scheme, colorScheme: document.documentElement.style.colorScheme, themeColor, vars: [...painted] })); } catch {}
  for (const fn of listeners) fn(state);
}

// ── Doc styles: native's doc-styles.css with the scheme's colours swapped in ─

const docCssCache = new Map();
let docStyle = null;

async function updateDocCss(docId) {
  if (!docCssCache.has(docId)) {
    docCssCache.set(docId, fetch(`theme/doc/${docId}/doc-styles.css`).then((r) => r.text()).catch(() => ""));
  }
  const text = await docCssCache.get(docId);
  docStyle ??= Object.assign(document.createElement("style"), { id: "sp-doc-css" });
  if (!docStyle.isConnected) document.head.appendChild(docStyle);
  docStyle.textContent = scopeCss(docCss(text), ".sp-doc");
}

/** SonicPiTheme::getCss: the doc CSS's hard-coded colours become the scheme's. */
export function docCss(text) {
  const accent = css("HighlightedBackground"), number = css("NumberForeground");
  let c = text.replaceAll("deeppink", accent).replaceAll("dodgerblue", number).replaceAll("#5d99f3", number)
    .replaceAll("#FBDE2D", css("KeywordForeground")).replaceAll("darkorange", css("DemotedKeywordForeground"));
  const tn = (hex) => cssColour(transform(parseColour(hex)));
  for (const hex of ["#808080", "#9a9a9a", "#5e5e5e", "#e8e8e8", "#032c7f", "#32517f"]) c = c.replaceAll(hex, tn(hex));
  c = c.replace(/#444\b/g, tn("#444444")).replace(/#333\b/g, tn("#333333"));
  // the doc's page colour (its body's background: black in the dark doc, white in the light) is the scheme's Background,
  // and its other the Foreground — inverted too, so the docs invert with the rest of the page
  const page = /background-color:\s*(black|white)\b/.exec(text)?.[1] ?? "black";
  const to = { [page]: cssColour(colour("Background")), [page === "black" ? "white" : "black"]: cssColour(colour("Foreground")) };
  return c.replace(/(?<![\w-])(black|white)(?![\w-])/g, (w) => to[w]);   // the colours, not white-space
}

/** Prefix every rule's selectors so the doc CSS styles only the docs. */
function scopeCss(text, scope) {
  return text.replace(/\/\*[\s\S]*?\*\//g, "").split("}").map((rule) => {
    const i = rule.indexOf("{");
    if (i < 0) return "";
    const sel = rule.slice(0, i).trim();
    if (!sel || sel.startsWith("@")) return rule + "}";
    if (/^h[1-6]$/.test(sel)) return "";   // headings are the app's (shared.css): one heading rule on every page
    const scoped = sel.split(",").map((s) => (s.trim() === "body" || s.trim() === "html" ? scope : `${scope} ${s.trim()}`)).join(", ");
    return `${scoped} ${rule.slice(i)}}`;
  }).join("\n");
}

/** A colour as a style computes it, "color(srgb 0.97 0.97 0.97)" or "rgb(248, 248, 248)", as "#f8f8f8"; null for any other. */
export function plainColour(css) {
  const mixed = /^color\(srgb ([\d.]+) ([\d.]+) ([\d.]+)\)$/.exec(css), plain = /^rgb\((\d+), (\d+), (\d+)\)$/.exec(css);
  const parts = mixed ? mixed.slice(1).map((n) => Math.round(n * 255)) : plain?.slice(1).map(Number);
  return parts ? `#${parts.map((n) => n.toString(16).padStart(2, "0")).join("")}` : null;
}
