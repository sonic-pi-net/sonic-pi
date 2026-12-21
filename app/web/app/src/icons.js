// SPDX-License-Identifier: AGPL-3.0-or-later
// The icons the GUI draws inline where a glyph stands for an action: never a typed character or a CSS shape. Most are
// redrawn from Tabler's outline icons (@tabler/icons, MIT, Copyright (c) 2020-2026 Paweł Kuna: the set native's
// toolbar draws from; app/gui/widgets/Tabler-Icons-License.md), keeping each one's name, subject and 24 by 24 grid, in
// the shape of Sonic Pi's boxes: straight lines, square ends, and the top right and bottom left corners cut. A 2px
// stroke. The redrawn icons are Sonic Pi's, under the AGPL as this file is; Tabler's originals stay under MIT. The site's pages draw from here too (scripts/lib/site/icons.mjs).
const PATHS = {
  x: '<path d="M6 6l12 12M18 6l-12 12"/>',
  // a card out to fill its pane, and back to its place (ui/card.js)
  maximize: '<path d="M4 8v-4h4M16 4h2l2 2v2M20 16v4h-4M8 20h-2l-2 -2v-2"/>',
  minimize: '<path d="M15 19v-4h4M15 5v4h4M5 15h4v4M5 9h4v-4"/>',
  "chevron-left": '<path d="M15 6l-6 6l6 6"/>',
  "chevron-right": '<path d="M9 6l6 6l-6 6"/>',
  "chevron-up": '<path d="M6 15l6 -6l6 6"/>',
  "chevron-down": '<path d="M6 9l6 6l6 -6"/>',
  qrcode: '<path d="M4 4h6v6h-6zM14 4h6v6h-6zM4 14h6v6h-6zM14 14h3v3M20 14v3M14 20h3"/><path fill="currentColor" stroke="none" d="M6 6h2v2h-2zM16 6h2v2h-2zM6 16h2v2h-2zM19 19h2v2h-2z"/>',
  link: '<path d="M9 15l6 -6M10 8l3 -3h4l2 2v4l-3 3M14 16l-3 3h-4l-2 -2v-4l3 -3"/>',
  download: '<path d="M4 15v2l3 3h13v-5M12 4v11M8 11l4 4l4 -4"/>',
  "file-code": '<path d="M5 3h10l4 4v14h-10l-4 -4zM11 10l-2 3l2 3M13 10l2 3l-2 3"/>',
  "stack-2": '<path d="M12 4l-8 4l8 4l8 -4l-8 -4"/><path d="M4 12l8 4l8 -4"/><path d="M4 16l8 4l8 -4"/>',
  "layout-grid": '<path d="M4 4h6v6h-6zM14 4h4l2 2v4h-6zM4 14h6v6h-4l-2 -2zM14 14h6v6h-6z"/>',
  pencil: '<path d="M4 20v-4l11 -11l4 4l-11 11zM13 7l4 4"/>',
  eraser: '<path d="M20 20h-11l-5 -5l10 -10l6 6l-9 9M9 10l6 6"/>',
  tag: '<path d="M3 3h8l10 10l-8 8l-10 -10z"/><path fill="currentColor" stroke="none" d="M6.5 6.5h2v2h-2z"/>',
  "player-play": '<path d="M7 4v16l13 -8z"/>',
  "player-pause": '<path d="M6 5h4v14h-4zM14 5h4v14h-4z"/>',
  "player-stop": '<path d="M5 5h11l3 3v11h-11l-3 -3z"/>',
  "arrow-up-right": '<path d="M7 17l10 -10M8 7h9v9"/>',
  // the cards' and the docs pane's actions (native's tablericons.h: SquareChevronsUp, Copy, Check, Texture; Tabler's arrow-back-up, pencil, external-link)
  insert: '<path d="M3 3h14l4 4v14h-14l-4 -4zM9 16l3 -3l3 3M9 11l3 -3l3 3"/>',
  copy: '<path d="M8 8h9l4 4v9h-9l-4 -4zM16 3h-13v13"/>',
  // the editor's toolbar (native's editortoolbar.cpp: Tabler's arrow-back-up, arrow-forward-up, scissors, clipboard)
  undo: '<path d="M9 14l-4 -4l4 -4M5 10h10l3 3v2l-3 3h-1"/>',
  redo: '<path d="M15 14l4 -4l-4 -4M19 10h-10l-3 3v2l3 3h1"/>',
  cut: '<path d="M3 5h5v5h-5zM3 14h5v5h-5zM8 9l10.5 10.5M8 15l10.5 -10.5"/>',
  paste: '<path d="M9 5h-4v12l4 4h10v-16h-4M9 3h6v4h-6z"/>',
  check: '<path d="M5 12l5 5l10 -10"/>',
  drag: '<path d="M18 3l3 3M3 18l3 3M13 3l8 8M8 3l13 13M3 3l18 18M3 8l13 13M3 13l8 8"/>',
  reset: '<path d="M4.5 13v2l4 4h7l4 -4v-6l-4 -4h-8M10.5 2l-3 3l3 3"/>',
  edit: '<path d="M4 20v-4l11 -11l4 4l-11 11zM13 7l4 4"/>',
  open: '<path d="M10 6h-6v11l3 3h11v-6M11 13l9 -9M14 4h6v6"/>',
  wave: '<path d="M2 10l3 -3h3l4 4h3l3 -3h2M2 16l3 -3h3l4 4h3l3 -3h2"/>',
  search: '<path d="M7.5 3.5h5l4 4v5l-4 4h-5l-4 -4v-5zM15.5 15.5l5.5 5.5"/>',
  // a step smaller or larger, lower or higher (the panes' zoom, the piano's octave): Tabler's circle-minus and circle-plus
  "circle-minus": '<path d="M3 3h14l4 4v14h-14l-4 -4zM9 12h6"/>',
  dots: '<path fill="currentColor" stroke="none" d="M3.5 10.5h3v3h-3zM10.5 10.5h3v3h-3zM17.5 10.5h3v3h-3z"/>',
  plus: '<path d="M12 5v14M5 12h14"/>',
  "circle-plus": '<path d="M3 3h14l4 4v14h-14l-4 -4zM9 12h6M12 9v6"/>',
  // Keyboard size switch (ui/piano.js keySizeSwitch): keys-few is one octave of wide keys (C to E), keys-many two
  // octaves of narrow keys (C to A). White keys are filled and the black keys cut out of them, which stays legible at
  // 16 px. Every key has the 45° cut at its bottom left that .sp-key has. Tabler has no icon for this.
  "keys-few": '<path fill="currentColor" stroke="none" d="M1.5 5L6.23 5L6.23 12.23L7.6 13.6L7.97 13.6L7.97 19L2.87 19L1.5 17.63Z M10.5 5L13.5 5L13.5 12.23L14.87 13.6L15.23 13.6L15.23 19L10.13 19L8.77 17.63L8.77 13.6L10.5 13.6Z M17.77 5L22.5 5L22.5 19L17.4 19L16.03 17.63L16.03 13.6L17.77 13.6Z"/>',
  "keys-many": '<path fill="currentColor" stroke="none" d="M1.5 5L3.81 5L3.81 12.98L4.43 13.6L4.46 13.6L4.46 19L2.12 19L1.5 18.38Z M5.76 5L7.42 5L7.42 12.98L8.04 13.6L8.07 13.6L8.07 19L5.73 19L5.11 18.38L5.11 13.6L5.76 13.6Z M9.37 5L11.68 5L11.68 19L9.34 19L8.72 18.38L8.72 13.6L9.37 13.6Z M12.32 5L14.63 5L14.63 12.98L15.26 13.6L15.28 13.6L15.28 19L12.95 19L12.32 18.38Z M16.58 5L18.24 5L18.24 12.98L18.87 13.6L18.89 13.6L18.89 19L16.56 19L15.93 18.38L15.93 13.6L16.58 13.6Z M20.19 5L22.5 5L22.5 19L20.17 19L19.54 18.38L19.54 13.6L20.19 13.6Z"/>',
  // the preferences' tabs (main.js PREF_TABS, with file-code, player-play and scope-levels) and the theme menu's switches
  "pref-flash-bright": '<path d="M11 3h5l-3 7h6l-11 11l3 -7h-6z"/>',   // tabler bolt: Animate
  "pref-log": '<path d="M9 6h11M9 12h11M9 18h11"/><path fill="currentColor" stroke="none" d="M4 5h2v2h-2zM4 11h2v2h-2zM4 17h2v2h-2z"/>',   // tabler list
  "pref-gamepad": '<path d="M2 10l4 -4h12l4 4v9h-4l-3 -4h-6l-3 4h-4zM7 9.5v4M5 11.5h4"/><path fill="currentColor" stroke="none" d="M15.5 10h2.5v2.5h-2.5z"/>',
  "pref-monochrome": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/><path d="M12 17a5 5 0 0 0 0 -10v10"/>',
  "pref-invert": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/><path d="M12 3v18M12 10l7 7M12 5l8.5 8.5M12 15l4.5 4.5"/>',
  "pref-keyboard": '<path d="M2 6h17l3 3v9h-17l-3 -3z"/><path fill="currentColor" stroke="none" d="M5 9h2v2h-2zM9 9h2v2h-2zM13 9h2v2h-2zM17 9h2v2h-2zM5 13h2v2h-2zM9 13h6v2h-6zM17 13h2v2h-2z"/>',
  // the scope's views, as native's scope kinds draw them (settingswidget.cpp kScope…Svg): chart-bar for the level
  // meter and its bars, one wave for mono, zodiac-aquarius's two for stereo, whirl for Lissajous
  "scope-levels": '<path d="M4 12h4v8h-4zM10 4h4v16h-4zM16 8h4v12h-4z"/>',
  "scope-mono": '<path d="M3 13.5l3 -3l3 3l3 -3l3 3l3 -3l3 3"/>',
  "scope-line": '<path d="M3 12h5l1.5 -3l2 6l2 -6l1.5 3h6"/>',
  "scope-stereo": '<path d="M3 10l3 -3l3 3l3 -3l3 3l3 -3l3 3"/><path d="M3 17l3 -3l3 3l3 -3l3 3l3 -3l3 3"/>',
  "scope-lissajous": '<path d="M12 12l-3 -3v-3l3 -3l3 3v3l-3 3l-3 3v3l3 3l3 -3v-3zM12 12l-3 -3h-3l-3 3l3 3h3l3 -3l3 -3h3l3 3l-3 3h-3z"/>',
};
// The same icons filled, for the ones that have such a drawing: shown in place of the line one while the pointer is
// over what the icon is on (a card's buttons: ui/card.css; a row of the site's lists: site/css/landing.css). Each is
// the line drawing with its inside filled, so its outer edge is the line one's and nothing moves or grows as they
// swap. A part with a stroke is drawn as the line one is; a part without is filled only. Details are holes
// (fill-rule evenodd, as the group they are drawn in says).
PATHS.list = PATHS["pref-log"];   // a list: the page bar's middle, where it opens the page's list (ui/pagebar.js)
const SOLID = {
  maximize: '<path d="M4 10.5v-6.5h6.5M13.5 4h4.5l2 2v4.5M20 13.5v6.5h-6.5M10.5 20h-4.5l-2 -2v-4.5" fill="none" stroke="currentColor"/>',   // the same brackets at the same weight, their arms longer: more of the frame
  minimize: '<path d="M13.5 19v-5.5h5.5M13.5 5v5.5h5.5M5 13.5h5.5v5.5M5 10.5h5.5v-5.5" fill="none" stroke="currentColor"/>',   // and its corners longer, further in
  download: '<path d="M4 15v2l3 3h13v-5M12 4v7" fill="none" stroke="currentColor"/><path d="M8.7 10.3h6.6l1.4 1.4l-4.7 4.7l-4.7 -4.7z"/>',
  "player-play": '<path d="M7 4v16l13 -8z" stroke="currentColor"/>',
  insert: '<path d="M3 3h14l4 4v14h-14l-4 -4z" fill="none" stroke="currentColor"/><path d="M3 3h14l4 4v14h-14l-4 -4zM8.3 15.3l3.7 -3.7l3.7 3.7l-1.4 1.4l-2.3 -2.3l-2.3 2.3zM8.3 10.3l3.7 -3.7l3.7 3.7l-1.4 1.4l-2.3 -2.3l-2.3 2.3z"/>',
  copy: '<path d="M8 8h9l4 4v9h-9l-4 -4z" stroke="currentColor"/><path d="M16 3h-13v13" fill="none" stroke="currentColor"/>',
  reset: '<path d="M4.5 13v2l4 4h7l4 -4v-6l-4 -4h-8M10.5 2l-3 3l3 3" fill="none" stroke="currentColor"/><path d="M10.5 2l-3 3l3 3z"/>',
  edit: '<path d="M4 20v-4l11 -11l4 4l-11 11z" fill="none" stroke="currentColor"/><path d="M4 20v-4l11 -11l4 4l-11 11zM13.5 6.5l4 4l-1 1l-4 -4z"/>',
  open: '<path d="M10 6h-6v11l3 3h11v-6M11 13l9 -9M14 4h6v6" fill="none" stroke="currentColor"/><path d="M4 6h5v9h9v5h-11l-3 -3z"/>',
  undo: '<path d="M9 14l-4 -4l4 -4M5 10h10l3 3v2l-3 3h-1" fill="none" stroke="currentColor"/><path d="M9 14l-4 -4l4 -4z"/>',
  redo: '<path d="M15 14l4 -4l-4 -4M19 10h-10l-3 3v2l3 3h1" fill="none" stroke="currentColor"/><path d="M15 14l4 -4l-4 -4z"/>',
  cut: '<path d="M3 5h5v5h-5zM3 14h5v5h-5z" stroke="currentColor"/><path d="M8 9l10.5 10.5M8 15l10.5 -10.5" fill="none" stroke="currentColor"/>',
  paste: '<path d="M9 5h-4v12l4 4h10v-16h-4M9 3h6v4h-6z" fill="none" stroke="currentColor"/><path d="M5 5h14v16h-10l-4 -4zM9 5h6v2h-6z"/>',   // the board is filled; the clip is outlined with its inside left empty
  search: '<path d="M7.5 3.5h5l4 4v5l-4 4h-5l-4 -4v-5z" stroke="currentColor"/><path d="M15.5 15.5l5.5 5.5" fill="none" stroke="currentColor"/>',
};
/** Whether the app has a drawing of this name. */
export const has = (name) => name in PATHS;

/** The filled drawing's paths, or null for an icon that has none. */
export const solid = (name) => SOLID[name] ?? null;

/** What goes inside an icon's <svg>: its paths, with the filled drawing beside them, hidden, when it has one. */
export const inner = (name) => { const d = paths(name), s = SOLID[name]; return s ? `<g class="ic-line">${d}</g><g class="ic-solid" display="none" fill="currentColor" fill-rule="evenodd" stroke="none">${s}</g>` : d; };

/** An icon's paths alone, for an <svg> already on the page. */
export const paths = (name) => { const d = PATHS[name]; if (!d) throw new Error(`no icon ${name}`); return d; };

/** The icon as inline SVG markup (class tb-icon, sized by the CSS around it). */
export function icon(name, cls = "tb-icon") {
  const d = PATHS[name];
  if (!d) throw new Error(`no icon ${name}`);
  return `<svg class="${cls}" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="butt" stroke-linejoin="miter" stroke-miterlimit="2" aria-hidden="true">${inner(name)}</svg>`;
}
