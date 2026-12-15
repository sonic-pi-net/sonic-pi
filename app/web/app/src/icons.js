// SPDX-License-Identifier: AGPL-3.0-or-later
// Tabler's outline icons (the set native's toolbar draws from, @tabler/icons), the few the GUI draws inline
// where a glyph stands for an action: never a typed character or a CSS shape. viewBox 0 0 24 24, a 2px round stroke.
const PATHS = {
  x: '<path d="M18 6l-12 12"/><path d="M6 6l12 12"/>',
  // a card out to fill its pane, and back to its place (ui/card.js)
  maximize: '<path d="M4 8v-2a2 2 0 0 1 2 -2h2"/><path d="M4 16v2a2 2 0 0 0 2 2h2"/><path d="M16 4h2a2 2 0 0 1 2 2v2"/><path d="M16 20h2a2 2 0 0 0 2 -2v-2"/>',
  minimize: '<path d="M15 19v-2a2 2 0 0 1 2 -2h2"/><path d="M15 5v2a2 2 0 0 0 2 2h2"/><path d="M5 15h2a2 2 0 0 1 2 2v2"/><path d="M5 9h2a2 2 0 0 0 2 -2v-2"/>',
  "chevron-left": '<path d="M15 6l-6 6l6 6"/>',
  "chevron-right": '<path d="M9 6l6 6l-6 6"/>',
  "chevron-up": '<path d="M6 15l6 -6l6 6"/>',
  "chevron-down": '<path d="M6 9l6 6l6 -6"/>',
  qrcode: '<path d="M4 5a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/><path d="M7 17l0 .01"/><path d="M14 5a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/><path d="M7 7l0 .01"/><path d="M4 15a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/><path d="M17 7l0 .01"/><path d="M14 14l3 0"/><path d="M20 14l0 .01"/><path d="M14 14l0 3"/><path d="M14 20l3 0"/><path d="M17 17l3 0"/><path d="M20 17l0 3"/>',
  link: '<path d="M9 15l6 -6"/><path d="M11 6l.463 -.536a5 5 0 0 1 7.071 7.072l-.534 .464"/><path d="M13 18l-.397 .534a5.068 5.068 0 0 1 -7.127 0a4.972 4.972 0 0 1 0 -7.071l.524 -.463"/>',
  download: '<path d="M4 17v2a2 2 0 0 0 2 2h12a2 2 0 0 0 2 -2v-2"/><path d="M7 11l5 5l5 -5"/><path d="M12 4l0 12"/>',
  "file-code": '<path d="M14 3v4a1 1 0 0 0 1 1h4"/><path d="M17 21h-10a2 2 0 0 1 -2 -2v-14a2 2 0 0 1 2 -2h7l5 5v11a2 2 0 0 1 -2 2"/><path d="M10 13l-1 2l1 2"/><path d="M14 13l1 2l-1 2"/>',
  "stack-2": '<path d="M12 4l-8 4l8 4l8 -4l-8 -4"/><path d="M4 12l8 4l8 -4"/><path d="M4 16l8 4l8 -4"/>',
  "layout-grid": '<path d="M4 5a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/><path d="M14 5a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/><path d="M4 15a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/><path d="M14 15a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v4a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -4"/>',
  pencil: '<path d="M4 20h4l10.5 -10.5a2.828 2.828 0 1 0 -4 -4l-10.5 10.5v4"/><path d="M13.5 6.5l4 4"/>',
  eraser: '<path d="M19 20h-10.5l-4.21 -4.3a1 1 0 0 1 0 -1.41l10 -10a1 1 0 0 1 1.41 0l5 5a1 1 0 0 1 0 1.41l-9.2 9.3"/><path d="M18 13.3l-6.3 -6.3"/>',
  tag: '<path d="M6.5 7.5a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/><path d="M3 6v5.172a2 2 0 0 0 .586 1.414l7.71 7.71a2.41 2.41 0 0 0 3.408 0l5.592 -5.592a2.41 2.41 0 0 0 0 -3.408l-7.71 -7.71a2 2 0 0 0 -1.414 -.586h-5.172a3 3 0 0 0 -3 3"/>',
  "player-play": '<path d="M7 4v16l13 -8l-13 -8"/>',
  "player-pause": '<path d="M6 6a1 1 0 0 1 1 -1h2a1 1 0 0 1 1 1v12a1 1 0 0 1 -1 1h-2a1 1 0 0 1 -1 -1l0 -12"/><path d="M14 6a1 1 0 0 1 1 -1h2a1 1 0 0 1 1 1v12a1 1 0 0 1 -1 1h-2a1 1 0 0 1 -1 -1l0 -12"/>',
  "player-stop": '<path d="M5 7a2 2 0 0 1 2 -2h10a2 2 0 0 1 2 2v10a2 2 0 0 1 -2 2h-10a2 2 0 0 1 -2 -2l0 -10"/>',
  "arrow-up-right": '<path d="M17 7l-10 10"/><path d="M8 7l9 0l0 9"/>',
  // the cards' and the docs pane's actions (native's tablericons.h: SquareChevronsUp, Copy, Check, Texture; Tabler's arrow-back-up, pencil, external-link)
  insert: '<path d="M9 16l3 -3l3 3"/><path d="M9 11l3 -3l3 3"/><path d="M3 5a2 2 0 0 1 2 -2h14a2 2 0 0 1 2 2v14a2 2 0 0 1 -2 2h-14a2 2 0 0 1 -2 -2v-14"/>',
  copy: '<path d="M7 9.667a2.667 2.667 0 0 1 2.667 -2.667h8.666a2.667 2.667 0 0 1 2.667 2.667v8.666a2.667 2.667 0 0 1 -2.667 2.667h-8.666a2.667 2.667 0 0 1 -2.667 -2.667l0 -8.666"/><path d="M4.012 16.737a2 2 0 0 1 -1.012 -1.737v-10c0 -1.1 .9 -2 2 -2h10c.75 0 1.158 .385 1.5 1"/>',
  check: '<path d="M5 12l5 5l10 -10"/>',
  drag: '<path d="M6 3l-3 3"/><path d="M21 18l-3 3"/><path d="M11 3l-8 8"/><path d="M16 3l-13 13"/><path d="M21 3l-18 18"/><path d="M21 8l-13 13"/><path d="M21 13l-8 8"/>',
  reset: '<path d="M4.5 12a7.5 7.5 0 1 0 2.2-5.3"/><path d="M4.5 3.5v4h4"/>',
  edit: '<path d="M4 20h4l10.5 -10.5a2.828 2.828 0 1 0 -4 -4l-10.5 10.5v4"/><path d="M13.5 6.5l4 4"/>',
  open: '<path d="M12 6h-6a2 2 0 0 0 -2 2v10a2 2 0 0 0 2 2h10a2 2 0 0 0 2 -2v-6"/><path d="M11 13l9 -9"/><path d="M15 4h5v5"/>',
  wave: '<path d="M2 9c3-5 6-5 9 0s6 5 9 0"/><path d="M2 15c3-5 6-5 9 0s6 5 9 0"/>',
  search: '<circle cx="10.5" cy="10.5" r="6.5"/><path d="m15.5 15.5 5 5"/>',
  // a step smaller or larger, lower or higher (the panes' zoom, the piano's octave): Tabler's circle-minus and circle-plus
  "circle-minus": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/><path d="M9 12l6 0"/>',
  dots: '<path d="M4 12a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/><path d="M11 12a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/><path d="M18 12a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/>',
  plus: '<path d="M12 5l0 14"/><path d="M5 12l14 0"/>',
  "circle-plus": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/><path d="M9 12l6 0"/><path d="M12 9l0 6"/>',
  // Keyboard size switch (ui/piano.js keySizeSwitch): keys-few is one octave of wide keys (C to E), keys-many two
  // octaves of narrow keys (C to A). White keys are filled and the black keys cut out of them, which stays legible at
  // 16 px. Every key has the 45° cut at its bottom left that .sp-key has. Tabler has no icon for this.
  "keys-few": '<path fill="currentColor" stroke="none" d="M1.5 5L6.23 5L6.23 12.23L7.6 13.6L7.97 13.6L7.97 19L2.87 19L1.5 17.63Z M10.5 5L13.5 5L13.5 12.23L14.87 13.6L15.23 13.6L15.23 19L10.13 19L8.77 17.63L8.77 13.6L10.5 13.6Z M17.77 5L22.5 5L22.5 19L17.4 19L16.03 17.63L16.03 13.6L17.77 13.6Z"/>',
  "keys-many": '<path fill="currentColor" stroke="none" d="M1.5 5L3.81 5L3.81 12.98L4.43 13.6L4.46 13.6L4.46 19L2.12 19L1.5 18.38Z M5.76 5L7.42 5L7.42 12.98L8.04 13.6L8.07 13.6L8.07 19L5.73 19L5.11 18.38L5.11 13.6L5.76 13.6Z M9.37 5L11.68 5L11.68 19L9.34 19L8.72 18.38L8.72 13.6L9.37 13.6Z M12.32 5L14.63 5L14.63 12.98L15.26 13.6L15.28 13.6L15.28 19L12.95 19L12.32 18.38Z M16.58 5L18.24 5L18.24 12.98L18.87 13.6L18.89 13.6L18.89 19L16.56 19L15.93 18.38L15.93 13.6L16.58 13.6Z M20.19 5L22.5 5L22.5 19L20.17 19L19.54 18.38L19.54 13.6L20.19 13.6Z"/>',
  // the preferences, one glyph each as native v5's have them (settingswidget.cpp's k…Svg, the same Tabler icons);
  // keyboard, alert-triangle and bolt for the web's own, which native has no pref for
  "pref-auto-indent": '<path d="M4 6l16 0"/><path d="M4 12l10 0"/><path d="M4 18l14 0"/>',
  // Run on the next beat, the web's own: Tabler's player-skip-forward, a play arrow up to a line
  "pref-run-beat": '<path d="M4 5v14l12 -7l-12 -7"/><path d="M20 5l0 14"/>',
  "pref-context": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 0 0 -18 0"/><path d="M12 9h.01"/><path d="M11 12h1v4h1"/>',
  "pref-block-guides": '<path d="M5 4v16"/><path d="M9 6h11"/><path d="M12 12h8"/><path d="M9 18h11"/>',   // a block's guide down the left of its lines
  "pref-line-outline": '<path d="M3 8h15l3 3v5h-15l-3 -3z"/><path d="M7 12h8"/>',   // a line of code in the caret's line's outline, two corners cut
  "pref-metro": '<path d="M14.153 8.188l-.72 -3.236a2.493 2.493 0 0 0 -4.867 0l-3.025 13.614a2 2 0 0 0 1.952 2.434h7.014a2 2 0 0 0 1.952 -2.434l-.524 -2.357m-4.935 1.791l9 -13"/><path d="M19 5a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/>',
  "pref-loop-scopes": '<path d="M3 12h4.5l1.5 -6l4 12l2 -9l1.5 3h4.5"/>',
  "pref-loop-scroll": '<path d="M7 7l5 5l-5 5"/><path d="M13 7l5 5l-5 5"/>',
  "pref-flash-code": '<path d="M3 19h4l10.5 -10.5a2.828 2.828 0 1 0 -4 -4l-10.5 10.5v4"/><path d="M12.5 5.5l4 4"/><path d="M4.5 13.5l4 4"/>',
  "pref-flash-border": '<path d="M12 3c7.2 0 9 1.8 9 9c0 7.2 -1.8 9 -9 9c-7.2 0 -9 -1.8 -9 -9c0 -7.2 1.8 -9 9 -9"/>',   // square-rounded
  "pref-flash-glow": '<path d="M14.828 14.828a4 4 0 1 0 -5.656 -5.656a4 4 0 0 0 5.656 5.656"/><path d="M6.343 17.657l-1.414 1.414"/><path d="M6.343 6.343l-1.414 -1.414"/><path d="M17.657 6.343l1.414 -1.414"/><path d="M17.657 17.657l1.414 1.414"/><path d="M4 12h-2"/><path d="M12 4v-2"/><path d="M20 12h2"/><path d="M12 20v2"/>',   // sun-high
  "pref-flash-gutter": '<path d="M4 20l0 -16"/><path d="M8 4l0 .01"/><path d="M12 4l0 .01"/><path d="M16 4l0 .01"/><path d="M20 4l0 .01"/><path d="M12 8l0 .01"/><path d="M20 8l0 .01"/><path d="M8 12l0 .01"/><path d="M12 12l0 .01"/><path d="M16 12l0 .01"/><path d="M20 12l0 .01"/><path d="M12 16l0 .01"/><path d="M20 16l0 .01"/><path d="M8 20l0 .01"/><path d="M12 20l0 .01"/><path d="M16 20l0 .01"/><path d="M20 20l0 .01"/>',
  "pref-flash-rings": '<path d="M12 12m-1 0a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/><path d="M12 12m-5 0a5 5 0 1 0 10 0a5 5 0 1 0 -10 0"/><path d="M12 12m-9 0a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/>',   // tabler target: the glow round a line as it sounds
  "pref-flash-run": '<path d="M7 4v16l13 -8z"/>',   // tabler player-play: the code flashing as it is run
  "pref-flash-bright": '<path d="M13 3l0 7l6 0l-8 11l0 -7l-6 0l8 -11"/>',   // tabler bolt: Run's flash bright
  "pref-flash-look": '<path d="M9 6l11 0"/><path d="M9 12l11 0"/><path d="M9 18l11 0"/><path d="M5 6l0 .01"/><path d="M5 12l0 .01"/><path d="M5 18l0 .01"/>',
  "pref-safe": '<path d="M12 3a12 12 0 0 0 8.5 3a12 12 0 0 1 -8.5 15a12 12 0 0 1 -8.5 -15a12 12 0 0 0 8.5 -3"/>',
  "pref-external": '<path d="M12 21l-8 -4.5v-9l8 -4.5l8 4.5v4.5"/><path d="M12 12l8 -4.5"/><path d="M12 12v9"/><path d="M12 12l-8 -4.5"/><path d="M22 18h-7"/><path d="M18 15l-3 3l3 3"/>',
  "pref-speak": '<path d="M15 8a5 5 0 0 1 0 8"/><path d="M17.7 5a9 9 0 0 1 0 14"/><path d="M6 15h-2a1 1 0 0 1 -1 -1v-4a1 1 0 0 1 1 -1h2l3.5 -4.5a.8 .8 0 0 1 1.5 .5v14a.8 .8 0 0 1 -1.5 .5l-3.5 -4.5"/>',
  "pref-motion": '<path d="M12 4a1 1 0 1 0 2 0a1 1 0 1 0 -2 0"/> <path d="M7 21l3 -4"/> <path d="M16 21l-2 -4l-3 -3l1 -6"/> <path d="M6 12l2 -3l4 -1l3 3l3 1"/>',
  "pref-gamepad": '<path d="M12 5h3.5a5 5 0 0 1 0 10h-5.5l-4.015 4.227a2.3 2.3 0 0 1 -3.923 -2.035l1.634 -8.173a5 5 0 0 1 4.904 -4.019h3.4"/><path d="M14 15l4.07 4.284a2.3 2.3 0 0 0 3.925 -2.023l-1.6 -8.232"/><path d="M8 9v2"/><path d="M7 10h2"/><path d="M14 10h2"/>',
  "pref-monochrome": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/><path d="M12 17a5 5 0 0 0 0 -10v10"/>',
  "pref-invert": '<path d="M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0"/><path d="M12 3v18"/><path d="M12 14l7 -7"/><path d="M12 19l8.5 -8.5"/><path d="M12 9l4.5 -4.5"/>',
  "pref-keyboard": '<path d="M2 8a2 2 0 0 1 2 -2h16a2 2 0 0 1 2 2v8a2 2 0 0 1 -2 2h-16a2 2 0 0 1 -2 -2l0 -8"/><path d="M6 10l0 .01"/><path d="M10 10l0 .01"/><path d="M14 10l0 .01"/><path d="M18 10l0 .01"/><path d="M6 14l0 .01"/><path d="M18 14l0 .01"/><path d="M10 14l4 .01"/>',
  // native's Logging icons (settingswidget.cpp): wave-sine, a line for each synth; speakerphone, a line for each cue;
  // eraser, the log wiped at each Run
  "pref-log-synths": '<path d="M21 12h-2c-.894 0 -1.662 -.857 -1.761 -2c-.296 -3.45 -.749 -6 -2.749 -6s-2.5 3.582 -2.5 8s-.5 8 -2.5 8s-2.452 -2.547 -2.749 -6c-.1 -1.147 -.867 -2 -1.763 -2h-2"/>',
  "pref-log-cues": '<path d="M18 8a3 3 0 0 1 0 6"/><path d="M10 8v11a1 1 0 0 1 -1 1h-1a1 1 0 0 1 -1 -1v-5"/><path d="M12 8l4.524 -3.77a.9 .9 0 0 1 1.476 .692v12.156a.9 .9 0 0 1 -1.476 .692l-4.524 -3.77h-8a1 1 0 0 1 -1 -1v-4a1 1 0 0 1 1 -1h8"/>',
  "pref-clear-log": '<path d="M19 20h-10.5l-4.21 -4.3a1 1 0 0 1 0 -1.41l10 -10a1 1 0 0 1 1.41 0l5 5a1 1 0 0 1 0 1.41l-9.2 9.3"/><path d="M18 13.3l-6.3 -6.3"/>',
  "pref-warn": '<path d="M12 9v4"/><path d="M10.363 3.591l-8.106 13.534a1.914 1.914 0 0 0 1.636 2.871h16.214a1.914 1.914 0 0 0 1.636 -2.87l-8.106 -13.536a1.914 1.914 0 0 0 -3.274 0z"/><path d="M12 16h.01"/>',
  "pref-midi": '<path d="M3 7a2 2 0 0 1 2 -2h14a2 2 0 0 1 2 2v10a2 2 0 0 1 -2 2h-14a2 2 0 0 1 -2 -2v-10"/><path d="M9 19v-6"/><path d="M8 5v8h2v-8"/><path d="M15 19v-6"/><path d="M14 5v8h2v-8"/>',
  // music-off: All Notes Off to every MIDI output on Stop
  "pref-midi-notes-off": '<path d="M3 17a3 3 0 1 0 6 0a3 3 0 1 0 -6 0"/><path d="M14.42 14.45a3 3 0 1 0 4.138 4.119"/><path d="M9 17v-8m0 -4v-1h10v11"/><path d="M12 8h7"/><path d="M3 3l18 18"/>',
  // the scope's views, as native's scope kinds draw them (settingswidget.cpp kScope…Svg): chart-bar for the level
  // meter and its bars, one wave for mono, zodiac-aquarius's two for stereo, whirl for Lissajous
  "scope-levels": '<path d="M3 13a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v6a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -6"/><path d="M15 9a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v10a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -10"/><path d="M9 5a1 1 0 0 1 1 -1h4a1 1 0 0 1 1 1v14a1 1 0 0 1 -1 1h-4a1 1 0 0 1 -1 -1l0 -14"/><path d="M4 20h14"/>',
  "scope-mono": '<path d="M3 13.5l3 -3l3 3l3 -3l3 3l3 -3l3 3"/>',
  "scope-line": '<path d="M3 12h5l1.5 -3l2 6l2 -6l1.5 3h6"/>',
  "scope-stereo": '<path d="M3 10l3 -3l3 3l3 -3l3 3l3 -3l3 3"/><path d="M3 17l3 -3l3 3l3 -3l3 3l3 -3l3 3"/>',
  "scope-lissajous": '<path d="M14 12a2 2 0 1 0 -4 0a2 2 0 0 0 4 0"/><path d="M12 21c-3.314 0 -6 -2.462 -6 -5.5s2.686 -5.5 6 -5.5"/><path d="M21 12c0 3.314 -2.462 6 -5.5 6s-5.5 -2.686 -5.5 -6"/><path d="M12 14c3.314 0 6 -2.462 6 -5.5s-2.686 -5.5 -6 -5.5"/><path d="M14 12c0 -3.314 -2.462 -6 -5.5 -6s-5.5 2.686 -5.5 6"/>',
  "pref-record-runs": '<path d="M7 4v16l13 -8z"/>',
  "pref-latency": '<path d="M5 13a7 7 0 1 0 14 0a7 7 0 0 0 -14 0"/> <path d="M14.5 10.5l-2.5 2.5"/> <path d="M17 8l1 -1"/> <path d="M14 3h-4"/>',
};
/** An icon's paths alone, for an <svg> already on the page. */
export const paths = (name) => { const d = PATHS[name]; if (!d) throw new Error(`no icon ${name}`); return d; };

/** The icon as inline SVG markup (class tb-icon, sized by the CSS around it). */
export function icon(name, cls = "tb-icon") {
  const d = PATHS[name];
  if (!d) throw new Error(`no icon ${name}`);
  return `<svg class="${cls}" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">${d}</svg>`;
}
