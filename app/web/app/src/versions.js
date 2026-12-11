// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
/**
 * Formats the version the page shows. Sonic Pi's major version is its generation: 5 is the Ruby desktop app, 6 is
 * what this page is part of. A plugin is released, and counts its releases within the major: its version is
 * Cargo.toml's (bridge.js passes it on) and is shown. The web is published whenever the site is and has no
 * releases to count: it shows the major of package.json's version alone, with the date and commit of the build in
 * About. The two majors are the same number (app/test/versions.test.mjs). The repository's VERSION file is the
 * desktop app's and is not read here. scripts/lib/versions.mjs reads package.json and the commit; this file only
 * formats.
 */

const VERSION = /^((\d+)\.\d+)(?:\.\d+)*(?:-(.+))?$/;

/** The status line: "Sonic Pi 6 · Web", or in a plugin "Sonic Pi 6.0 · VST" (or AU): the plugin's major.minor
 * and, for a pre-release, its word ("Sonic Pi 6.1 beta2 · VST"), with the full version in About. `version` is this
 * build's own, and `plugin` is the plugin's format, or "" on the web. */
export const versionLine = (version, plugin = "") => {
  const m = VERSION.exec(String(version).trim());
  const number = !m ? "" : plugin ? ` ${m[1]}${m[3] ? ` ${m[3]}` : ""}` : ` ${m[2]}`;
  return `Sonic Pi${number} · ${plugin || "Web"}`;
};

/** The text of About's Version row: in a plugin its version in full ("Sonic Pi 6.0.0"), on the web "Sonic Pi 6". */
export const sonicPiVersion = (version, plugin = "") => {
  const m = VERSION.exec(String(version).trim());
  return `Sonic Pi ${!m ? "" : plugin ? m[0] : m[2]}`.trim();
};

/** The label of About's first row: "Plugin" in a DAW, "Build" in a browser. */
export const targetKind = (plugin) => (plugin ? "Plugin" : "Build");

/** The text of About's first row: the plugin's format ("VST", "AU"), or on the web the date and commit the page
 * was built from ("Web 2026-12-11 ab516558e"): what tells one publish of the site from another. */
export const targetVersion = (plugin, build = "") => (plugin || `Web ${build}`.trim());
