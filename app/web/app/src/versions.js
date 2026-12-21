// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
/**
 * Formats the version the page shows. Sonic Pi's major version is its generation: 5 is the Ruby desktop app, 6 is
 * what this page is part of. A plugin is released, and counts its releases within the major: its version is
 * Cargo.toml's (bridge.js passes it on) and is shown. The web is published whenever the site is and has no
 * releases to count: its status line shows the major of package.json's version alone, and About the date and
 * commit of the build. About also names the build with its version in full, as a release's tag does
 * ("plugin-v6.0.0"). The two majors are the same number (app/test/versions.test.mjs). The repository's VERSION
 * file is the desktop app's and is not read here. scripts/lib/versions.mjs reads package.json and the commit; this
 * file only formats.
 */
import { tr } from "./i18n.js";

const VERSION = /^((\d+)\.\d+)(?:\.\d+)*(?:-(.+))?$/;

/** Sonic Pi and its number, for people: in a plugin its major.minor and, for a pre-release, its word ("Sonic Pi 6.0",
 * "Sonic Pi 6.1 beta2"), on the web the generation alone ("Sonic Pi 6"). The first line of About's Version row, with
 * the build's name (buildName) beneath it. `version` is this build's own, and `plugin` is the plugin's format, or ""
 * on the web. */
export const sonicPiVersion = (version, plugin = "") => {
  const m = VERSION.exec(String(version).trim());
  const number = !m ? "" : plugin ? ` ${m[1]}${m[3] ? ` ${m[3]}` : ""}` : ` ${m[2]}`;
  return `Sonic Pi${number}`;
};

/** The status line: Sonic Pi and its number, and where it runs: "Sonic Pi 6.0 · VST" (or AU), "Sonic Pi 6 · Web". */
export const versionLine = (version, plugin = "") => `${sonicPiVersion(version, plugin)} · ${plugin || tr("Web")}`;

/** The build's name, for machines and bug reports: which build and its version in full, as its release's tag names
 * it ("plugin-v6.0.0", "plugin-v6.1.0-beta2", "web-v6.0.0"), or "" with the version not known. */
export const buildName = (version, plugin = "") => {
  const v = String(version).trim();
  return VERSION.test(v) ? `${plugin ? "plugin" : "web"}-v${v}` : "";
};

/** The label of About's first row: "Plugin" in a DAW, "Build" in a browser. */
export const targetKind = (plugin) => (plugin ? tr("Plugin") : tr("Build"));

/** The text of About's first row: the plugin's format ("VST", "AU"), or on the web the date and commit the page
 * was built from ("Web 2026-12-11 ab516558e"): what tells one publish of the site from another. */
export const targetVersion = (plugin, build = "") => (plugin || `${tr("Web")} ${build}`.trim());
