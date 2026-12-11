// SPDX-License-Identifier: AGPL-3.0-or-later
// Tests for app/src/versions.js, which formats the version the page shows.
import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { versionLine, sonicPiVersion, buildName, targetVersion, targetKind } from "../src/versions.js";

// The major is the generation: 5 is the Ruby desktop app, 6 is the web and the plugin (and, later, the desktop app
// built from the same code). A plugin is released, and counts its releases within the major (Cargo.toml: 6.1.2).
// The web is published whenever the site is, with no releases to count: its status line shows the generation
// alone, and About its name (web-v6.0.0) and the date and commit of its build.
test("status line: in a plugin its major.minor and format; on the web the generation alone", () => {
  assert.equal(versionLine("6.0.0", "VST"), "Sonic Pi 6.0 · VST");
  assert.equal(versionLine("6.0.0", "AU"), "Sonic Pi 6.0 · AU");
  assert.equal(versionLine("6.1.2", "VST"), "Sonic Pi 6.1 · VST", "the patch number is in About");
  assert.equal(versionLine("6.1.0-beta2", "VST"), "Sonic Pi 6.1 beta2 · VST", "a plugin that is a beta says so");
  assert.equal(versionLine("?", "VST"), "Sonic Pi · VST", "with the plugin's version not known, no number");
  assert.equal(versionLine("", "VST"), "Sonic Pi · VST");
  assert.equal(versionLine("6.0.0"), "Sonic Pi 6 · Web");
  assert.equal(versionLine("6.3.1"), "Sonic Pi 6 · Web", "a minor in package.json is not a web release, and is not shown");
  assert.equal(versionLine("7.0.0"), "Sonic Pi 7 · Web");
});

test("About's Version row, for people: Sonic Pi and its number as the status line has it", () => {
  assert.equal(sonicPiVersion("6.0.0", "VST"), "Sonic Pi 6.0");
  assert.equal(sonicPiVersion("6.1.2", "AU"), "Sonic Pi 6.1", "the patch number is in the build's name, beneath");
  assert.equal(sonicPiVersion("6.1.0-beta2", "AU"), "Sonic Pi 6.1 beta2");
  assert.equal(sonicPiVersion("?", "VST"), "Sonic Pi", "with the plugin's version not known, no number");
  assert.equal(sonicPiVersion("6.0.0"), "Sonic Pi 6");
  assert.equal(sonicPiVersion("6.3.1"), "Sonic Pi 6");
});

// Each build counts its own releases within the major and is named as its tag is: plugin-v6.0.0, web-v6.0.0 (and
// the desktop app's desktop-v5.1.0). About shows the name beneath the number, whole, for a bug report to copy.
test("About's Version row, for machines: the build's name and its version in full", () => {
  assert.equal(buildName("6.0.0", "VST"), "plugin-v6.0.0");
  assert.equal(buildName("6.0.0", "AU"), "plugin-v6.0.0", "one plugin, whatever its format");
  assert.equal(buildName("6.1.0-beta2", "VST"), "plugin-v6.1.0-beta2");
  assert.equal(buildName("6.0.0"), "web-v6.0.0");
  assert.equal(buildName("6.3.1"), "web-v6.3.1");
  assert.equal(buildName("?", "VST"), "", "with the plugin's version not known, no name");
  assert.equal(buildName(""), "");
});

// The web and the plugin are built from the same code, so they are the same generation: the major is written in
// two files (package.json here, the plugin's Cargo.toml) and must be the same number in both.
test("the web and the plugin are the same generation of Sonic Pi", () => {
  const web = JSON.parse(fs.readFileSync(new URL("../../package.json", import.meta.url), "utf8")).version;
  const plugin = /^version = "(.+)"$/m.exec(fs.readFileSync(new URL("../../../plugin/Cargo.toml", import.meta.url), "utf8"))?.[1];
  assert.match(web, /^\d+\.\d+\.\d+/, "package.json's version");
  assert.match(plugin ?? "", /^\d+\.\d+\.\d+/, "the plugin's version, the first version line of app/plugin/Cargo.toml");
  assert.equal(web.split(".")[0], plugin.split(".")[0], `package.json says ${web}, app/plugin/Cargo.toml says ${plugin}`);
});

test("About's first row is named for what is running: the plugin in a DAW, the app in a browser", () => {
  assert.equal(targetKind(""), "Build");
  assert.equal(targetKind("VST"), "Plugin");
  assert.equal(targetKind("AU"), "Plugin");
});

test("About's first row: the plugin's format, or the date and commit the web page was built from", () => {
  assert.equal(targetVersion("", "2026-12-11 ab516558e"), "Web 2026-12-11 ab516558e");
  assert.equal(targetVersion("", ""), "Web", "built outside a git checkout");
  assert.equal(targetVersion("VST", "2026-12-11 ab516558e"), "VST");
  assert.equal(targetVersion("AU"), "AU");
});
