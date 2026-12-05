// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Writes the plugin's software bill of materials (SBOM) for a build: three CycloneDX documents, one each for the
// plugin, SuperSonic and Clockwork. Clockwork's scripts/sbom.mjs writes them from the three component lists (the
// plugin's is docs/components.cdx.json) and checks the lists against the files the build compiled. It first runs
// Clockwork's check of the plugin's list.
//
//   node scripts/sbom.mjs [--triple <triple>]... [--out <dir>] [--scan] [--clockwork <sbom.mjs>]
//
// Run it after scripts/build.sh or scripts/build-windows.ps1. With no --triple it reads the build in target/release.
// With --triple it reads target/<triple>/release for each triple given (build.sh --universal builds
// aarch64-apple-darwin and x86_64-apple-darwin, build-windows.ps1 builds x86_64-pc-windows-msvc and
// aarch64-pc-windows-msvc).
//
// Both build scripts save cargo's JSON messages as cargo-build.jsonl in the build's folder. This script reads the
// OUT_DIR of the plugin's build script from them. build.rs writes two files there: compile_commands.json, with an
// entry for each file its cc builds compiled, and engine-build-dir.txt, with the path of the engine's CMake build.
// Clockwork's script reads the CMake options from CMakeCache.txt in that build. It exits with an error, and writes
// no document, if either build compiled a file or used an include directory that no listed component covers.
//
// The documents are written to dist/sbom (or --out), after deleting every *.cdx.json already there. They are named
// <project>-<target>.cdx.json. The plugin's document links to SuperSonic's, and SuperSonic's links to Clockwork's.
//
// The engine module has two documents, supersonic-module.cdx.json and clockwork-module.cdx.json, in the sbom folder
// inside the module's folder. SuperSonic's scripts/build-sandbox-module.sh --sbom writes them when it builds the
// module (CI's engine-module job does; scripts/engine-module.sh does not). Clockwork's script copies them to dist/sbom
// and lists the module in Clockwork's document with a link to them. It exits with an error if the module's folder has
// no documents, or if they were written for other C than the folder holds.
// --scan then looks up every component in the advisory databases, which needs the network. It exits with an error
// if an advisory has no VEX statement for that component in docs/vex.cdx.json or in SuperSonic's or Clockwork's
// vex.cdx.json, or if a statement matches no advisory.
//
// Each statement that accepts an advisory has one of two properties, which Clockwork's script describes.
// clockwork:review_by is a date, and --scan exits with an error from the day after it. clockwork:compiles_only lists
// the only files of the component that a build may compile. This script exits with an error, and writes no document,
// if the build compiled any other file of that component, and it records each rule it checked in the documents.
//
// By default this runs the copy of Clockwork's script in the SuperSonic submodule
// (app/external/supersonic/clockwork). --clockwork <path> runs a different copy.
import { execFileSync } from "node:child_process";
import { existsSync, mkdirSync, readFileSync, readdirSync, rmSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const HERE = join(dirname(fileURLToPath(import.meta.url)), "..");
// Clockwork's target name for each Rust target triple the plugin is built for.
const TARGETS = {
  "aarch64-apple-darwin": "macos-arm64",
  "x86_64-apple-darwin": "macos-x64",
  "x86_64-pc-windows-msvc": "windows-x64",
  "aarch64-pc-windows-msvc": "windows-arm64",
};

function die(message) {
  console.error(`sbom: ${message}`);
  process.exit(1);
}

const argv = process.argv.slice(2);
const triples = [];
let out = join(HERE, "dist", "sbom");
let scan = false;
let clockwork = join(HERE, "..", "external", "supersonic", "clockwork", "scripts", "sbom.mjs");
for (let i = 0; i < argv.length; i++) {
  const value = () => argv[++i] ?? die(`${argv[i - 1]} takes a value`);
  if (argv[i] === "--triple") triples.push(value());
  else if (argv[i] === "--out") out = resolve(value());
  else if (argv[i] === "--clockwork") clockwork = resolve(value());
  else if (argv[i] === "--scan") scan = true;
  else die(`unknown argument ${argv[i]}`);
}
if (!readFileSync(clockwork, "utf8").includes("--build <dir>")) {
  die(`${clockwork} has no --build option: update SuperSonic's Clockwork pin, or pass --clockwork <path to a newer scripts/sbom.mjs>`);
}
const version = /^version = "([^"]+)"/m.exec(readFileSync(join(HERE, "Cargo.toml"), "utf8"))?.[1] ?? die("no version in Cargo.toml");
// The plugin's name in its component list. Clockwork's script names the plugin's document <name>-<target>.cdx.json.
const name = JSON.parse(readFileSync(join(HERE, "docs", "components.cdx.json"), "utf8")).metadata.component.name;

// One build for each --triple, or the build in target/release for the host's triple when no --triple is given.
const builds = triples.length
  ? triples.map((triple) => ({ triple, dir: join(HERE, "target", triple, "release") }))
  : [{ triple: /^host: (\S+)$/m.exec(execFileSync("rustc", ["-vV"], { encoding: "utf8" }))[1], dir: join(HERE, "target", "release") }];

// Parses cargo's messages: one JSON object per line. The file that PowerShell writes can be UTF-16 or can start
// with a byte order mark.
function messages(file) {
  const bytes = readFileSync(file);
  const text = bytes[0] === 0xff && bytes[1] === 0xfe ? bytes.toString("utf16le") : bytes.toString("utf8");
  return text.replace(/^﻿/, "").split(/\r?\n/).filter((l) => l.startsWith("{")).map((l) => JSON.parse(l));
}
// Runs Clockwork's script. That script prints the error message, so on failure we exit with its status.
function sbom(...args) {
  try {
    execFileSync(process.execPath, [clockwork, "--root", HERE, ...args], { stdio: "inherit" });
  } catch (e) {
    process.exit(e.status ?? 1);
  }
}
// Returns the package name from a cargo package id: path+file:///…/clockwork-sys#0.1.0, or …#name@version when
// the package's name differs from its folder's.
const packageName = (id) => /#([^@#]+)@/.exec(id)?.[1] ?? id.split("#")[0].split("/").pop();

// Check the list before any build is read: Clockwork's check exits with an error if a listed path does not exist,
// if a listed version differs from the version in the component's sources, or if a submodule is not at its listed
// commit.
sbom("check");
for (const f of existsSync(out) ? readdirSync(out) : []) if (f.endsWith(".cdx.json")) rmSync(join(out, f));
mkdirSync(out, { recursive: true });
for (const { triple, dir } of builds) {
  const target = TARGETS[triple] ?? die(`unknown target triple ${triple}: use one of ${Object.keys(TARGETS).join(", ")}`);
  const file = join(dir, "cargo-build.jsonl");
  if (!existsSync(file)) die(`${file} not found: build with scripts/build.sh or scripts/build-windows.ps1 first`);
  const all = messages(file);
  if (all.findLast((m) => m.reason === "build-finished")?.success !== true) die(`${file}: the build it records did not finish successfully`);
  const script = all.findLast((m) => m.reason === "build-script-executed" && packageName(m.package_id) === "sonic-pi-plugin");
  if (!script) die(`${file}: cargo ran no build script for sonic-pi-plugin`);
  const compiled = join(script.out_dir, "compile_commands.json");
  const engine = join(script.out_dir, "engine-build-dir.txt");
  for (const f of [compiled, engine]) if (!existsSync(f)) die(`${f} not found (build.rs writes it)`);
  console.log(`sbom: ${target}, the build in ${dir}`);
  sbom("target", target, out, version, "--build", readFileSync(engine, "utf8").trim(), "--compiled", compiled);
  // Clockwork's script does nothing, and exits with status 0, when node starts it through a symbolic link.
  const written = join(out, `${name}-${target}.cdx.json`);
  if (!existsSync(written)) die(`${clockwork} exited with status 0 but did not write ${written}`);
}
if (scan) sbom("scan", ...readdirSync(out).filter((f) => f.endsWith(".cdx.json")).map((f) => join(out, f)));
