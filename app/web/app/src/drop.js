// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// What files dragged onto the code put in. A set among them opens as a set, and nothing is put in. Otherwise each
// file becomes lines of its own, in the order they were dropped:
//
//   a file of code (.rb, .txt, .sonicpi)   its text, as it is
//   a sound, or a folder of sounds         a line that plays it:   sample "/path/to/kick.wav"
//   anything else                          its path in quotes, as native's editor puts it in (SonicPiScintilla::dropEvent)
//
// The lines made for a file (not a file's own code) sit at the indentation of where they land, so a sample dropped
// inside a live_loop is part of it (indentAfter).
//
// A browser never tells a page a file's path, so in a browser only a file's text can go in. The plugin tells the page
// the paths of the files dragged onto it (bridge.js), a folder's ending in a slash, so there everything goes in, and
// what will go in can be shown while it is still being dragged (dragged; drop-preview.js).
import { trn } from "./i18n.js";
import { isSet } from "./set-bundle.js";

/** The files that go in as their text. */
export const CODE_FILE = /\.(rb|txt|sonicpi)$/i;
/** The sound files `sample` plays (sample_loader.rb, runtime/host/files.cpp). */
export const SOUND_FILE = /\.(wav|wave|aif|aiff|flac|ogg|oga|mp3)$/i;
const BINARY = /[\x00-\x08\x0e-\x1f]{2}/;
const FOLDER = /[\\/]$/;   // how the plugin says a path is a folder's

/** A path as the Ruby string that means it: a Windows path with / (a backslash would be read as an escape, and Sonic
 *  Pi takes / there), and nothing in it read as code or as the string's end. A folder's trailing slash is left off. */
export function quoted(path) {
  let p = path.length > 1 ? path.replace(FOLDER, "") : path;
  p = /^[A-Za-z]:\\|^\\\\/.test(p) ? p.replace(/\\/g, "/") : p.replace(/\\/g, "\\\\");
  return `"${p.replace(/"/g, '\\"').replace(/#\{/g, "\\#{")}"`;
}

const nameOf = (path) => path.replace(FOLDER, "").split(/[\\/]/).pop();

/** The line a file that isn't code goes in as: one that plays it, for a sound or a folder; else its path alone. */
function lineFor(path, folder = false) {
  return folder || FOLDER.test(path) || SOUND_FILE.test(path) ? `sample ${quoted(path)}` : quoted(path);
}

/** `line` without a comment at its end. */
function uncommented(line) {
  let quote = "";
  for (let i = 0; i < line.length; i++) {
    const c = line[i];
    if (quote) { if (c === "\\") i++; else if (c === quote) quote = ""; }
    else if (c === '"' || c === "'") quote = c;
    else if (c === "#") return line.slice(0, i);
  }
  return line;
}

/**
 * The indentation of a line that lands under `above` (the nearest line above it that isn't blank): the same as that
 * line's, and one step further in when that line opens a block (… do, … do |x|, if …, def …).
 */
export function indentAfter(above) {
  const lead = /^[ \t]*/.exec(above)[0];
  const code = uncommented(above).trimEnd();
  const opens = /\bdo(\s*\|[^|]*\|)?$/.test(code) || (/^\s*(if|unless|while|until|def|case|begin|for)\b/.test(code) && !/\bend$/.test(code));
  return opens ? `${lead}  ` : lead;
}

/**
 * Returns { set } when a set is among the files, to open as a set, or else { text } to put in where the files land
 * ("" when there is nothing to put in).
 * @param files   each file dropped, in order: { name, text }, with text null for one that couldn't be read (a folder)
 * @param paths   each file's path, "" for one the plugin doesn't know; null in a browser, which is told no paths
 * @param indent  the indentation of where they land, for the lines made for a file
 */
export function dropped(files, paths, indent = "") {
  const set = files.find((f) => f.text != null && isSet(f.text, f.name));
  if (set) return { set };
  let text = "";
  files.forEach((f, i) => {
    const path = paths?.[i] || "";
    const readable = f.text != null && !BINARY.test(f.text);
    const piece = readable && CODE_FILE.test(f.name) ? f.text
      : path ? `${indent}${lineFor(path, f.text == null)}\n`
      : readable ? f.text : "";
    if (!piece) return;
    if (text && !text.endsWith("\n")) text += "\n";
    text += piece;
  });
  return { text };
}

/**
 * Files still being dragged, their paths known (the plugin's): what to show of them where they would land.
 * Returns { title, code }: their names, and the lines they will make. A file of code is named, but what is in it
 * isn't known until it is dropped, so it adds no line.
 */
export function dragged(paths, indent = "") {
  return {
    title: paths.map(nameOf).join(", "),
    code: paths.filter((p) => !CODE_FILE.test(nameOf(p))).map((p) => `${indent}${lineFor(p)}\n`).join(""),
  };
}

/**
 * Files still being dragged, of which only each one's kind is known (its MIME type, "" for a folder or a file the
 * system knows no kind for): all a browser, and the plugin's page on Windows, is shown of a drag before the drop.
 * Returns { title, code } as dragged does: how many they are, and a line for each sound with its path still to come,
 * when `paths` says the drop will tell them (the plugin); a sound puts nothing in without one.
 */
export function draggedKinds(kinds, indent = "", paths = false) {
  const n = kinds.length, sounds = kinds.filter((k) => /^audio\//i.test(k)).length;
  if (!n) return { title: "", code: "" };
  return { title: sounds === n ? trn("%1 sound", "%1 sounds", n) : trn("%1 file", "%1 files", n), code: paths ? `${indent}sample "…"\n`.repeat(sounds) : "" };
}
