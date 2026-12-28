// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// The files the page saves and opens: every place that saves or opens one does it here, so each does it the same way.
//
// Saving: a buffer's code, a set, a recording, a QR code's image, the shortcuts, a flight report. In the plugin, the
// plugin saves it: the page hands it the file (window.__sonicPiPlugin.save, in the plugin's core/bridge.js), and the
// plugin asks where with the system's Save dialog, writes it, and says what happened. A web view in a plugin has no
// download bar, and the plugin's refuses downloads (its lockdown), so a file is never saved any other way there. In a
// browser, a file saved with `types` is saved with the browser's Save dialog for pages where it has one
// (showSaveFilePicker, which Chromium has), and downloaded where it hasn't. A file saved without `types` is
// downloaded, which puts it in the browser's downloads folder or asks where, as the browser is set.
//
// Opening: code, a set, the shortcuts, a licence. Each is asked for with a hidden <input type=file>, which in a
// browser shows the browser's Open dialog. In the plugin, the plugin shows the system's Open dialog itself
// (window.__sonicPiPlugin.open), over its own window as its Save dialog is, and reads the file picked: the web view's
// own Open dialog isn't used.

/**
 * Saves `blob` as a file, suggesting `name` for it. `types` are showSaveFilePicker's list of kinds of file, for the
 * browser's Save dialog. Resolves to the name the file was saved as, or null when the Save dialog was cancelled.
 * Rejects with an Error saying why when the file couldn't be saved. For a download, the name is the one suggested:
 * the page can't learn whether or where the browser saved it.
 */
export async function saveFile(name, blob, types = null, w = globalThis) {
  const plugin = w.__sonicPiPlugin;
  if (typeof plugin?.save === "function") {
    const said = await plugin.save(name, blob);
    if (said?.error) throw new Error(said.error);
    return said?.saved ? said.name : null;
  }
  if (types && typeof w.showSaveFilePicker === "function") {
    try {
      const handle = await w.showSaveFilePicker({ suggestedName: name, types });
      const out = await handle.createWritable();
      await out.write(blob);
      await out.close();
      return handle.name;
    } catch (e) {
      if (e?.name === "AbortError") return null;
      // anything else (no click just before it, a folder the browser won't write to): downloaded instead
    }
  }
  const a = w.document.createElement("a");
  a.href = w.URL.createObjectURL(blob);
  a.download = name;
  w.document.body.appendChild(a);
  a.click();
  a.remove();
  w.setTimeout(() => w.URL.revokeObjectURL(a.href), 60_000);
  return name;
}

/** The extensions in an <input type=file>'s accept list, in lower case without their dots: ".rb,.TXT,text/plain" is
 *  ["rb", "txt"]. */
export const kindsOf = (accept) => String(accept ?? "").split(",").map((kind) => kind.trim().toLowerCase()).filter((kind) => kind.startsWith(".") && kind.length > 1).map((kind) => kind.slice(1));

/** Whether this is a browser on an iPhone or iPad. An iPad's Safari says it is a Mac, but no Mac has a touch screen. */
const onIOS = ({ userAgent = "", maxTouchPoints = 0 } = {}) => /iPhone|iPad|iPod/.test(userAgent) || (/Macintosh/.test(userAgent) && maxTouchPoints > 1);

/**
 * Makes `input`, an <input type=file>, the way one file is asked for, and returns ask(): call it, from a press or a
 * key, to ask for a file. `take(file)` gets the File picked, and isn't called when the dialog was cancelled. In a
 * browser ask() shows the browser's Open dialog, through `input`. In the plugin it shows the plugin's, for the kinds
 * of file `input` accepts; `failed(why)` gets why when the plugin couldn't read the file picked.
 */
export function filePicker(input, take, failed = () => {}, w = globalThis) {
  input.addEventListener("change", () => {
    const file = input.files?.[0];
    input.value = "";   // so the same file picked again is a change again
    if (file) take(file);
  });
  return async () => {
    const plugin = w.__sonicPiPlugin;
    if (typeof plugin?.open !== "function") {
      // iOS greys out a file whose extension no app on the device has declared (.sonicpi, .ini), listed here or not,
      // so there every file is offered
      if (onIOS(w.navigator)) input.accept = "";
      input.click();
      return;
    }
    let file;
    try { file = await plugin.open(kindsOf(input.accept)); } catch (e) { failed(e?.message ?? String(e)); return; }
    if (file) take(file);
  };
}
