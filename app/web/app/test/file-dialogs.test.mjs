// SPDX-License-Identifier: AGPL-3.0-or-later
// How the page saves and opens files (app/src/file-dialogs.js). Saving: in the plugin, always through the plugin,
// which asks where with the system's Save dialog; in a browser, with the browser's Save dialog for pages where it has
// one and the file has kinds to offer, and as a download otherwise. Opening: in a browser, through the page's hidden
// file input; in the plugin, through the plugin, which shows the system's Open dialog.
import test from "node:test";
import assert from "node:assert/strict";
import { saveFile, filePicker, kindsOf } from "../src/file-dialogs.js";

const CODE = [{ description: "Sonic Pi code", accept: { "text/plain": [".txt", ".rb"] } }];

/** A page as much as saveFile() uses: what it downloads, what it asks the browser's Save dialog, and what it hands
 *  the plugin, each in `did`. `plugin` answers save(); `picker` is showSaveFilePicker, or none. */
function page({ plugin = null, picker = null } = {}) {
  const did = [];
  const el = () => ({ click() { did.push(["download", this.download, this.href]); }, remove() { this.removed = true; } });
  const w = {
    document: { createElement: el, body: { appendChild() {} } },
    URL: { createObjectURL: (blob) => `blob:${blob.size}`, revokeObjectURL: (url) => did.push(["revoke", url]) },
    setTimeout: (fn, ms) => did.push(["timer", ms, fn]),
  };
  if (plugin) w.__sonicPiPlugin = { save: async (name, blob) => { did.push(["plugin", name, await blob.text()]); return plugin(name); } };
  if (picker) w.showSaveFilePicker = async (options) => { did.push(["picker", options]); return picker(options, did); };
  return { w, did };
}
const blob = new Blob(["play 60"]);
/** A Save dialog for pages in which the person picks `name`: writes go to `did`. */
const picks = (name) => async (_, did) => ({
  name,
  createWritable: async () => ({ write: async (b) => did.push(["write", await b.text()]), close: async () => did.push(["close"]) }),
});
const aborted = async () => { throw Object.assign(new Error("The user aborted a request."), { name: "AbortError" }); };

test("in the plugin, the file goes to the plugin and its answer is the name it was saved as", async () => {
  const { w, did } = page({ plugin: () => ({ saved: true, name: "beats.txt" }), picker: picks("not asked.txt") });
  assert.equal(await saveFile("buffer_0.txt", blob, CODE, w), "beats.txt");
  assert.deepEqual(did, [["plugin", "buffer_0.txt", "play 60"]], "never the browser's own Save dialog, or a download");
});

test("in the plugin, a file saved without kinds of file goes to the plugin too", async () => {
  const { w, did } = page({ plugin: () => ({ saved: true, name: "qr.png" }) });
  assert.equal(await saveFile("sonic-pi-beats.png", blob, null, w), "qr.png");
  assert.deepEqual(did, [["plugin", "sonic-pi-beats.png", "play 60"]]);
});

test("in the plugin, a cancelled Save dialog saves nothing and is null", async () => {
  const { w, did } = page({ plugin: () => ({ saved: false }) });
  assert.equal(await saveFile("buffer_0.txt", blob, CODE, w), null);
  assert.deepEqual(did, [["plugin", "buffer_0.txt", "play 60"]]);
});

test("in the plugin, a file it couldn't save is an error saying why", async () => {
  const { w } = page({ plugin: () => ({ saved: false, error: "Permission denied (os error 13)" }) });
  await assert.rejects(saveFile("buffer_0.txt", blob, CODE, w), { message: "Permission denied (os error 13)" });
});

test("in a browser with a Save dialog for pages, a file with kinds of file is saved where the person picks", async () => {
  const { w, did } = page({ picker: picks("beats.rb") });
  assert.equal(await saveFile("buffer_0.txt", blob, CODE, w), "beats.rb");
  assert.deepEqual(did, [["picker", { suggestedName: "buffer_0.txt", types: CODE }], ["write", "play 60"], ["close"]]);
});

test("in a browser, a cancelled Save dialog saves nothing and is null", async () => {
  const { w, did } = page({ picker: aborted });
  assert.equal(await saveFile("buffer_0.txt", blob, CODE, w), null);
  assert.deepEqual(did.map(([what]) => what), ["picker"]);
});

test("in a browser whose Save dialog fails for another reason, the file is downloaded", async () => {
  const { w, did } = page({ picker: async () => { throw Object.assign(new Error("Must be handling a user gesture"), { name: "SecurityError" }); } });
  assert.equal(await saveFile("buffer_0.txt", blob, CODE, w), "buffer_0.txt");
  assert.deepEqual(did.map(([what]) => what), ["picker", "download", "timer"]);
});

test("in a browser, a file without kinds of file is downloaded, Save dialog or none, and its link let go of later", async () => {
  for (const picker of [picks("not asked.png"), null]) {
    const { w, did } = page({ picker });
    assert.equal(await saveFile("sonic-pi-beats.png", blob, null, w), "sonic-pi-beats.png");
    assert.deepEqual(did[0], ["download", "sonic-pi-beats.png", "blob:7"]);
    assert.deepEqual(did[1].slice(0, 2), ["timer", 60000]);
    did[1][2]();
    assert.deepEqual(did[2], ["revoke", "blob:7"]);
  }
});

test("in a browser with no Save dialog for pages, a file with kinds of file is downloaded", async () => {
  const { w, did } = page();
  assert.equal(await saveFile("buffer_0.txt", blob, CODE, w), "buffer_0.txt");
  assert.equal(did[0][0], "download");
});

// ── opening ──

test("the kinds of file an input accepts are its extensions, in lower case without their dots", () => {
  assert.deepEqual(kindsOf(".rb,.txt,.sonicpi,text/plain,text/x-ruby"), ["rb", "txt", "sonicpi"]);
  assert.deepEqual(kindsOf(".ini, text/plain"), ["ini"]);
  assert.deepEqual(kindsOf(" .TXT , .Eml,message/rfc822,."), ["txt", "eml"]);
  assert.deepEqual(kindsOf(""), []);
  assert.deepEqual(kindsOf(undefined), []);
});

/** An <input type=file> as much as filePicker() uses: `picks(file)` is the person picking a file in the browser's Open
 *  dialog (no file: the change a browser gives with none). */
function fileInput(accept) {
  const listeners = [];
  const input = {
    accept, files: [], value: "", clicks: 0,
    addEventListener(type, fn) { if (type === "change") listeners.push(fn); },
    click() { this.clicks++; },
    picks(file) { this.files = file ? [file] : []; this.value = file ? `C:\\fakepath\\${file.name}` : ""; for (const fn of listeners) fn(); },
  };
  return input;
}
const set = new File(["play 60"], "beats.sonicpi");

test("in a browser, asking for a file shows the browser's Open dialog through the input, and the file picked is taken", async () => {
  const input = fileInput(".rb,.txt,.sonicpi,text/plain"), taken = [], failed = [];
  const ask = filePicker(input, (file) => taken.push(file), (why) => failed.push(why), {});
  await ask();
  assert.equal(input.clicks, 1);
  assert.deepEqual(taken, [], "nothing until the person picks");
  input.picks(set);
  assert.deepEqual(taken, [set]);
  assert.equal(input.value, "", "so the same file picked again is a change again");
  input.picks(set);
  assert.deepEqual(taken, [set, set]);
  input.picks(null);
  assert.equal(taken.length, 2, "a change with no file takes nothing");
  assert.deepEqual(failed, []);
});

test("on an iPhone or iPad, the Open dialog is asked for every kind of file: iOS greys out a .sonicpi or .ini otherwise", async () => {
  const kinds = ".rb,.txt,.sonicpi,text/plain,text/x-ruby";
  const acceptedAt = async (navigator) => {
    const input = fileInput(kinds);
    let accept;
    input.click = () => { accept = input.accept; };
    await filePicker(input, () => {}, () => {}, { navigator })();
    return accept;
  };
  assert.equal(await acceptedAt({ userAgent: "Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X)", maxTouchPoints: 5 }), "");
  assert.equal(await acceptedAt({ userAgent: "Mozilla/5.0 (iPad; CPU OS 18_7 like Mac OS X)", maxTouchPoints: 5 }), "");
  assert.equal(await acceptedAt({ userAgent: "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7)", maxTouchPoints: 5 }), "", "an iPad, which says it is a Mac");
  assert.equal(await acceptedAt({ userAgent: "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7)", maxTouchPoints: 0 }), kinds, "a Mac");
  assert.equal(await acceptedAt({ userAgent: "Mozilla/5.0 (Linux; Android 16)", maxTouchPoints: 5 }), kinds);
});

test("in the plugin, asking for a file asks the plugin, for the kinds the input accepts, and the file it read is taken", async () => {
  const input = fileInput(".rb,.txt,.sonicpi,text/plain,text/x-ruby"), taken = [], asked = [];
  const w = { __sonicPiPlugin: { open: async (kinds) => { asked.push(kinds); return set; } } };
  await filePicker(input, (file) => taken.push(file), () => {}, w)();
  assert.deepEqual(asked, [["rb", "txt", "sonicpi"]]);
  assert.deepEqual(taken, [set]);
  assert.equal(input.clicks, 0, "never the web view's own Open dialog");
});

test("in the plugin, a cancelled Open dialog takes nothing", async () => {
  const input = fileInput(".ini,text/plain"), taken = [], failed = [];
  await filePicker(input, (file) => taken.push(file), (why) => failed.push(why), { __sonicPiPlugin: { open: async () => null } })();
  assert.deepEqual([taken, failed, input.clicks], [[], [], 0]);
});

test("in the plugin, a file it couldn't read takes nothing, and why is said", async () => {
  const input = fileInput(".txt"), taken = [], failed = [];
  const w = { __sonicPiPlugin: { open: async () => { throw new Error("it is larger than 16 MB"); } } };
  await filePicker(input, (file) => taken.push(file), (why) => failed.push(why), w)();
  assert.deepEqual([taken, failed, input.clicks], [[], ["it is larger than 16 MB"], 0]);
});
