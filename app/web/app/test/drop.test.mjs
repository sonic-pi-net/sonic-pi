// SPDX-License-Identifier: AGPL-3.0-or-later
// What dropping files on the code puts in (src/drop.js). A set opens as a set; a file of code (.rb, .txt, .sonicpi)
// goes in as its text; a sound, or a folder of them, goes in as a line that plays it, sitting at the indentation of
// where it lands; any other file goes in as its path in quotes. A browser is never told a path, so there only text
// goes in. The plugin is told the paths (bridge.js), so there everything goes in.
import { test } from "node:test";
import assert from "node:assert/strict";
import { dropped, dragged, draggedKinds, indentAfter, quoted } from "../src/drop.js";

const WAV = "RIFF\u0000\u0000\u0000\u0000WAVE\u0001\u0002";

test("in a browser, a file of code goes in as its text and a sample is left out", () => {
  assert.deepEqual(dropped([{ name: "riff.rb", text: "play 72\n" }], null), { text: "play 72\n" });
  assert.deepEqual(dropped([{ name: "kick.wav", text: WAV }], null), { text: "" });
  assert.deepEqual(dropped([{ name: "folder", text: null }], null), { text: "" }, "a folder can't be read: nothing goes in");
});

test("in the plugin, a sound goes in as a line that plays it", () => {
  assert.deepEqual(dropped([{ name: "kick.wav", text: WAV }], ["/Users/me/samples/kick.wav"]), { text: 'sample "/Users/me/samples/kick.wav"\n' });
  for (const name of ["a.WAV", "a.wave", "a.aif", "a.aiff", "a.flac", "a.ogg", "a.oga", "a.mp3"])
    assert.deepEqual(dropped([{ name, text: WAV }], [`/s/${name}`]), { text: `sample "/s/${name}"\n` }, name);
  // a folder of samples plays as a sample pack does, by its path
  assert.deepEqual(dropped([{ name: "drums", text: null }], ["/Users/me/samples/drums"]), { text: 'sample "/Users/me/samples/drums"\n' });
});

test("in the plugin, a file that is neither code nor sound goes in as its path alone, as native puts it in", () => {
  assert.deepEqual(dropped([{ name: "bass.scsyndef", text: WAV }], ["/Users/me/bass.scsyndef"]), { text: '"/Users/me/bass.scsyndef"\n' });
  assert.deepEqual(dropped([{ name: "notes.csv", text: "a,b\n" }], ["/Users/me/notes.csv"]), { text: '"/Users/me/notes.csv"\n' }, "text, but not code: by its path");
});

test("in the plugin, a file of code still goes in as its text", () => {
  assert.deepEqual(dropped([{ name: "riff.rb", text: "play 72\n" }], ["/Users/me/riff.rb"]), { text: "play 72\n" });
});

test("a path is written as a Ruby string that means that path", () => {
  assert.equal(quoted("/Users/me/kick.wav"), '"/Users/me/kick.wav"');
  assert.equal(quoted("C:\\Users\\me\\kick.wav"), '"C:/Users/me/kick.wav"', "a backslash would be read as an escape: Sonic Pi takes / on Windows");
  assert.equal(quoted('/s/my "best" kick.wav'), '"/s/my \\"best\\" kick.wav"');
  assert.equal(quoted("/s/#{boom}.wav"), '"/s/\\#{boom}.wav"', "not run as code");
  assert.equal(quoted("/s/kick #1.wav"), '"/s/kick #1.wav"', "a # alone is only a #");
});

test("several files go in in the order they were dropped, each on its own line", () => {
  const files = [{ name: "riff.rb", text: "play 72" }, { name: "kick.wav", text: WAV }, { name: "snare.wav", text: WAV }];
  const paths = ["/a/riff.rb", "/a/kick.wav", "/a/snare.wav"];
  assert.deepEqual(dropped(files, paths), { text: 'play 72\nsample "/a/kick.wav"\nsample "/a/snare.wav"\n' });
});

test("the lines made for a file sit at the indentation of where they land; a file's own code is left as it is", () => {
  const files = [{ name: "kick.wav", text: WAV }, { name: "riff.rb", text: "play 72\n" }, { name: "bass.scsyndef", text: WAV }];
  const paths = ["/a/kick.wav", "/a/riff.rb", "/a/bass.scsyndef"];
  assert.deepEqual(dropped(files, paths, "  "), { text: '  sample "/a/kick.wav"\nplay 72\n  "/a/bass.scsyndef"\n' });
});

test("the indentation of a line that lands is that of the line above it, one step in after a line that opens a block", () => {
  assert.equal(indentAfter(""), "");
  assert.equal(indentAfter("play 60"), "");
  assert.equal(indentAfter("  sleep 1"), "  ");
  assert.equal(indentAfter("live_loop :drums do"), "  ");
  assert.equal(indentAfter("  4.times do |i|   # four"), "    ");
  assert.equal(indentAfter("  with_fx :reverb do"), "    ");
  assert.equal(indentAfter("define :boom do"), "  ");
  assert.equal(indentAfter("  if one_in(3)"), "    ");
  assert.equal(indentAfter("def boom"), "  ");
  assert.equal(indentAfter("end"), "", "after a block closes, back at its level");
  assert.equal(indentAfter("  end"), "  ");
  assert.equal(indentAfter("puts 'I do'"), "", "a do that is not the line's last word opens nothing");
  assert.equal(indentAfter("x = 1 if ready"), "", "an if after the statement opens nothing");
  assert.equal(indentAfter("\tplay 60"), "\t", "a tab is kept as it is");
});

test("in the plugin, a file whose path the plugin doesn't know is treated as in a browser", () => {
  assert.deepEqual(dropped([{ name: "kick.wav", text: WAV }, { name: "riff.rb", text: "play 72\n" }], ["", ""]), { text: "play 72\n" });
});

test("a set among the files opens as a set, and nothing goes in", () => {
  const set = { name: "gig.sonicpi", text: "#-- Sonic Pi Set v1\n#-- buffer 0\nplay 80\n" };
  assert.deepEqual(dropped([{ name: "kick.wav", text: WAV }, set], ["/a/kick.wav", "/a/gig.sonicpi"]), { set });
  assert.deepEqual(dropped([set], null), { set });
});

test("files being dragged, their paths known, are shown as what they will be: named, with the lines they will make", () => {
  assert.deepEqual(dragged(["/Users/me/samples/kick.wav"], "  "), { title: "kick.wav", code: '  sample "/Users/me/samples/kick.wav"\n' });
  assert.deepEqual(dragged(["/a/kick.wav", "C:\\b\\snare.flac"]), { title: "kick.wav, snare.flac", code: 'sample "/a/kick.wav"\nsample "C:/b/snare.flac"\n' });
  // a folder has no extension to tell it by: its dragging says so (the plugin knows)
  assert.deepEqual(dragged(["/a/drums/"]), { title: "drums", code: 'sample "/a/drums"\n' });
  // a file of code is named, but what is in it isn't known until it is dropped
  assert.deepEqual(dragged(["/a/riff.rb"]), { title: "riff.rb", code: "" });
  assert.deepEqual(dragged(["/a/riff.rb", "/a/kick.wav"]), { title: "riff.rb, kick.wav", code: 'sample "/a/kick.wav"\n' });
  assert.deepEqual(dragged([]), { title: "", code: "" });
});

// Windows, where the plugin tells a path with its backslashes and a folder's with a slash after it (lib.rs told)
test("in the plugin on Windows, a dropped sound, folder or other file goes in with / for every backslash", () => {
  assert.deepEqual(dropped([{ name: "kick 01.wav", text: WAV }], ["C:\\Users\\me\\samples\\kick 01.wav"]), { text: 'sample "C:/Users/me/samples/kick 01.wav"\n' });
  assert.deepEqual(dropped([{ name: "drums", text: null }], ["C:\\Users\\me\\samples\\drums/"], "  "), { text: '  sample "C:/Users/me/samples/drums"\n' }, "a folder: one clean path, no slash left at its end");
  assert.deepEqual(dropped([{ name: "bass.scsyndef", text: WAV }], ["D:\\synths\\bass.scsyndef"]), { text: '"D:/synths/bass.scsyndef"\n' });
  assert.deepEqual(dropped([{ name: "riff.rb", text: "play 72\n" }], ["C:\\Users\\me\\riff.rb"]), { text: "play 72\n" }, "a file of code is still its text");
  // a share on another machine, and a whole drive
  assert.deepEqual(dropped([{ name: "kit", text: null }], ["\\\\studio\\share\\kit/"]), { text: 'sample "//studio/share/kit"\n' });
  assert.deepEqual(dropped([{ name: "E:\\", text: null }], ["E:\\/"]), { text: 'sample "E:/"\n' }, "a drive keeps the slash that makes it one");
  // a folder with a dot in its name is a folder still (the plugin's slash says so), not a file of code or a sound
  assert.deepEqual(dropped([{ name: "loops.rb", text: null }], ["C:\\packs\\loops.rb/"]), { text: 'sample "C:/packs/loops.rb"\n' });
});

test("a Windows path is written so that Ruby reads nothing in it as code or as the string's end", () => {
  assert.equal(quoted("C:\\s\\my \"best\" kick.wav"), '"C:/s/my \\"best\\" kick.wav"');
  assert.equal(quoted("C:\\s\\#{boom}.wav"), '"C:/s/\\#{boom}.wav"');
  assert.equal(quoted("C:\\new\\tom.wav"), '"C:/new/tom.wav"', "no \\n or \\t left to be read as a newline or a tab");
});

test("files being dragged, only their kinds known, are shown as how many they are and the lines the sounds will make", () => {
  // the plugin on Windows: paths come with the drop, so a sound's line is shown with its path still to come
  assert.deepEqual(draggedKinds(["audio/wav"], "  ", true), { title: "1 sound", code: '  sample "…"\n' });
  assert.deepEqual(draggedKinds(["audio/wav", "audio/flac"], "", true), { title: "2 sounds", code: 'sample "…"\nsample "…"\n' });
  // a folder, a file of code and a file Windows knows no kind for all say "", and can't be told apart
  assert.deepEqual(draggedKinds([""], "", true), { title: "1 file", code: "" });
  assert.deepEqual(draggedKinds(["text/plain", "", "application/zip"], "", true), { title: "3 files", code: "" });
  assert.deepEqual(draggedKinds(["", "AUDIO/MPEG"], "  ", true), { title: "2 files", code: '  sample "…"\n' });
});

test("in a browser, files being dragged are counted but promise no line, as a sound puts none in there", () => {
  assert.deepEqual(draggedKinds(["audio/wav"], "  ", false), { title: "1 sound", code: "" });
  assert.deepEqual(draggedKinds(["audio/wav", "text/plain"]), { title: "2 files", code: "" });
});

test("a drag that says nothing of its files is shown as an empty slot", () => {
  assert.deepEqual(draggedKinds([], "", true), { title: "", code: "" });
});
