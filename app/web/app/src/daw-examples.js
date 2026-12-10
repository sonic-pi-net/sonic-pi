// SPDX-License-Identifier: AGPL-3.0-or-later
// What suits a DAW in an example. In the plugin a program that sets no tempo takes the host's; one that sets a tempo
// (use_bpm 120, use_sample_bpm) plays on at that whatever the host does. The site's examples
// (site/data/example-cards.json) are all written to take the tempo they are played at, and a test holds them to it
// (test/daw-examples.test.mjs).

/** Whether a program sets a tempo: use_bpm or with_bpm with anything but :link, or use_sample_bpm. */
export function setsOwnTempo(code) {
  return code.split("\n").some((line) => {
    const bare = line.replace(/#.*$/, "");   // the line without its comment
    return /\buse_sample_bpm\b/.test(bare) || /\b(?:use|with)_bpm\b\s*\(?\s*(?!:link\b)\S/.test(bare);
  });
}
