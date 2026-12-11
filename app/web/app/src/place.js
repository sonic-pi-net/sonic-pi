// SPDX-License-Identifier: AGPL-3.0-or-later
// The place a page was left at, for a page that is made again with no address of its own to come back by: a plugin's,
// whose window always opens at the editor's address (app/plugin/core/lib.rs), each window a new page. The page's
// address already says where it is (main.js route, info.js go): the editor, a page of the site, an anchor on one, an
// example's card. So the address is what is kept: the page says it to its plugin as it changes, the plugin hands it
// to the page its next window makes (plugin/core/lib.rs: "place", __sonicPiPluginPlace), and that page is put at it
// before it routes, as if it had been loaded there. The plugin keeps it while it lives and not in its host's
// project: a project opens on the editor.

const ANCHOR = /^#[\w.-]+$/;        // an anchor of a page's: #example-acid. Not a program (#code=…) or a docs page (#docs/…): the editor's own, taken out of the address as they are read
const PLACE = /^([\w-]+\.html)(#[\w.-]+)?$/;

/** The place an address is: its file and its anchor ("examples.html#example-acid"), or null if it names no file. */
export function placeOf({ pathname, hash }) {
  const file = pathname.split("/").pop();
  if (!file) return null;
  return file + (ANCHOR.test(hash) ? hash : "");
}

/** The place `kept` (what the plugin handed over) is, if it can be gone back to: a file of the page's own
 *  (isPage(file)), with or without an anchor, and nothing else in it. null otherwise. */
export function placeKept(kept, isPage) {
  const m = typeof kept === "string" ? PLACE.exec(kept) : null;
  return m && isPage(m[1]) ? kept : null;
}

/** Says the place to `keep` as the address changes: where it is now, and after each pushState, replaceState and
 *  step through the history (listen("popstate", fn)). Said only when it has changed. */
export function keepPlace({ history, location, keep: say, listen }) {
  let last = null;
  const keep = () => {
    const place = placeOf(location);
    if (!place || place === last) return;
    last = place;
    say(place);
  };
  for (const how of ["pushState", "replaceState"]) {
    const change = history[how];
    history[how] = function (...args) { const done = change.apply(this, args); keep(); return done; };
  }
  listen("popstate", keep);
  keep();
}
