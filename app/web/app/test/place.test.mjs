// The place a plugin's page was left at, said to its plugin as its address and gone back to when its window opens
// again (src/place.js).
import { test } from "node:test";
import assert from "node:assert/strict";
import { placeOf, placeKept, keepPlace } from "../src/place.js";

const isPage = (file) => ["code.html", "examples.html", "tutorial-02.html"].includes(file);

test("an address is a place by its file and its anchor", () => {
  assert.equal(placeOf({ pathname: "/examples.html", hash: "#example-acid" }), "examples.html#example-acid");
  assert.equal(placeOf({ pathname: "/examples.html", hash: "" }), "examples.html");
  assert.equal(placeOf({ pathname: "/code.html", hash: "" }), "code.html");
  assert.equal(placeOf({ pathname: "/", hash: "" }), null, "an address that names no file is no place");
});

test("a program in the address is not part of the place: the editor is", () => {
  assert.equal(placeOf({ pathname: "/code.html", hash: "#code=abc-DEF_123" }), "code.html");
  assert.equal(placeOf({ pathname: "/code.html", hash: "#docs/synths/pluck" }), "code.html");
});

test("a kept place is gone back to only when it is one of the page's own files", () => {
  assert.equal(placeKept(null, isPage), null, "nothing kept yet");
  assert.equal(placeKept(undefined, isPage), null);
  assert.equal(placeKept("examples.html#example-acid", isPage), "examples.html#example-acid");
  for (const bad of ["https://example.com/examples.html", "//example.com/x.html", "../examples.html", "elsewhere.html", "examples.html#a b", "examples.html?x=1", 7, { file: "examples.html" }]) {
    assert.equal(placeKept(bad, isPage), null, `not gone back to: ${JSON.stringify(bad)}`);
  }
});

test("the place is said as the address changes, however it changes, and only when it has changed", () => {
  const location = { pathname: "/code.html", hash: "" }, heard = new Map(), said = [], moves = [];
  const move = (how) => (_s, _t, url) => { moves.push([how, url]); [location.pathname, location.hash = ""] = `/${url}`.split(/(?=#)/); };
  const history = { pushState: move("push"), replaceState: move("replace") };
  keepPlace({ history, location, keep: (place) => said.push(place), listen: (type, fn) => heard.set(type, fn) });
  assert.deepEqual(said, ["code.html"], "where the page is as it starts");
  history.pushState(null, "", "examples.html");
  history.replaceState(null, "", "examples.html#example-acid");
  history.replaceState(null, "", "examples.html#example-acid");   // the same again: not said twice
  assert.deepEqual(moves.length, 3, "the address still changes as asked");
  Object.assign(location, { pathname: "/code.html", hash: "" });   // Back
  heard.get("popstate")();
  assert.deepEqual(said, ["code.html", "examples.html", "examples.html#example-acid", "code.html"]);
});
