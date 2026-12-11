// SPDX-License-Identifier: AGPL-3.0-or-later
// Tests for news.js, the script of the release news opt-in page (site/pages/plugin-news.html).
import test from "node:test";
import assert from "node:assert/strict";
import { mountNews, linkIn, NEWS_PATH } from "../src/news.js";

const NUMBER = "SP-ABCDE-12345", SIGNATURE = "sZ8_w-".repeat(7) + "Q";   // 43 characters, the length of the shop's signatures
const HASH = `#n=${NUMBER}&s=${SIGNATURE}`;
const LINK = `n=${NUMBER}&s=${SIGNATURE}`;
const QUESTION = "Notify me by email when new versions are released.";

// Fake versions of the DOM elements mountNews() uses.
function page() {
  const el = (extra = {}) => ({ hidden: false, textContent: "", disabled: false, checked: false, listeners: {},
    addEventListener(type, fn) { this.listeners[type] = fn; }, ...extra });
  const question = el({ textContent: `  ${QUESTION}\n` }), label = el(), box = el(), status = el(), greeting = el({ hidden: true }), name = el();
  const parts = { ".news-question": question, ".news-label": label, ".news-box": box, ".news-status": status, ".news-greeting": greeting, ".news-name": name };
  const host = el({ hidden: true, querySelector: (s) => parts[s] });
  // Sets the checkbox as a click would and runs the change listener.
  const tick = (checked) => { box.checked = checked; return box.listeners.change(); };
  return { host, label, box, status, greeting, name, tick };
}

// Fake shop: post() returns the given answers in order and records each call in `posts`. "down" makes it throw.
function shop(...answers) {
  const posts = [];
  const post = async (path, body) => {
    posts.push([path, body]);
    const answer = answers.shift();
    if (answer === "down") throw new Error("offline");
    return { status: answer.status, json: async () => answer.body };
  };
  return { posts, post };
}

const mount = (p, s, hash = HASH) => {
  const forgot = [], left = [];
  return { forgot, left, done: mountNews(p.host, { hash, post: s.post, forget: () => forgot.push(true), leave: () => left.push(true) }) };
};

test("linkIn() returns n and s from a valid fragment, and null for a missing or malformed one", () => {
  assert.deepEqual(linkIn(HASH), { n: NUMBER, s: SIGNATURE });
  assert.deepEqual(linkIn(`#s=${SIGNATURE}&n=${NUMBER}`), { n: NUMBER, s: SIGNATURE });
  for (const no of ["", "#", "#news", `#n=${NUMBER}`, `#s=${SIGNATURE}`, `#n=sp-abcde-12345&s=${SIGNATURE}`, `#n=${NUMBER}&s=short`,
    `#n=${NUMBER}&s=${SIGNATURE}%26wants%3Dyes`, `#n=${NUMBER}X&s=${SIGNATURE}`, null, undefined]) assert.equal(linkIn(no), null, String(no));
});

test("with no valid fragment, mountNews() redirects to the home page without calling the shop", async () => {
  for (const hash of ["", "#news", `#n=${NUMBER}&s=short`]) {
    const p = page(), s = shop();
    const { forgot, left, done } = mount(p, s, hash);
    await done;
    assert.deepEqual(s.posts, [], hash);
    assert.deepEqual(left, [true], hash);
    assert.equal(p.host.hidden, true);
    assert.deepEqual(forgot, []);
  }
});

test("on load, mountNews() POSTs only n and s, then shows the checkbox unticked when the shop returns wants: false", async () => {
  const p = page(), s = shop({ status: 200, body: { wants: false } });
  const { forgot, left, done } = mount(p, s);
  await done;
  assert.deepEqual(left, [], "no redirect for a valid link");
  assert.deepEqual(s.posts, [[NEWS_PATH, LINK]], "the first POST has no wants field");
  assert.equal(NEWS_PATH, "/plugin/news");
  assert.deepEqual([p.host.hidden, p.label.hidden, p.box.checked], [false, false, false]);
  assert.equal(p.status.textContent, "");
  assert.deepEqual(forgot, [true], "forget() is called once after a successful load");
});

test("when the shop returns wants: true, the checkbox is shown ticked", async () => {
  const p = page(), s = shop({ status: 200, body: { wants: true } });
  await mount(p, s).done;
  assert.deepEqual([p.host.hidden, p.label.hidden, p.box.checked], [false, false, true]);
  assert.equal(p.status.textContent, "");
});

test("ticking the checkbox POSTs wants=yes with the label text, unticking POSTs wants=no, and the status line confirms each", async () => {
  const p = page(), s = shop({ status: 200, body: { wants: false } }, { status: 200, body: { wants: true } }, { status: 200, body: { wants: false } });
  await mount(p, s).done;
  await p.tick(true);
  assert.deepEqual(s.posts[1], [NEWS_PATH, `${LINK}&wants=yes&asked=${encodeURIComponent(QUESTION)}`]);
  assert.equal(p.box.checked, true);
  assert.equal(p.status.textContent, "Saved. We'll email you when a new version is released.");
  await p.tick(false);
  assert.deepEqual(s.posts[2], [NEWS_PATH, `${LINK}&wants=no&asked=${encodeURIComponent(QUESTION)}`]);
  assert.equal(p.box.checked, false);
  assert.equal(p.status.textContent, "Saved. We won't email you about new versions.");
});

test("the greeting shows the name the shop returns, and stays hidden when the shop returns none", async () => {
  const named = page();
  await mount(named, shop({ status: 200, body: { wants: false, name: "Ada Lovelace" } })).done;
  assert.deepEqual([named.greeting.hidden, named.name.textContent], [false, "Ada Lovelace"]);
  for (const body of [{ wants: true }, { wants: true, name: "" }, { wants: true, name: "   " }, { wants: true, name: 42 }, { wants: true, name: null }]) {
    const p = page();
    await mount(p, shop({ status: 200, body })).done;
    assert.deepEqual([p.greeting.hidden, p.name.textContent, p.box.checked], [true, "", true], JSON.stringify(body));
  }
});

test("the checkbox is disabled during a request and enabled again after it", async () => {
  const p = page();
  let answer;
  const posts = [];
  const post = (path, body) => { posts.push(body); return posts.length === 1 ? Promise.resolve({ status: 200, json: async () => ({ wants: false }) }) : new Promise((resolve) => { answer = resolve; }); };
  await mountNews(p.host, { hash: HASH, post, forget() {} });
  const changed = p.tick(true);
  assert.equal(p.box.disabled, true);
  answer({ status: 200, json: async () => ({ wants: true }) });
  await changed;
  assert.equal(p.box.disabled, false);
  assert.equal(posts.length, 2);
});

test("when the shop answers 404, mountNews() redirects to the home page", async () => {
  const p = page(), s = shop({ status: 404, body: {} });
  const { forgot, left, done } = mount(p, s);
  await done;
  assert.deepEqual(left, [true]);
  assert.equal(p.host.hidden, true);
  assert.deepEqual(forgot, []);
});

test("when the first request fails, an error message is shown and the checkbox stays hidden", async () => {
  for (const [answer, words] of [["down", /^Sorry, there was an issue\. Please open the link in your email again later, or email support@sonic-pi\.net$/],
    [{ status: 502, body: {} }, /^Sorry, there was an issue\./], [{ status: 429, body: {} }, /Please wait a minute and open the link in your email again\.$/],
    [{ status: 200, body: { wants: "yes" } }, /^Sorry, there was an issue\./], [{ status: 200, body: null }, /^Sorry, there was an issue\./]]) {
    const p = page(), s = shop(answer);
    const { forgot, left, done } = mount(p, s);
    await done;
    assert.deepEqual(left, [], "no redirect when the request fails");
    assert.match(p.status.textContent, words);
    assert.deepEqual([p.host.hidden, p.label.hidden], [false, true]);
    assert.deepEqual(forgot, []);
  }
});

test("when a change's request fails, an error message is shown, the checkbox goes back to its saved value, and a second change works", async () => {
  for (const [answer, words] of [["down", /^Sorry, there was an issue\. Please try again or email support@sonic-pi\.net$/],
    [{ status: 500, body: {} }, /^Sorry, there was an issue\. Please try again/], [{ status: 404, body: {} }, /^Sorry, there was an issue\. Please try again/],
    [{ status: 429, body: {} }, /^Too many tries just now\. Please wait a minute and try again\.$/]]) {
    const p = page(), s = shop({ status: 200, body: { wants: false } }, answer, { status: 200, body: { wants: true } });
    await mount(p, s).done;
    await p.tick(true);
    assert.match(p.status.textContent, words);
    assert.equal(p.box.checked, false, "back to the saved value");
    assert.equal(p.box.disabled, false);
    await p.tick(true);
    assert.equal(p.box.checked, true);
    assert.equal(p.status.textContent, "Saved. We'll email you when a new version is released.");
  }
});
