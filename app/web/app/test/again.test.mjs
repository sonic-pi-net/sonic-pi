// SPDX-License-Identifier: AGPL-3.0-or-later
// The "send my licence again" form (again.js): what it posts, and that it says the same for any address.
import test from "node:test";
import assert from "node:assert/strict";
import { mountAgain, looksLikeEmail, saidFor, AGAIN_PATH } from "../src/again.js";

// the few parts of a page the form touches
function page() {
  const el = (extra = {}) => ({ hidden: false, textContent: "", value: "", disabled: false, listeners: {}, focused: 0,
    addEventListener(type, fn) { this.listeners[type] = fn; }, focus() { this.focused++; }, ...extra });
  const field = el(), said = el(), send = el(), sent = el({ hidden: true });
  const parts = { ".again-email": field, ".again-said": said, ".again-send": send };
  const form = el({ hidden: true, querySelector: (s) => parts[s], closest: () => ({ querySelector: () => sent }) });
  const submit = () => form.listeners.submit({ preventDefault() {} });
  return { form, field, said, send, sent, submit };
}

test("an address is something, an @ and something with a dot; the shop decides the rest", () => {
  for (const ok of ["ada@example.com", "  ada@example.com  ", "a.b+c@sub.example.co.uk"]) assert.equal(looksLikeEmail(ok), true, ok);
  for (const no of ["", "ada", "ada@", "@example.com", "ada@example", "ada @example.com", null, undefined]) assert.equal(looksLikeEmail(no), false, String(no));
});

test("the shop's own answers are all 'sent'; asked too often is 'busy'; anything else failed", () => {
  for (const s of [200, 202, 204]) assert.equal(saidFor(s), "sent");
  for (const s of [429, 503]) assert.equal(saidFor(s), "busy");
  for (const s of [400, 403, 404, 500, 502, 0]) assert.equal(saidFor(s), "failed");
});

test("the form is shown by its script, posts the address to the shop, and gives way to the same words for any address", async () => {
  for (const email of ["ada@example.com", "nobody-who-bought@example.com"]) {
    const p = page(), posts = [];
    mountAgain(p.form, { post: async (path, body) => { posts.push([path, body]); return { status: 204 }; } });
    assert.equal(p.form.hidden, false, "shown once its script is there");
    p.field.value = `  ${email} `;
    await p.submit();
    assert.deepEqual(posts, [[AGAIN_PATH, `email=${encodeURIComponent(email)}`]]);
    assert.equal(p.form.hidden, true);
    assert.equal(p.sent.hidden, false);
    assert.equal(p.send.disabled, false);
  }
  assert.equal(AGAIN_PATH, "/plugin/licence/again");
});

test("nothing is posted for what is not an address, and the form says what it needs", async () => {
  const p = page(), posts = [];
  mountAgain(p.form, { post: async (...a) => { posts.push(a); return { status: 204 }; } });
  p.field.value = "ada";
  await p.submit();
  assert.deepEqual(posts, []);
  assert.match(p.said.textContent, /email address you bought with/);
  assert.equal(p.field.focused, 1);
  assert.equal(p.sent.hidden, true);
  p.field.listeners.input();
  assert.equal(p.said.textContent, "", "the note goes as the buyer types");
});

test("a shop that is down, or asked too often, is said, and the form stays to try again", async () => {
  for (const [answer, words] of [[{ status: 429 }, /Wait a minute/], [{ status: 502 }, /Sorry, there was an issue\. Please try again or email support@sonic-pi\.net$/], [null, /Sorry, there was an issue\. Please try again or email support@sonic-pi\.net$/]]) {
    const p = page();
    mountAgain(p.form, { post: async () => { if (!answer) throw new Error("offline"); return answer; } });
    p.field.value = "ada@example.com";
    await p.submit();
    assert.match(p.said.textContent, words);
    assert.equal(p.form.hidden, false);
    assert.equal(p.sent.hidden, true);
    assert.equal(p.send.disabled, false);
  }
});

test("the button is off while the shop is asked, so one press is one letter", async () => {
  const p = page();
  let answer;
  mountAgain(p.form, { post: () => new Promise((resolve) => { answer = resolve; }) });
  p.field.value = "ada@example.com";
  const submitted = p.submit();
  assert.equal(p.send.disabled, true);
  assert.equal(p.said.textContent, "Sending…");
  answer({ status: 204 });
  await submitted;
  assert.equal(p.send.disabled, false);
});
