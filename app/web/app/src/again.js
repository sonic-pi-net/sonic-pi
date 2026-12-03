// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The page a buyer who has lost their licence email asks for it again on (site/pages/plugin-licence.html). The form
// posts the address to the shop (the sonic-pi-shop repository's licences/door.rb, POST /plugin/licence/again), which
// posts that address's letter again if it has a licence: the same licence, links and invite, to the address it was
// bought with and no other. The shop's answer is the same whether or not the address has one, so the page's is too:
// nobody learns here who has bought. Only an answer that is not the shop's (it is down, or asked too often) is said.

export const AGAIN_PATH = "/plugin/licence/again";

/** Whether `text` could be an email address: something, an @, something with a dot in it. The shop decides the rest. */
export function looksLikeEmail(text) {
  return /^[^\s@]+@[^\s@]+\.[^\s@]+$/.test(String(text ?? "").trim());
}

/** What the page says after the shop's answer: "sent" for its own (2xx), "busy" when asked too often, else "failed". */
export function saidFor(status) {
  if (status >= 200 && status < 300) return "sent";
  return status === 429 || status === 503 ? "busy" : "failed";
}

const WORDS = {
  empty: "Please enter your email address",
  sending: "Sending…",
  busy: "Too many tries just now. Please wait a minute and try again.",
  failed: "Sorry, there was an issue. Please try again or email support@sonic-pi.net",
};

/** Wires `form` (.again-form) to the shop. `post(path, body)` resolves to an object with a `status`. */
export function mountAgain(form, { post = (path, body) => fetch(path, { method: "POST", cache: "no-store",
  headers: { "content-type": "application/x-www-form-urlencoded" }, body }) } = {}) {
  const page = form.closest(".again") ?? document;
  const field = form.querySelector(".again-email"), said = form.querySelector(".again-said"), send = form.querySelector(".again-send");
  const sent = page.querySelector(".again-sent"), intro = page.querySelector(".again-intro");
  const address = page.querySelector(".again-address"), other = page.querySelector(".again-other");
  form.hidden = false;
  const say = (text) => { said.textContent = text; };
  // the form, or what it gives way to once sent; the words that ask for an address go with the form
  const show = (done) => { form.hidden = done; sent.hidden = !done; if (intro) intro.hidden = done; };
  field.addEventListener("input", () => { if (said.textContent === WORDS.empty) say(""); });
  form.addEventListener("submit", async (e) => {
    e.preventDefault();
    const email = field.value.trim();
    if (!looksLikeEmail(email)) { say(WORDS.empty); field.focus(); return; }
    send.disabled = true;
    say(WORDS.sending);
    let outcome;
    try { outcome = saidFor((await post(AGAIN_PATH, `email=${encodeURIComponent(email)}`)).status); } catch { outcome = "failed"; }
    send.disabled = false;
    if (outcome !== "sent") { say(WORDS[outcome]); return; }
    // the form gives way to what was done: the same words for any address, with the address typed said back, so a
    // slip in it is seen
    say("");
    if (address) address.textContent = email;
    show(true);
  });
  // another address: the form again, with the one typed still in it to be put right
  other?.addEventListener("click", () => { show(false); field.focus(); });
}
