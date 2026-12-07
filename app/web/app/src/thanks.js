// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The thank-you page's own licence (site/pages/plugin-thanks.html). Polar sends a buyer back to the page with its
// checkout's id in the address (?checkout_id=), and the shop answers for that checkout (the sonic-pi-shop
// repository's licences/door.rb, GET /plugin/licence?checkout=): 200 and the licence, its download links and the
// address it was emailed to, and the buyer's invite to the Plugin Lounge when the sale has one; 202 not yet, for Polar's notice of the sale can come after the buyer does, so it is
// asked again. Any other answer, and the page reads as it does with no script: the licence is in the letter. No
// answer in a minute, and the page says so, with where to write. A licence is shown being made for a few seconds
// however soon the shop has it, which is mostly at once: the making is part of the page, not a wait for the shop.

const EVERY_MS = 2000;
const TRIES = 30;   // a minute of asking
const MAKING_MS = 3000;   // the least time the licence is shown being made

/** Fills `host` (.thanks-licence) with the licence of the checkout in `search`, as the shop gives it. A page opened
 *  with no checkout (a visit, not a sale) is left as it is. */
export function mountThanksLicence(host, { search = location.search, ask = (url) => fetch(url, { cache: "no-store" }),
  wait = (ms) => new Promise((r) => setTimeout(r, ms)), now = () => Date.now() } = {}) {
  const checkout = new URLSearchParams(search).get("checkout_id");
  if (!checkout) return;
  const began = now();
  const page = host.closest(".thanks") ?? document;
  const making = host.querySelector(".thanks-making"), ready = host.querySelector(".thanks-ready"), slow = host.querySelector(".thanks-slow");
  host.hidden = false;

  const show = (shown) => {
    host.querySelector(".thanks-licence-text").textContent = shown.licence;
    host.querySelector(".thanks-address").textContent = shown.email;
    for (const os of ["mac", "windows"]) {
      const a = host.querySelector(`[data-os="${os}"]`);
      if (shown[os]) a.href = shown[os]; else a.hidden = true;
    }
    // the lounge's button, in place of "Your invitation is in the licence email": only for an https link
    const join = page.querySelector(".thanks-lounge-join");
    if (join && typeof shown.lounge === "string" && shown.lounge.startsWith("https://")) {
      join.querySelector("a").href = shown.lounge;
      join.hidden = false;
      for (const e of page.querySelectorAll(".thanks-lounge-inbox")) e.hidden = true;
    }
    making.hidden = true;
    ready.hidden = false;
    // what the letter's section said is said here now, with the address it went to
    for (const e of page.querySelectorAll(".thanks-inbox")) e.hidden = true;
  };

  // its words change as it is used (its icons are the page's: .copied shows the tick in place of the copy mark)
  const copy = host.querySelector(".thanks-copy");
  const label = copy.querySelector(".thanks-copy-label") ?? copy;
  const said = label.textContent;
  copy.addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(host.querySelector(".thanks-licence-text").textContent);
      label.textContent = "Copied";
      copy.classList.add("copied");
    } catch {
      // no clipboard to write to (a browser that keeps it to itself): the licence selected, to copy by hand
      const range = document.createRange();
      range.selectNodeContents(host.querySelector(".thanks-licence-text"));
      getSelection().removeAllRanges();
      getSelection().addRange(range);
      label.textContent = "Selected: copy it with your keyboard";
    }
    setTimeout(() => { label.textContent = said; copy.classList.remove("copied"); }, 2500);
  });

  (async () => {
    for (let tried = 0; tried < TRIES; tried++) {
      let answer = null;
      try { answer = await ask(`/plugin/licence?checkout=${encodeURIComponent(checkout)}`); } catch {}
      if (answer?.status === 200) {
        const shown = await answer.json().catch(() => null);
        if (shown?.licence) {
          await wait(Math.max(0, MAKING_MS - (now() - began)));
          return show(shown);
        }
      }
      // gone (a day after the sale, or refunded), or not a checkout of ours: the page as it is without this
      if (answer && [404, 410].includes(answer.status)) { host.hidden = true; return; }
      await wait(EVERY_MS);   // not yet, or no answer: asked again
    }
    making.hidden = true;
    slow.hidden = false;
  })();
}
