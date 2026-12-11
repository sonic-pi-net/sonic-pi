// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Script for site/pages/plugin-news.html, where a plugin buyer opts in or out of release emails with one checkbox.
//
// Emails link to the page as plugin-news.html#n=<licence number>&s=<signature>. The shop makes the signature
// (sonic-pi-shop, licences/news.rb). Both values are in the URL fragment, so the browser never sends them in the page
// request and the web server's log does not contain them.
//
// On load, mountNews() POSTs n and s to /plugin/news (sonic-pi-shop, licences/door.rb), sets the checkbox to the
// saved choice, and shows "Hi <name>," when the response has the name on the licence. Loading the page does not opt anyone in, because mail scanners open links. Each change of the checkbox
// POSTs again with wants=yes or wants=no and asked=<the checkbox's label text>, which the shop stores as the consent
// record.
//
// With no valid fragment, or when the shop answers 404, mountNews() redirects to the home page.

export const NEWS_PATH = "/plugin/news";

/** Parses a URL fragment like "#n=SP-ABCDE-12345&s=<signature>". Returns { n, s }, or null if either value is missing
 *  or malformed. */
export function linkIn(hash) {
  const given = new URLSearchParams(String(hash ?? "").replace(/^#/, ""));
  const n = given.get("n") ?? "", s = given.get("s") ?? "";
  return /^SP-[A-Z0-9]{5}-[A-Z0-9]{5}$/.test(n) && /^[\w-]{40,100}$/.test(s) ? { n, s } : null;
}

const WORDS = {
  savedOn: "Saved. We'll email you when a new version is released.",
  savedOff: "Saved. We won't email you about new versions.",
  busy: "Too many tries just now. Please wait a minute and try again.",
  failed: "Sorry, there was an issue. Please try again or email support@sonic-pi.net",
  // Shown when the first request fails. The checkbox is hidden then, and a reload would not help, because the site's
  // router removes the fragment from the address bar. So these messages point back to the link in the email.
  openBusy: "Too many tries just now. Please wait a minute and open the link in your email again.",
  openFailed: "Sorry, there was an issue. Please open the link in your email again later, or email support@sonic-pi.net",
};

/** Sets up the .news-choice element `host`. The options exist so tests can replace them:
 *  - hash: the URL fragment holding the licence number and signature.
 *  - post(path, body): sends a form POST and resolves to an object with `status` and `json()`.
 *  - forget(): removes the fragment from the address bar after a successful load.
 *  - leave(): redirects to the home page.
 *  The returned promise resolves after the first response has been handled. */
export async function mountNews(host, { hash = location.hash,
  post = (path, body) => fetch(path, { method: "POST", cache: "no-store", headers: { "content-type": "application/x-www-form-urlencoded" }, body }),
  forget = () => history.replaceState(null, "", location.pathname + location.search),
  leave = () => location.replace("./") } = {}) {
  const link = linkIn(hash);
  if (!link) return leave();
  const label = host.querySelector(".news-label"), box = host.querySelector(".news-box"), status = host.querySelector(".news-status");
  const greeting = host.querySelector(".news-greeting"), nameText = host.querySelector(".news-name");
  const questionText = host.querySelector(".news-question").textContent.replace(/\s+/g, " ").trim();
  const linkFields = `n=${encodeURIComponent(link.n)}&s=${encodeURIComponent(link.s)}`;
  const setStatus = (text) => { status.textContent = text; };

  // The licence name from the most recent 200 response that had one. Only the first response is expected to.
  let name = "";
  // POSTs `body` and returns the `wants` boolean from a 200 response. Otherwise returns "gone" (404: unknown link or
  // revoked licence), "busy" (429 or 503) or "failed" (anything else, including a network error).
  const request = async (body) => {
    try {
      const response = await post(NEWS_PATH, body);
      if (response.status === 404) return "gone";
      if (response.status === 429 || response.status === 503) return "busy";
      const data = response.status === 200 ? await response.json() : null;
      if (typeof data?.wants !== "boolean") return "failed";
      if (typeof data.name === "string" && data.name.trim()) name = data.name.trim();
      return data.wants;
    } catch { return "failed"; }
  };

  // The choice the shop last confirmed. The checkbox is set back to it when a change fails to save.
  let saved = false;
  box.addEventListener("change", async () => {
    box.disabled = true;
    const result = await request(`${linkFields}&wants=${box.checked ? "yes" : "no"}&asked=${encodeURIComponent(questionText)}`);
    box.disabled = false;
    if (typeof result !== "boolean") {
      box.checked = saved;
      return setStatus(WORDS[result === "busy" ? "busy" : "failed"]);
    }
    saved = box.checked = result;
    setStatus(result ? WORDS.savedOn : WORDS.savedOff);
  });

  const current = await request(linkFields);
  if (current === "gone") return leave();
  host.hidden = false;
  if (typeof current !== "boolean") {
    label.hidden = true;
    return setStatus(WORDS[current === "busy" ? "openBusy" : "openFailed"]);
  }
  saved = box.checked = current;
  if (name) {
    nameText.textContent = name;   // textContent, so a name is never parsed as HTML
    greeting.hidden = false;
  }
  forget();
}
