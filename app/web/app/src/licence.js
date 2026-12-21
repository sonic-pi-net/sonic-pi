// SPDX-License-Identifier: AGPL-3.0-or-later
// The plugin's licence, as its page shows it. The plugin itself says how it stands (app/plugin/core/licence.rs: it
// reads the licence its user keeps, checks it with no network, and runs no code without one); this is the screen
// that asks for a licence when there is none, and the words for why one was refused.
//
// Entering one is a paste: the email the licence came in, whole, or the licence alone. A paste is sent at once, with
// no button to find; a refusal says what to do about it, in words alone (no red: the screen is Sonic Pi's pink),
// and leaves the text there to be put right; a licence taken
// is thanked by name: the thanks fade in, stay a few seconds and fade out, or go when Begin is pressed.
//
//   page → plugin   { t: "licence" }                  how do I stand?
//                   { t: "licenceEnter", text }       a licence a person entered
//                   { t: "licenceUseCopied" }         take the licence the plugin found copied
//   plugin → page   SAYS_LICENCE, JSON                { licensed: true, name, id } or { licensed: false, why, from?, until?, copied? }
//                                                     copied: whose licence the plugin found on the clipboard, if it found one

import { tr } from "./i18n.js";
import { filePicker } from "./file-dialogs.js";

/** The plugin's message kind for how it stands (app/plugin/core/instance.rs SAYS_LICENCE). */
export const SAYS_LICENCE = 15;

const THANKS_MS = 5400;   // how long the thanks are on show before they fade
const FADE_MS = 900;      // the fade, in and out (style.css)

const REFUSED = {
  "not-a-licence": tr("That has no licence in it. Paste the email your licence came in, or the licence itself."),
  damaged: tr("Part of that licence is missing. Paste the whole of it, down to its last line."),
  unsupported: tr("That licence is newer than this plugin. Update the plugin and enter it again."),
  "not-genuine": tr("That licence could not be verified. Paste it exactly as it was sent to you."),
  "wrong-product": tr("That licence is for something else, not Sonic Pi Plugin."),
  revoked: tr("That licence has been revoked. Write to us if you think that is a mistake."),
};

// Sonic Pi's heart, as the support card has it: filled, in the accent, with a glow (style.css). For the thanks.
const HEART = '<svg viewBox="0 0 24 24" fill="currentColor" aria-hidden="true"><path d="M6.979 3.074a6 6 0 0 1 4.988 1.425l.037 .033l.034 -.03a6 6 0 0 1 4.733 -1.44l.246 .036a6 6 0 0 1 3.364 10.008l-.18 .185l-.048 .041l-7.45 7.379a1 1 0 0 1 -1.313 .082l-.094 -.082l-7.493 -7.422a6 6 0 0 1 3.176 -10.215z"/></svg>';

// The same, of a licence nobody has just entered: the one the plugin had kept, which stood once and no longer does
// (revoked since, or kept by an older plugin). The screen opens on these, so they say which licence they mean.
const KEPT = {
  "not-a-licence": tr("The licence on this computer could not be read. Paste your licence again."),
  damaged: tr("The licence on this computer is damaged. Paste your licence again."),
  unsupported: tr("The licence on this computer is newer than this plugin. Update the plugin."),
  "not-genuine": tr("The licence on this computer could not be verified. Paste your licence again, exactly as it was sent to you."),
  "wrong-product": tr("The licence on this computer is for something else, not Sonic Pi Plugin."),
  revoked: tr("The licence on this computer has been revoked. Paste a new one, or write to us if you think that is a mistake."),
};

/**
 * What a person is told about how the plugin stands: whose it is, or why a licence was not taken ("" with none).
 * kept: the licence is the one the plugin had kept, not one a person has just entered.
 */
export function licenceWords(standing, { kept = false } = {}) {
  if (standing.licensed) return tr("Licensed to %1", standing.name);
  if (standing.why === "none") return "";
  if (standing.why === "version") {
    return kept ? tr("The licence on this computer is for Sonic Pi %1 up to %2, which this plugin is not.", standing.from, standing.until)
      : tr("That licence is for Sonic Pi %1 up to %2, which this plugin is not.", standing.from, standing.until);
  }
  return (kept ? KEPT : REFUSED)[standing.why]
    ?? (kept ? tr("The licence on this computer was not taken. Paste it exactly as it was sent to you.") : tr("That licence was not taken. Paste it exactly as it was sent to you."));
}

/**
 * The licence screen, shown over the page while the plugin is unlicensed.
 * @param plugin      window.__sonicPiPlugin: post(message), listen(fn(kind, bytes))
 * @param document    where the screen goes (its body)
 * @param onStanding  told each time the plugin says how it stands
 * @param logo        markup for Sonic Pi's mark: what the screen opens with (the heart is for the thanks)
 * @param later       setTimeout, for the moment the thanks are on show
 */
export function createLicenceGate({ plugin, document, onStanding = () => {}, logo = "", later = (fn, ms) => setTimeout(fn, ms) }) {
  const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.classList.add(cls); if (text != null) e.textContent = text; return e; };
  let gate = null, card = null, box = null, say = null, copied = null, mark = null, entered = false;

  function show() {
    if (gate) return;
    gate = el("div", "licence-gate");
    gate.setAttribute("role", "dialog");
    gate.setAttribute("aria-modal", "true");
    gate.setAttribute("aria-label", tr("Enter your licence"));
    card = el("div", "licence-card");
    mark = el("div", "licence-mark");
    // the logo with ids of its own: the page may hold the same drawing elsewhere, out of sight, and a mask found by
    // id there (the first of the two) cuts nothing here
    mark.innerHTML = logo.replace(/\bid="([^"]+)"/g, 'id="$1-licence"').replace(/(url\(#|href="#)([^")]+)/g, "$1$2-licence");
    const lead = el("p", "licence-lead");
    // the word between the *s in the accent (style.css)
    tr("Paste your licence to *begin*.").split("*").forEach((s, i) => lead.append(i % 2 ? el("b", "", s) : s));
    box = el("textarea", "licence-box");
    box.setAttribute("aria-label", tr("Your licence"));
    box.setAttribute("placeholder", tr("Paste your licence here"));
    box.setAttribute("spellcheck", "false");
    box.setAttribute("rows", "5");
    say = el("p", "licence-say");
    say.setAttribute("role", "status");
    say.setAttribute("aria-live", "polite");
    const unlock = el("button", "licence-unlock", tr("Unlock"));
    unlock.setAttribute("type", "button");
    const enter = () => { const text = box.value; if (!text.trim()) return; entered = true; plugin.post({ t: "licenceEnter", text }); };
    // a paste is the whole of it: sent once the box has it (the event comes before the text is in)
    box.addEventListener("paste", () => later(enter, 0));
    box.addEventListener("input", () => { say.textContent = ""; });
    unlock.addEventListener("click", enter);
    // a licence saved as a file: dropped on the screen, or chosen
    const take = (file) => { if (file?.text) file.text().then((text) => { box.value = text; enter(); }).catch(() => {}); };
    gate.addEventListener("dragover", (e) => e.preventDefault());
    gate.addEventListener("drop", (e) => { e.preventDefault(); take(e.dataTransfer?.files?.[0]); });
    const picker = el("input", "licence-file");
    picker.setAttribute("type", "file");
    picker.setAttribute("accept", ".txt,.eml,text/plain,message/rfc822");
    picker.hidden = true;
    const choose = el("button", "licence-choose", tr("or choose a licence file"));
    choose.setAttribute("type", "button");
    // picked in the plugin's own Open dialog (file-dialogs.js)
    choose.addEventListener("click", filePicker(picker, take));
    // a licence the plugin found copied (the plugin reads the clipboard, where the system lets it without asking:
    // the page never does): offered by its owner's name, and taken by the plugin itself at a press
    copied = el("button", "licence-copied");
    copied.setAttribute("type", "button");
    copied.hidden = true;
    copied.addEventListener("click", () => { entered = true; plugin.post({ t: "licenceUseCopied" }); });
    card.append(mark, el("h1", "licence-title", tr("Welcome to the Sonic Pi Plugin")), lead, copied, box, say, unlock, choose, picker,
      el("p", "licence-buy", tr("No licence yet? Get one at sonic-pi.net/plugin")));
    gate.appendChild(card);
    document.body.appendChild(gate);
    box.focus();
  }

  function heard(standing) {
    onStanding(standing);
    if (!standing.licensed) {
      show();
      copied.hidden = !standing.copied;
      copied.textContent = standing.copied ? tr("Use the licence you copied, for %1", standing.copied) : "";
      // what was refused: the licence a person has just entered, or (nothing entered) the one the plugin had kept
      say.textContent = licenceWords(standing, { kept: !entered });
      entered = false;
      return;
    }
    if (!gate) return;
    const going = gate;
    gate = null;
    if (!entered) return going.remove();   // licensed from elsewhere (another instance): nothing to thank
    entered = false;
    mark.innerHTML = HEART;   // the logo asked; the heart thanks
    mark.classList.add("licence-heart");
    say.textContent = tr("Thank you, %1.", standing.name);
    going.classList.add("licensed");
    // the thanks fade in, stay a good while and fade out; Begin, which has the keyboard, ends them sooner
    let leaving = false;
    const leave = () => { if (leaving) return; leaving = true; going.classList.add("going"); later(() => going.remove(), FADE_MS); };
    const begin = el("button", "licence-begin", tr("Begin"));
    begin.setAttribute("type", "button");
    begin.addEventListener("click", leave);
    card.appendChild(begin);
    begin.focus();
    later(leave, THANKS_MS);
  }

  plugin.listen((kind, bytes) => {
    if (kind !== SAYS_LICENCE) return;
    try { heard(JSON.parse(new TextDecoder().decode(bytes))); } catch { /* not ours to read */ }
  });
  plugin.post({ t: "licence" });
}
