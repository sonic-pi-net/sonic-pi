// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// What the home page's opening has drawn by a script, drawn before the page is first seen: the cards' edges and the scope
// over them. Bundled and put in the page itself, straight after the cards (build-site.mjs {{first-paint}}), so it does not
// wait for app.js; info.js then finds them made.
import { CARD_CUT, cutEdge } from "./cut-edge.js";
import { mountHeroScope } from "./hero-scope.js";

try { if (localStorage.getItem("sp-reduce-motion") === "true") document.body.classList.add("reduce-motion"); } catch {}   // as main.js will set it
for (const host of document.querySelectorAll(".way-scope")) {
  for (const card of host.querySelectorAll(".way-card")) cutEdge(card, CARD_CUT);
  mountHeroScope(host);
}
