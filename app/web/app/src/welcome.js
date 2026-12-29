// SPDX-License-Identifier: AGPL-3.0-or-later
// The first visit's welcome: a tooltip hanging from Run that says how to start and stop, the code moved down to make
// room for it. It goes once the code has been started and stopped.
import { tr } from "./i18n.js";
import { animateWhileShown } from "./ui/shown.js";
import { placeTip } from "./tooltip.js";

const GAP = 12;

export function showWelcome({ editor, runButton, stopButton, theme, hiddenBy, done }) {
  const el = document.createElement("section");
  el.id = "welcome";
  el.className = "sp-tip in";
  el.setAttribute("aria-labelledby", "welcome-title");
  el.innerHTML = `<div id="welcome-title" class="sp-tip-title"></div><div class="sp-tip-body"></div>`;
  const [title, words] = el.children;
  const icon = (btn) => btn.querySelector(".tb-glyph").style.cssText;
  el.hidden = true;   // until it is in its place
  document.body.append(el);
  runButton.style.setProperty("--echo", runButton.querySelector(".tb-glyph").style.getPropertyValue("--icon"));
  runButton.classList.add("hinting");
  const mount = document.getElementById("editor-mount");
  const buffer = editor.active, start = editor.getCode();
  let started = false;
  title.textContent = tr("Welcome to Sonic Pi!");
  // each button's sign in the words is drawn as the button has it
  words.replaceChildren(...tr("Press ▶ to start and ■ to stop.").split(/([▶■])/).map((part) => {
    const btn = { "▶": runButton, "■": stopButton }[part];
    if (!btn) return part;
    const g = document.createElement("span");
    g.className = "tb-glyph"; g.style.cssText = icon(btn); g.setAttribute("role", "img"); g.setAttribute("aria-label", part);
    return g;
  }));
  // the two buttons' own tooltips would open over this one: put by until it goes
  const tips = new Map();
  const quiet = () => {
    for (const btn of [runButton, stopButton]) {
      const tip = btn.getAttribute("title") ?? btn.dataset.tip;
      if (tip == null) continue;
      tips.set(btn, tip);
      btn.removeAttribute("title");
      delete btn.dataset.tip;
    }
  };
  const end = () => {
    loop.stop();
    el.remove();
    for (const [btn, tip] of tips) if (!btn.hasAttribute("title")) btn.title = tip;
    runButton.classList.remove("hinting");
    mount.style.paddingTop = "";
    done();
  };
  const place = () => {
    if (hiddenBy()) { el.hidden = true; loop.rest(); return; }
    // gone its own way: another buffer, or the code changed before it was ever run
    if (editor.active !== buffer || (!started && editor.getCode() !== start)) { end(); return; }
    el.hidden = false;
    el.classList.toggle("high-contrast", theme.settings().scheme === "high_contrast");
    placeTip(el, runButton.getBoundingClientRect());
    // the code already starts below the bars it runs up under (--editor-top-h)
    const under = parseFloat(getComputedStyle(mount).getPropertyValue("--editor-top-h")) || 0;
    const room = `${Math.max(0, Math.round(el.getBoundingClientRect().bottom - mount.getBoundingClientRect().top - under + GAP))}px`;
    quiet();
    if (mount.style.paddingTop !== room) mount.style.paddingTop = room;
  };
  const loop = animateWhileShown(runButton, place, { onStop: () => { el.hidden = true; } });
  return {
    wake: () => loop.wake(),
    done: end,
    ran() { started = true; runButton.classList.remove("hinting"); },
    stopped() { if (started) end(); },
  };
}
