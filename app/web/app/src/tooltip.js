// SPDX-License-Identifier: AGPL-3.0-or-later
// Tooltips as native Sonic Pi draws them (widgets/sonicpitooltip.cpp): one
// anchored, caret-pointing bubble for the whole page in place of the
// browser's. A neutral bubble in the window-divider colour, the body a little
// muted, an optional bold title above it, and the control's shortcut as a
// chip — the one spot of theme colour. Placed wholly below or above the
// control with the caret at its centre, a short fade in, and, as native's
// manager does for WCAG 1.4.13, shown on keyboard focus after a moment too;
// gone on a click, a key or a scroll (and, one keyboard focus brought, when
// that focus moves on). A control clicked, the pointer still resting on it,
// has its tip back after the wait, as native's does.
//
// A control says what its tip is the way it always has: title="…". The first
// time it is pointed at, the title moves to data-tip so the browser's own
// bubble never shows; what it said to a screen reader moves to aria-label
// (a control with no words of its own) or aria-description, and an
// aria-label already there is untouched. A trailing "(⌘R)" is the
// shortcut chip; data-tip-title adds a heading. Without one, the control's
// own name is the heading (a button's words, a preference row's label), as
// native's manager gives every tip the same shape (resolveTip); a heading
// that only repeats the body is dropped.
import { tr } from "./i18n.js";
import { settings } from "./theme.js";

// CARET: the caret's width and height, to one side of its point; CUT: the box's cut corners (style.css .sp-tip --caret, --tip-cut)
const HOVER_DELAY = 1500, FOCUS_DELAY = 650, WARM_WINDOW = 300, GAP = 4, MARGIN = 6, CARET = 10, CUT = 10;
const CHORD = /^(?:[⌃⌥⇧⌘↩⌫⌦⎋⇥↑↓←→⇞⇟↖↘]+\S*|(?:Ctrl|Alt|Shift|Meta|Cmd|Win)(?:\+\S+)+|F\d{1,2}|Esc|Enter|Space|Tab)$/;

// The text a control shows, used as its tooltip's heading. It skips parts that are hidden, only for a screen reader,
// a value or an input. Parts laid out as separate blocks get a space between them: without it, the page bar's
// "Sonic Pi Plugin" above "Introduction" came out as "Sonic Pi PluginIntroduction".
function shownWords(node) {
  let words = "";
  for (const c of node.childNodes) {
    if (c.nodeType === Node.TEXT_NODE) words += c.textContent;
    else if (c.nodeType === Node.ELEMENT_NODE && !c.matches(".sr-only, [aria-hidden=true], .pref-val, input")) {
      const display = getComputedStyle(c).display;
      if (display === "none") continue;
      words += display === "inline" || display === "contents" ? shownWords(c) : ` ${shownWords(c)} `;
    }
  }
  return words;
}

// A tip (the page's one, or another drawn as one: main.js showHelpHint) at its anchor's box r: wholly below it when it
// fits, else above; centred on it, kept on screen; the caret at the anchor's centre, within the bubble's straight
// edge. An anchor much wider than the tip (a preferences row across the panel, its label at one end and its slider at
// the other) has it where the pointer is along it instead: its middle can be far from what was pointed at. By the
// keyboard, there is no pointer: its middle.
export function placeTip(tip, r, px = null) {
  const vw = document.documentElement.clientWidth, vh = document.documentElement.clientHeight;
  const w = tip.offsetWidth, h = tip.offsetHeight;
  const wide = r.width > w * 1.5 && px != null && px >= r.left && px <= r.right;
  const cx = wide ? px : r.left + r.width / 2;
  let left = Math.round(Math.max(MARGIN, Math.min(cx - w / 2, vw - w - MARGIN)));
  const below = r.bottom + GAP + CARET + h <= vh - MARGIN || r.top - GAP - CARET - h < MARGIN;
  const top = Math.round(below ? r.bottom + GAP + CARET : r.top - GAP - CARET - h);
  // the point, clear of the cut corners: the caret runs right of it on top (below), left of it underneath (above)
  const caret = Math.round(Math.max(CUT + CARET, Math.min(cx - left, w - CUT - CARET)));
  tip.style.left = `${left}px`;
  tip.style.top = `${top}px`;
  tip.style.setProperty("--caret-x", `${caret}px`);
  tip.classList.toggle("above", !below);
}

export function installTooltips(root = document.body) {
  const tip = document.createElement("div");
  tip.className = "sp-tip";
  tip.setAttribute("role", "tooltip");
  tip.hidden = true;
  const title = el("div", "sp-tip-title"), body = el("div", "sp-tip-body"), chip = el("span", "sp-tip-chip");
  // a tip may carry a link on (data-tip-link: where, data-tip-link-text: its words, "Docs" by default): the tip then
  // waits for the pointer to come onto it, and a click on the link goes there (the instrument page's dials: an opt's
  // tip, and its detail below)
  const link = el("a", "sp-tip-link");
  link.hidden = true;
  tip.append(title, body, chip, link);
  root.appendChild(tip);

  let pointerX = null;   // where the pointer is along a wide control, which the tip points at rather than its middle (place)
  let heldAt = null;   // where the control the tip is for (up, or on its way) was when it was armed or shown: a scroll moved it, or not
  let byFocus = false;   // the tip (up, or on its way) is the keyboard's, focus leaving puts it away; the pointer's stays (focus may move as a click is acted on: Edit, into the card's code)
  let anchor = null, pending = null, timer = 0, hiddenAt = -Infinity, down = false;   // down: a control is being worked (a dial turned), and no tip is to open over it   // pending: the control a tip is on its way to   // when the last tip went: a page can boot in under the warm window

  // the tip a control carries: its title, moved out of the browser's reach the first time it is asked for
  const spot = (el) => { const r = el.getBoundingClientRect(); return [r.left, r.top]; };

  function tipOf(node) {
    const t = node.closest?.("[title], [data-tip]");
    // none in CodeMirror's own popups (a hover's docs, the completion list's docs pane), but for the completion list's
    // own controls: its rows' badges and its List | Docs switch
    if (!t || t.closest(".cm-tooltip:not(.cm-tooltip-autocomplete), .roll-tip, .sp-tip")) return null;
    if (t.hasAttribute("title")) {
      const title = t.getAttribute("title");
      t.dataset.tip = title;
      t.removeAttribute("title");
      // the title was a name, or a description, to a screen reader: it keeps being one (an icon's button has no other)
      // (as native's mirrorToolTipsToAccessibleDescriptions: a tip that says more than the name is its description)
      const name = t.getAttribute("aria-label") ?? (t.hasAttribute("aria-labelledby") ? null : t.textContent.trim());
      if (!name && !t.hasAttribute("aria-labelledby")) t.setAttribute("aria-label", title);
      else if (!t.hasAttribute("aria-description") && title !== name) t.setAttribute("aria-description", title);
    }
    const text = t.dataset.tip?.trim();
    if (!text) return null;
    let bodyText = text, shortcut = "";
    const m = /^(.*?)\s*\(([^()]+)\)$/.exec(text);
    // its key, or a pair of them (a size's smaller and larger: "⌃- / ⌃="), in the chip
    if (m && m[2].split(" / ").every((k) => CHORD.test(k.trim()))) { bodyText = m[1]; shortcut = m[2].trim(); }
    return { target: t, title: heading(t, bodyText), body: bodyText, shortcut, link: t.dataset.tipLink ?? "", linkText: t.dataset.tipLinkText ?? tr("Docs") };
  }

  // the heading: data-tip-title, else the control's own name as it shows — a button's visible words, a row's label
  // (the first span of a .pref-row) — and none when that only repeats the body (native's resolveTip, cleanTitle)
  function heading(t, bodyText) {
    let name = t.dataset.tipTitle;
    if (name == null) {
      const named = t.matches("button, [role=switch], [role=tab], [role=radio]") ? t : t.matches(".pref-row") ? t.firstElementChild : null;
      if (named) name = shownWords(named).replace(/\s+/g, " ").trim().replace(/:$/, "");
    }
    if (!name || !/[\p{L}\p{N}]/u.test(name) || name.localeCompare(bodyText, undefined, { sensitivity: "accent" }) === 0) return "";
    return name;
  }

  function show(target, parts) {
    anchor = target;
    heldAt = spot(target);
    title.textContent = parts.title;
    title.hidden = !parts.title;
    body.textContent = parts.body;
    chip.textContent = parts.shortcut;
    chip.hidden = !parts.shortcut;
    link.hidden = !parts.link;
    link.textContent = parts.link ? `${parts.linkText} ↓` : "";
    link.href = parts.link || "#";
    tip.classList.toggle("interactive", !!parts.link);
    tip.classList.toggle("high-contrast", settings().scheme === "high_contrast");
    tip.hidden = false;
    // in the top layer, over whatever else is there (a card that fills the window is: ui/card.js fillScreen), and
    // shown after it, so above it
    if (tip.showPopover) { tip.popover = "manual"; if (!tip.matches(":popover-open")) tip.showPopover(); }
    placeTip(tip, target.getBoundingClientRect(), pointerX);
    tip.classList.remove("in");
    void tip.offsetWidth;
    tip.classList.add("in");
  }

  let leaving = 0;   // an interactive tip's grace while the pointer crosses the gap from its control to it
  function hide() {
    clearTimeout(timer);
    clearTimeout(leaving);
    leaving = 0;
    timer = 0;
    pending = null;
    byFocus = false;
    if (!tip.hidden) hiddenAt = performance.now();
    if (tip.showPopover && tip.matches(":popover-open")) tip.hidePopover();
    tip.hidden = true;
    tip.classList.remove("in");
    anchor = null;
  }

  function arm(node, delay, focus = false) {
    if (down) return;                 // mid-drag: a dial focuses itself as it is turned, and its tip would cover the panel
    if (tip.contains(node)) return;   // over the tip itself (an interactive one): it stays as it is
    const parts = tipOf(node);
    if (!parts) {
      if (anchor && !anchor.contains(node)) {
        if (tip.classList.contains("interactive")) { if (!leaving) leaving = setTimeout(hide, 250); }   // on its way to the tip: a moment to get there
        else hide();
      }
      return;
    }
    clearTimeout(leaving); leaving = 0;
    if (parts.target === anchor || parts.target === pending) return;   // up already, or on its way: the pointer crossing the control's own parts (its icon's lines) neither restarts the wait nor blinks the tip
    clearTimeout(timer);
    // a tip that has just gone (the pointer moved to the next control) comes back at once, as native's does
    const warm = performance.now() - hiddenAt < WARM_WINDOW;
    // a tip with a link up: another control crossed on the way to it waits as long as the gap's grace, and reaching
    // the tip cancels it — so the pointer can get to the link past the controls between
    const crossing = !!anchor && !tip.hidden && tip.classList.contains("interactive");
    pending = parts.target;
    heldAt = spot(parts.target);
    byFocus = focus;
    timer = setTimeout(() => {
      pending = null;
      // gone by now, or its menu open (a click opened it after the release armed this): the menu is what is read
      if (!parts.target.isConnected || parts.target.getAttribute("aria-expanded") === "true") return;
      show(parts.target, parts);
    }, crossing ? Math.max(250, warm ? 0 : delay) : warm ? 0 : delay);
  }

  // A root watched: the document's body, and each shadow root (the editor's and the panes': shadow.js, main.js). An event
  // leaving a shadow root is retargeted to its host, so a listener on the body never sees the control inside, nor
  // where the pointer went within it: each root's own listeners see those, and each watcher takes only the events of
  // its own tree (where the target is where the event began), or the body's would put away a tip the root's just armed
  const own = (e) => e.composedPath()[0] === e.target;
  function watch(r) {
    // Nothing is armed while a button is down: turning a dial drags the pointer over its parts and focuses it, and a
    // tip that opened mid-turn would cover the very controls being turned (and the code under them)
    r.addEventListener("pointerover", (e) => { if (own(e) && e.pointerType !== "touch" && !e.buttons) { pointerX = e.clientX; arm(e.target, HOVER_DELAY); } });
    r.addEventListener("pointermove", (e) => { if (own(e) && e.pointerType !== "touch" && !anchor) pointerX = e.clientX; }, { passive: true });   // until the tip shows: it doesn't chase the pointer after
    r.addEventListener("pointerout", (e) => {
      if (!own(e)) return;
      const to = e.relatedTarget;
      const t = e.target.closest?.("[data-tip], [title]");
      if (to && tip.contains(to)) return;   // onto the tip itself (one with a link on)
      if (t && !(to && t.contains(to))) {
        if (anchor === t && tip.classList.contains("interactive")) { clearTimeout(leaving); leaving = setTimeout(hide, 250); }   // time to reach it (arm below keeps to it, too)
        else if (anchor === t) hide();
        else if (timer) { clearTimeout(timer); timer = 0; pending = null; }   // otherwise arm() skips this control when the pointer comes back
      }
    });
    r.addEventListener("focusin", (e) => { if (own(e) && e.target.matches?.(":focus-visible")) { pointerX = null; arm(e.target, FOCUS_DELAY, true); } });
    r.addEventListener("focusout", (e) => { if (own(e) && byFocus && !(e.relatedTarget && tip.contains(e.relatedTarget))) hide(); });   // focus into the tip (its link, pressed) is not away
    for (const type of ["pointerdown", "keydown", "wheel"]) r.addEventListener(type, (e) => { if (!tip.contains(e.target)) { hide(); hiddenAt = 0; } }, { capture: true, passive: true });   // hiddenAt: a tip put away to get on with something waits the full delay to come back, rather than the warm window's none
    r.addEventListener("pointerdown", (e) => { if (!tip.contains(e.target)) down = true; }, { capture: true, passive: true });   // down: a control is being worked, and no tip opens over it
  }
  watch(root);
  // the drag is over wherever it ends, pointer capture or not. A press let go on a control with a tip has it back if the
  // pointer is still resting there after the wait, as native re-arms on release: no pointerover comes until it moves
  window.addEventListener("pointercancel", () => { down = false; }, { capture: true, passive: true });
  window.addEventListener("pointerup", (e) => {
    down = false;
    const at = e.composedPath()[0];
    if (e.pointerType === "touch" || !(at instanceof Element) || tip.contains(at)) return;
    pointerX = e.clientX;
    arm(at, HOVER_DELAY);
  }, { capture: true, passive: true });
  // an interactive tip: kept while the pointer is on it, gone when it leaves (unless back to its control)
  tip.addEventListener("pointerenter", () => { clearTimeout(leaving); leaving = 0; clearTimeout(timer); timer = 0; pending = null; });
  tip.addEventListener("pointerleave", (e) => { if (!(e.relatedTarget && anchor?.contains(e.relatedTarget))) hide(); });
  link.addEventListener("mousedown", (e) => e.preventDefault());   // pressed, it takes no focus: a focus leaving would put the tip away before the click
  link.addEventListener("click", (e) => {
    const to = link.getAttribute("href");
    const target = to?.startsWith("#") ? document.getElementById(decodeURIComponent(to.slice(1))) : null;
    if (!target) return;
    e.preventDefault();
    hide();
    const still = matchMedia("(prefers-reduced-motion: reduce)").matches || document.body.classList.contains("reduce-motion");
    target.scrollIntoView({ behavior: still ? "auto" : "smooth", block: "start" });
    if (!target.hasAttribute("tabindex")) target.tabIndex = -1;
    target.classList.toggle("by-key", e.detail === 0);   // as docs.js: a row keeps its light only for the keyboard
    target.focus({ preventScroll: true });
    target.classList.remove("tip-landed"); void target.offsetWidth; target.classList.add("tip-landed"); if (target.classList.contains("opt-card")) target.classList.add("open");   // where it went, lit a moment
  });
  // A scroll puts the tip away only when it moves what the tip is for: the page, or a box the control is in. Every
  // other box scrolling is nothing to it — the log and the cues scroll themselves to each new line while a program
  // plays, and a tip that went (or never came) with each of those was a tip never seen while anything ran.
  // A scroll that comes back to where it was in one go moved nothing: CodeMirror, focusing on Safari 26 and later,
  // scrolls the page and puts it back by hand (@codemirror/view 6.38.5) as a press on a card's Edit is acted on
  const holds = (box, node) => { for (let n = node; n; n = n.parentNode ?? n.host) if (n === box) return true; return false; };
  window.addEventListener("scroll", (e) => {
    const t = anchor ?? pending;
    if (!t) return;
    const box = e.target === document ? document.documentElement : e.target;
    if (!holds(box, t)) return;
    const [x, y] = spot(t);
    if (!heldAt || Math.abs(x - heldAt[0]) > 1 || Math.abs(y - heldAt[1]) > 1) hide();
  }, { capture: true, passive: true });
  window.addEventListener("resize", hide);
  window.addEventListener("blur", hide);

  return { hide, watch };
}

function el(tag, cls) { const e = document.createElement(tag); e.className = cls; return e; }
