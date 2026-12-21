// SPDX-License-Identifier: AGPL-3.0-or-later
// A page's list, folded on a phone: the list (.ic-side) lives in a strip (.ic-fold-bar) that stays at the top
// as the page scrolls, behind a chip that drops it open over the page; an item picked, or a tap elsewhere,
// folds it away. On a wide screen the strip is the list's column and the chip is not shown. The site pages,
// the tutorial and the app's docs pane fold alike, from here and shared.css.
import { tr } from "./i18n.js";
import { visiblePage } from "./visible.js";

const el = (tag, cls) => { const e = document.createElement(tag); if (cls) e.className = cls; return e; };

/** Folds the list in `pane` when the pane is too narrow for it (ui/submenu.css .list-folded): under the list's 320px
 *  and 60rem of page. A site page's list folds sooner, by the screen's width (index.html's first script). */
export function foldTo(pane) {
  const say = () => { pane.classList.toggle("list-folded", pane.clientWidth < 320 + 60 * parseFloat(getComputedStyle(document.documentElement).fontSize)); };
  say();
  new ResizeObserver(say).observe(pane);
}

/** Wraps `side` (given .ic-side) in the strip, in its place if it is in a document, and returns the strip. */
export function fold(side, label, { sheet = false } = {}) {
  const bar = el("div", "ic-fold-bar"), chip = el("button", "ic-fold");
  if (sheet) bar.dataset.sheet = "";
  side.classList.add("ic-side");
  if (side.parentNode) side.replaceWith(bar);
  bar.append(chip, side);
  chip.type = "button";
  chip.innerHTML = `<span>${label}</span><svg class="tb-icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="butt" stroke-linejoin="miter" stroke-miterlimit="2" aria-hidden="true"><path d="M6 9l6 6l6 -6"/></svg>`;
  chip.setAttribute("aria-expanded", "false");
  return wire(bar);
}

/** A strip already in the page (a site page's, as scripts/build-site.mjs writes it: .ic-fold-bar > .ic-fold, .ic-side), made to fold. */
export const adoptFold = (bar) => wire(bar);

function wire(bar) {
  const chip = bar.querySelector(":scope > .ic-fold"), side = bar.querySelector(":scope > .ic-side");
  const label = chip.querySelector("span").textContent;
  // A fold marked a sheet (data-sheet), on a narrow page: its list opens over the screen, solid, with a button to shut
  // it, where it would otherwise drop into what is left of its pane. In the top layer (a popover: the strip may be in
  // a container, which holds a fixed box to itself), fitted to what shows of the screen, so it ends at the on-screen
  // keyboard's top when that is up for the filter.
  const narrow = window.matchMedia("(max-width: 760px)"), vv = window.visualViewport;
  const fit = () => { const { top, height } = visiblePage(); side.style.setProperty("--sheet-top", `${top + 8}px`); side.style.setProperty("--sheet-h", `${height - 16}px`); };
  let closer = null;
  const sheet = (on) => {
    if (on && bar.dataset.sheet != null && narrow.matches && side.showPopover) {
      if (!closer) {
        closer = el("button", "ic-sheet-close");
        closer.type = "button";
        closer.setAttribute("aria-label", tr("Close"));
        closer.innerHTML = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.5" stroke-linecap="butt" stroke-linejoin="miter" stroke-miterlimit="2" aria-hidden="true"><path d="M6 9l6 6l6 -6"/></svg>';
        closer.addEventListener("click", (e) => { e.stopPropagation(); set(false); });
      }
      side.prepend(closer);
      side.classList.add("ic-sheet");
      side.popover = "manual";
      side.showPopover();
      fit();
      vv?.addEventListener("resize", fit); vv?.addEventListener("scroll", fit);
    } else if (side.classList.contains("ic-sheet")) {
      vv?.removeEventListener("resize", fit); vv?.removeEventListener("scroll", fit);
      if (side.matches(":popover-open")) side.hidePopover();
      side.removeAttribute("popover");
      side.classList.remove("ic-sheet");
      closer.remove();
    }
  };
  const esc = (e) => { if (e.key === "Escape" && overlay()) { e.stopPropagation(); set(false); } };   // Escape shuts the dropped list and goes no further (window's capture: before the page's own Escape)
  // The list wipes down as it opens and back up as it shuts, drawn whole all the while (a clip, so nothing is laid
  // out again), and shut half-way down goes back from there. Not a sheet, nor with animations reduced.
  const still = () => document.body.classList.contains("reduce-motion") || matchMedia("(prefers-reduced-motion: reduce)").matches;
  let wiping = null;
  const wipe = (on) => {
    side.classList.toggle("shutting", !on);
    if (wiping) return wiping.updatePlaybackRate(-wiping.playbackRate);   // not reverse(), which from the very start jumps to the far end
    // past its foot when down: the list's shadow
    wiping = side.animate([{ clipPath: "inset(0 0 100% 0)" }, { clipPath: "inset(0 0 -40px 0)" }], { duration: 220, easing: "cubic-bezier(0.22, 1, 0.36, 1)", direction: on ? "normal" : "reverse" });
    wiping.onfinish = () => { side.classList.remove("shutting"); wiping.cancel(); wiping = null; };
  };
  const set = (on) => { if (on !== side.classList.contains("open") && overlay() && bar.offsetParent && !(bar.dataset.sheet != null && narrow.matches) && !still()) wipe(on); window.removeEventListener("keydown", esc, true); if (on) window.addEventListener("keydown", esc, true); sheet(on); side.classList.toggle("open", on); bar.classList.toggle("open", on); chip.classList.toggle("open", on); chip.setAttribute("aria-expanded", String(on)); bar.dispatchEvent(new CustomEvent("fold", { detail: { open: on } })); };
  bar.foldLabel = label;
  bar.toggleFold = () => { set(!side.classList.contains("open")); watch(); };
  bar.closeFold = () => set(false);
  bar.folded = () => overlay();   // whether the list is folded now (ui/submenu.css decides; no width is tested here)
  chip.addEventListener("click", () => set(!side.classList.contains("open")));
  const overlay = () => /^(absolute|fixed)$/.test(getComputedStyle(side).position);   // folded (a phone, or a dropdown): the list drops over the page (fixed under the app's strip: site.css)
  side.addEventListener("click", (e) => { if (e.target.closest(".docs-item, a") && overlay()) set(false); });
  // open, a tap anywhere else folds it (the root the strip is in: the document, or a shadow)
  bar.addEventListener("pointerdown", () => { bar.dataset.inside = "1"; });
  const root = () => bar.getRootNode();
  let listening = null;
  // not a tap on a page bar's middle (ui/pagebar.js): that shuts the list itself, and shut here first it would open it again
  const away = (e) => { if (side.classList.contains("open") && !bar.contains(e.target) && !e.composedPath().some((n) => n.classList?.contains("pb-now"))) set(false); };
  const watch = () => { const r = root(); if (r !== listening) { listening?.removeEventListener?.("pointerdown", away); listening = r; r.addEventListener("pointerdown", away); } };
  chip.addEventListener("click", watch);
  return bar;
}
