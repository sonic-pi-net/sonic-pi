// SPDX-License-Identifier: AGPL-3.0-or-later
// The buffer tabs, drawn from the workspace (workspace.js): as many pads as the set showing has buffers, the one
// showing filled, one with code in it brighter than an empty one. Before them a slot the sets' chip goes in
// (sets-view.js), after them JAM. With jam on the pads grow to drum pads, fire on the press rather than the lift, and
// a tap does what the mode picker above them says: run (switch and run, layering, as Run does), show (switch only),
// exec (switch, stop what the buffers are playing, and run: the drum pad's replace). JAM steps through its layouts:
// off, a row of pads, a grid of big ones in two rows (style.css). A set of another size has its pads made again.
import { tr, trc } from "./i18n.js";
import { icon } from "./icons.js";

export const JAM_LAYOUTS = ["off", "row", "grid"];
const JAM_MODES = [["run", trc("what tapping a pad does", "run"), tr("Tapping a pad will play its buffer on top of whatever is already playing")], ["show", trc("what tapping a pad does", "show"), tr("Tapping a pad will just switch to its buffer")], ["exec", trc("what tapping a pad does", "exec"), tr("Tapping a pad will stop the other buffers and play just this one")]];

/**
 * root: the element the tabs are drawn in; workspace; title(i, synced): a pad's title (its shortcut with it); onPick(i): a pad
 * tapped or its shortcut pressed; store: { get(key, fallback), set(key, value) } for the jam's layout and mode.
 * transport (a plugin's page): { has(i), toggle(i), playing }, the buffers armed for its host's transport, which the
 * host's Play runs. With it every tab has an arm light under its number, as a DAW's track has its arm button: lit when
 * armed, pulsing while the host plays. With jam on an armed pad carries a dot instead, and the arming is done with jam
 * off, or in the set's popover (sets-view.js).
 */
export function createBufferTabs({ root, workspace, title, onPick, store, transport = null }) {
  const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };
  const saved = store.get("sp-jam", "off");   // an older true was the row
  const jam = { layout: saved === true ? "row" : JAM_LAYOUTS.includes(saved) ? saved : "off", mode: store.get("sp-jam-mode", "run"), get on() { return this.layout !== "off"; } };

  // made once: the row, and in it the chip's slot, the modes, and JAM; the pads made again whenever the size changes
  const modes = el("div", "jam-modes");
  modes.setAttribute("role", "radiogroup");
  modes.setAttribute("aria-label", tr("What tapping a pad will do"));
  for (const [id, label, tip] of JAM_MODES) {
    const b = el("button", "jam-mode", label);
    b.type = "button"; b.dataset.mode = id; b.title = tip; b.setAttribute("role", "radio");
    b.addEventListener("click", () => { jam.mode = id; store.set("sp-jam-mode", id); paint(); });
    modes.append(b);
  }
  const row = el("div", "buffer-tabs-row"), slot = el("span", "set-slot"), list = el("div", "buffer-tabs-list"), metro = el("span", "metro-slot");
  list.setAttribute("role", "tablist");
  list.setAttribute("aria-label", tr("Buffers"));
  const toggle = el("button", "jam-toggle");
  toggle.type = "button";
  toggle.addEventListener("click", () => { jam.layout = JAM_LAYOUTS[(JAM_LAYOUTS.indexOf(jam.layout) + 1) % JAM_LAYOUTS.length]; store.set("sp-jam", jam.layout); paint(); });
  // the tablist holds tabs alone; the chip, the modes (shown with jam on) and JAM beside it. One row, so jam's layouts
  // put the modes right against the pads (style.css): over them, or on the line of the chip and JAM. After JAM, the
  // place of a narrow page's toggle for the metronome, drive and volume (main.js metroToggle)
  row.append(slot, modes, list, toggle, metro);
  root.replaceChildren(row);
  root.setAttribute("aria-label", tr("Buffers"));

  let made = 0;
  // a tip said again only when its words change: a title set while its tip is up would bring the browser's own beside it
  const titles = new Map();
  const say = (e, heading, text) => { const said = `${heading}\n${text}`; if (titles.get(e) === said) return; titles.set(e, said); e.dataset.tipTitle = heading; e.title = text; e.removeAttribute("aria-description"); };
  function makePads(n) {
    list.textContent = "";
    root.style.setProperty("--pads", String(n));
    root.style.setProperty("--pad-cols", String(Math.ceil(n / 2)));   // the grid: two rows
    for (let i = 0; i < n; i++) {
      if (i) { const sep = el("span", "buffer-tab-sep", "|"); sep.setAttribute("aria-hidden", "true"); list.append(sep); }
      const b = el("button", "buffer-tab", String(i));
      b.type = "button";
      b.dataset.idx = i;
      b.setAttribute("role", "tab");
      b.setAttribute("aria-label", tr("Buffer %1", i));
      // a pad: with jam on it fires as the finger lands (a drum pad's feel); otherwise on the lift, unless it was a drag
      let x0 = 0, y0 = 0, dragged = false, firedOnDown = false;
      const fire = () => onPick(i);
      b.addEventListener("pointerdown", (e) => { x0 = e.clientX; y0 = e.clientY; dragged = false; firedOnDown = jam.on; if (jam.on) { e.preventDefault(); fire(); } });
      b.addEventListener("pointermove", (e) => { if (Math.abs(e.clientX - x0) > 8 || Math.abs(e.clientY - y0) > 8) dragged = true; });
      b.addEventListener("pointerup", (e) => { if (firedOnDown) { firedOnDown = false; return; } if (dragged) return; e.preventDefault(); fire(); });
      b.addEventListener("click", (e) => { if (e.detail === 0) fire(); });   // the keyboard's Enter or Space
      list.append(b);
      if (transport) {
        const light = el("button", "buffer-arm");
        light.type = "button";
        light.dataset.idx = i;
        light.addEventListener("click", () => transport.toggle(i));
        list.append(light);
      }
    }
    titles.clear();
    made = n;
  }

  function paint() {
    if (workspace.size !== made) makePads(workspace.size);
    root.classList.toggle("jam-on", jam.on);
    root.classList.toggle("jam-grid", jam.layout === "grid");
    toggle.classList.toggle("on", jam.on);
    toggle.setAttribute("aria-pressed", String(jam.on));
    toggle.textContent = tr("JAM");
    if (jam.layout === "grid") toggle.insertAdjacentHTML("beforeend", ` ${icon("layout-grid", "jam-grid-glyph")}`);
    toggle.title = { off: tr("Jam mode: the buffer pads will play the moment you tap them"), row: tr("Jam mode is on, a row of pads: tap for big pads"), grid: tr("Jam mode is on, big pads: tap to turn jam off") }[jam.layout];
    toggle.setAttribute("aria-label", { off: tr("Jam mode off"), row: tr("Jam mode on, a row of pads"), grid: tr("Jam mode on, big pads") }[jam.layout]);
    for (const b of modes.children) { const on = b.dataset.mode === jam.mode; b.classList.toggle("on", on); b.setAttribute("aria-checked", String(on)); }
    const active = workspace.active;
    for (const b of list.querySelectorAll(".buffer-tab")) {
      const i = Number(b.dataset.idx), on = i === active;
      b.classList.toggle("active", on);
      b.setAttribute("aria-selected", String(on));
      b.classList.toggle("has-code", !!workspace.text(i).trim());
      b.classList.toggle("armed", !!transport?.has(i));
      say(b, workspace.givenName(i), title(i, !!transport?.has(i)));   // the heading is its name, if it was given one: its number is none for "Code buffer N"
    }
    root.classList.toggle("armable", !!transport);
    root.classList.toggle("host-playing", !!transport?.playing);
    for (const light of list.querySelectorAll(".buffer-arm")) {
      const i = Number(light.dataset.idx), on = transport.has(i);
      light.setAttribute("aria-pressed", String(on));
      light.setAttribute("aria-label", tr("Sync buffer %1 to the DAW", i));   // on or off is the button's pressed state
      say(light, workspace.givenName(i), on ? tr("Unsync from the DAW") : tr("Sync to the DAW"));
    }
  }
  workspace.subscribe(paint);
  paint();

  return {
    jam,
    /** where the sets' chip goes (sets-view.js) */
    slot,
    paint,
    /** the pads' titles again, as the keys change */
    retitle: paint,
  };
}
