// SPDX-License-Identifier: AGPL-3.0-or-later
// The sets, drawn from the workspace (workspace.js): a chip in the buffer tabs' slot, SET as JAM is, and the popover it
// opens. The popover has views, as a menu that goes deeper does: the list, and a set's details. The list: the set
// showing, as a card of its own, and its buffers, a row each; the others to switch to, a row each, most recently used
// first, each with its details a tap away; New set at the foot. The names on show, the set's, its description and its
// buffers', are typed over where they are and kept as they are typed. The details, a view in the list's place with the
// way back at its head: a new set's name and description, or another set's, with Delete. The list draws again whenever
// the workspace says something changed, but not for what is typed in it.
import { tr } from "./i18n.js";
import { icon } from "./icons.js";
import { askTwice } from "./ui/ask-twice.js";
import { NAME_MAX, DESCRIPTION_MAX } from "./workspace.js";

const ago = (t) => {
  const s = Math.round((Date.now() - t) / 1000);
  return s < 60 ? tr("just now") : s < 3600 ? tr("%1 min ago", Math.round(s / 60)) : s < 86400 ? tr("%1 h ago", Math.round(s / 3600)) : new Date(t).toLocaleDateString();
};

/**
 * slot: where the chip goes (buffer-tabs.js); menu: the popover's element (#sets-menu); workspace; toast(text).
 * transport (a plugin's page): { has(i), toggle(i), setAll(on) }, the buffers
 * synced to its host, as buffer-tabs.js has it: with it each buffer has a SYNC button, and they have one for them all.
 */
export function createSetsView({ slot, menu, workspace, toast, transport = null }) {
  const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };
  const iconEl = (tag, cls, name) => { const e = el(tag, cls); e.innerHTML = icon(name); return e; };
  // which view: the list, or a set's details (detailsOf: its id, or null for a new one)
  let view = "list", detailsOf = null;
  let typing = false;   // a name on show is being kept as it is typed: the list, which has it, is not drawn again

  const chip = el("button", "set-chip");
  chip.type = "button";
  chip.setAttribute("aria-haspopup", "dialog");
  chip.setAttribute("aria-expanded", "false");
  chip.setAttribute("aria-controls", menu.id);
  chip.addEventListener("click", () => (menu.hidden ? open() : close()));
  slot.replaceChildren(chip);

  function paintChip() {
    const { name, description } = workspace.set();
    chip.textContent = tr("Set");   // a word, as JAM beside it is (style.css): the set's name is in its tip and at the popover's head
    chip.title = description ? tr("%1: %2. Switch sets", name, description) : tr("%1. Switch sets", name);
    chip.setAttribute("aria-label", tr("Set: %1. Switch sets", name));
  }

  function render() {
    if (view === "details") return renderDetails();
    menu.textContent = "";
    menu.setAttribute("aria-label", tr("Switch sets"));
    const all = workspace.sets(), here = all.find((s) => s.current), others = all.filter((s) => !s.current);

    // the set showing: a card, what it's called and what it's for
    menu.append(el("div", "sv-kicker", tr("Showing")));
    const card = el("div", "sv-current");
    const words = el("div", "sv-words");
    const about = typedOver("textarea", "sv-typed-about", {
      label: tr("Description"), tip: tr("Click to describe this set"), max: DESCRIPTION_MAX, placeholder: tr("Describe this set..."),
      get: () => workspace.set().description, set: (description) => { workspace.editSet(here.id, { description }); fitLines(about); },
    });
    about.rows = 1;
    words.append(typedOver("input", "sv-typed-name", {
      label: tr("Name"), tip: tr("Click to rename this set"), max: NAME_MAX,
      get: () => workspace.set().name, set: (name) => workspace.editSet(here.id, { name }),
    }), about);
    card.append(iconEl("span", "sv-mark", "stack-2"), words);
    menu.append(card);
    fitLines(about);
    renderBuffers();

    // the others: a tap switches to one; its ⋯ opens its details
    if (others.length) {
      menu.append(el("div", "sv-kicker", tr("Switch to")));
      const list = el("ul", "sv-list");
      for (const s of others) {
        const li = el("li", "sv-row");
        const pick = el("button", "sv-pick");
        pick.type = "button";
        const w = el("span", "sv-words"), top = el("span", "sv-top");
        top.append(el("span", "sv-name", s.name), el("span", "sv-when", ago(s.used)));
        w.append(top);
        // under its name, what it's for; with no description, how it starts
        if (s.description) w.append(el("span", "sv-about", s.description));
        else if (s.first) w.append(el("code", "sv-first", s.first));
        else w.append(el("span", "sv-about sv-empty", tr("empty")));
        pick.append(iconEl("span", "sv-mark", "stack-2"), w);
        pick.addEventListener("click", () => { workspace.switchSet(s.id); toast(tr("showing \"%1\"", s.name)); close(); });
        const more = iconEl("button", "sv-more", "dots");
        more.type = "button";
        more.title = more.ariaLabel = tr("\"%1\": name, description, delete", s.name);
        more.addEventListener("click", () => details(s.id));
        li.append(pick, more);
        list.append(li);
      }
      menu.append(list);
    }

    const add = el("button", "sv-new");
    add.type = "button";
    add.append(iconEl("span", "sv-plus", "plus"), el("span", null, tr("New set")));
    add.addEventListener("click", () => details(null));
    menu.append(add);
  }

  // a name or a description on show, typed over where it is: kept at each letter, and Enter or leaving it is done with it
  function typedOver(tag, cls, { label, tip, max, placeholder = "", get, set }) {
    const e = el(tag, `sv-typed ${cls}`);
    e.value = get(); e.maxLength = max; e.placeholder = placeholder; e.autocomplete = "off"; e.spellcheck = false;
    e.title = tip;
    e.setAttribute("aria-label", label);
    e.addEventListener("input", () => { typing = true; try { set(e.value); } finally { typing = false; } });
    e.addEventListener("keydown", (k) => { if (k.key === "Enter" && !k.isComposing) { k.preventDefault(); e.blur(); } });
    e.addEventListener("blur", () => { if (e.isConnected) e.value = get(); });   // as it was kept: a set's name is its alone, and an empty one stays as it was
    return e;
  }
  const fitLines = (e) => { e.style.height = "0"; e.style.height = `${e.scrollHeight}px`; };

  // The set's buffers: each its number, which shows it, and its name; one with no name has its first line of code there
  function renderBuffers() {
    const head = el("div", "sv-kicker sv-buffers-head"), rows = el("div", "sv-buffers");
    head.append(el("span", null, tr("Buffers")));
    if (transport) {
      const all = el("button", "sv-sync sv-sync-all", tr("Sync all"));
      all.type = "button";
      all.addEventListener("click", () => transport.setAll(all.getAttribute("aria-pressed") !== "true"));
      head.append(all);
    }
    for (let i = 0; i < workspace.size; i++) {
      const row = el("div", "sv-buffer"), number = el("button", "sv-number", String(i));
      number.type = "button";
      number.title = tr("Show this buffer");
      number.dataset.tipTitle = "";
      number.setAttribute("aria-label", tr("Buffer %1", i));
      number.classList.toggle("active", i === workspace.active);
      number.addEventListener("click", () => { workspace.showBuffer(i); menu.querySelectorAll(".sv-number")[i]?.focus(); });
      const first = workspace.text(i).split("\n").map((l) => l.trim()).find((l) => l && !l.startsWith("#"));
      row.append(number, typedOver("input", "sv-buffer-name", {
        label: tr("Name of buffer %1", i), tip: tr("Click to rename"), max: NAME_MAX, placeholder: first ?? tr("Buffer %1", i),
        get: () => workspace.givenName(i), set: (name) => workspace.setBufferName(i, name),
      }));
      if (transport) {
        const sync = el("button", "sv-sync", tr("Sync"));
        sync.type = "button";
        sync.addEventListener("click", () => transport.toggle(i));
        row.append(sync);
      }
      rows.append(row);
    }
    menu.append(head, rows);
    paintSync();
  }
  // which are synced: the buttons as they are, so one being pressed is not drawn again under the pointer
  function paintSync() {
    if (!transport) return;
    const buttons = [...menu.querySelectorAll(".sv-buffer .sv-sync")], all = menu.querySelector(".sv-sync-all");
    if (!all) return;
    const some = buttons.filter((b, i) => {
      const on = transport.has(i);
      b.setAttribute("aria-pressed", String(on));
      b.setAttribute("aria-label", tr("Sync buffer %1 to the DAW", i));
      b.dataset.tipTitle = workspace.givenName(i);
      b.title = on ? tr("Unsync from the DAW") : tr("Sync to the DAW");
      return on;
    }).length;
    const every = some === buttons.length;
    all.setAttribute("aria-pressed", every ? "true" : some ? "mixed" : "false");
    all.dataset.tipTitle = "";
    all.title = every ? tr("Unsync every buffer from the DAW") : tr("Sync every buffer to the DAW");
  }

  // A set's details, in the list's place: a new set's (detailsOf null) or a set's own. Its name and description; for a
  // set not showing, Delete, which asks once more in its own place before it goes. Enter (in the name) or the button
  // keeps them; the way back, Cancel or Escape leaves things as they were.
  function renderDetails() {
    const s = detailsOf == null ? null : workspace.sets().find((x) => x.id === detailsOf);
    if (detailsOf != null && !s) { view = "list"; return render(); }   // gone meanwhile
    menu.textContent = "";
    menu.setAttribute("aria-label", s ? tr("Edit \"%1\"", s.name) : tr("New set"));
    const head = el("div", "sv-head");
    const back = iconEl("button", "sv-back", "chevron-left");
    back.type = "button";
    back.title = back.ariaLabel = tr("Back to your sets");
    back.addEventListener("click", toList);
    head.append(back, el("h2", "sv-title", s ? tr("Edit set") : tr("New set")));
    menu.append(head);

    const f = el("form", "sv-form");
    const field = (id, label, input, note) => {
      input.id = `sv-${id}`;
      const l = el("label", "sv-label", label);
      l.htmlFor = input.id;
      if (note) l.append(el("span", "sv-note", note));
      f.append(l, input);
    };
    const name = el("input", "sv-input");
    name.value = s ? s.name : ""; name.placeholder = tr("New Set"); name.maxLength = NAME_MAX; name.autocomplete = "off";
    const about = el("textarea", "sv-input sv-textarea");
    about.value = s ? s.description : ""; about.placeholder = tr("Describe this set..."); about.maxLength = DESCRIPTION_MAX; about.rows = 3;
    field("name", tr("Name"), name);
    field("description", tr("Description"), about, tr("optional"));

    const foot = el("div", "sv-foot");
    if (s && !s.current) {
      // delete: asked twice, in its own place, the second time in the danger colour
      const del = el("button", "sv-delete", tr("Delete"));
      del.type = "button";
      askTwice(del, { label: tr("Delete"), armedLabel: tr("Delete for good"), act: () => {
        workspace.removeSet(s.id);
        toast(tr("deleted \"%1\"", s.name));
        toList();
      } });
      foot.append(del);
    }
    const cancel = el("button", "sv-cancel", tr("Cancel")), save = el("button", "sv-save", s ? tr("Save") : tr("Create"));
    cancel.type = "button"; save.type = "submit";
    cancel.addEventListener("click", toList);
    foot.append(cancel, save);
    f.append(foot);
    f.addEventListener("submit", (e) => {
      e.preventDefault();
      if (s) workspace.editSet(s.id, { name: name.value, description: about.value });
      else { const r = workspace.newSet({ name: name.value, description: about.value }); toast(tr("new set \"%1\"", r.name)); }
      toList();
    });
    menu.append(f);
    name.focus();
    if (s) name.setSelectionRange(name.value.length, name.value.length);   // the caret after its name, nothing selected
  }

  function details(id) { view = "details"; detailsOf = id; render(); }
  const focusList = () => menu.querySelector(".sv-number.active")?.focus({ preventScroll: true });
  function toList() { view = "list"; detailsOf = null; render(); focusList(); }

  function open() {
    view = "list"; detailsOf = null;
    render();
    // under the chip where there is the room, over it where there is not (the tabs sit at the editor's foot)
    const r = chip.getBoundingClientRect(), up = r.top > window.innerHeight - r.bottom;
    menu.classList.toggle("up", up);
    menu.style.setProperty("--picker-top", `${Math.round(r.bottom) + 6}px`);
    menu.style.setProperty("--picker-bottom", `${Math.round(window.innerHeight - r.top) + 6}px`);
    menu.style.setProperty("--menu-left", `${Math.round(Math.max(12, Math.min(r.left, window.innerWidth - 352)))}px`);
    menu.hidden = false;
    menu.querySelectorAll(".sv-typed-about").forEach(fitLines);   // its height can be read now it is shown
    chip.setAttribute("aria-expanded", "true");
    focusList();
  }
  function close(refocus = true) {
    if (menu.hidden) return;
    menu.hidden = true;
    view = "list"; detailsOf = null;
    chip.setAttribute("aria-expanded", "false");
    if (refocus) chip.focus();
  }
  document.addEventListener("pointerdown", (e) => { if (!menu.hidden && !menu.contains(e.target) && !chip.contains(e.target)) close(false); }, true);
  // Escape: from a set's details back to the list; from the list, shut
  document.addEventListener("keydown", (e) => {
    if (e.key !== "Escape" || menu.hidden) return;
    e.stopPropagation(); e.preventDefault();
    if (view === "details") toList(); else close();
  }, true);

  workspace.subscribe((e) => {
    if (e.kind !== "edit" && e.kind !== "buffer") paintChip();
    if (!menu.hidden && view === "list" && !typing && e.kind !== "edit") render();
  });
  paintChip();
  return { open, close, /** the buffers' SYNC buttons again, as one is turned on or off elsewhere */ paint: paintSync };
}
