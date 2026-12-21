// SPDX-License-Identifier: AGPL-3.0-or-later
// Save and Share, the panel of its button: what to share, then how. What: the buffer showing, or the whole set
// (sets.js), the buffer by default. How: its link (share.js) copied to the clipboard, or shown to copy by hand where
// the clipboard is out of reach, as a QR code to scan or save; or saved as a file, a buffer as .txt and a set as .sonicpi,
// which native Sonic Pi opens too. A buffer's link is in the address bar as well. The panel stays open: what was
// done is said in place (the button a tick, and a line under it), and what each kind of thing is, under the choice.
//
// A QR code carries the link's digits form (share.js encodeDigits) in the code's numeric mode, a third more than
// the text link would hold, and stops at a size a phone reads off a screen (share.js qrCode, native's own: past it,
// it says so and points at the link or the file, rather than show a code too dense to scan.
import { tr, trn } from "./i18n.js";
import { icon } from "./icons.js";
import { qrCode } from "./share.js";
import { saveFile } from "./file-dialogs.js";

const SCAN_MIN = 3;  // CSS px a module needs to be read off a screen by a phone's camera: finer, the panel says to make it larger

/**
 * scopes: { buffer: {...}, set: {...} }, each { icon, kind (its tile's words, e.g. "This buffer"), summary (its name
 * and what it holds, e.g. "drums · 12 lines"), title (the words for it, e.g. "buffer 3"), link() (its text link), qrLink() (its link for
 * a QR code), save() (saves it as a file: its name, or null when put off), fileKind (".txt", ".sonicpi"), about (what
 * it is and what its file opens in), fields ({ name, nameMax, set(name,
 * description) }, and a set's description and descriptionMax: given in the panel above the actions; the name is its
 * file's) }. save(name, blob) saves a QR code's image (file-dialogs.js's saveFile unless given).
 */
// the link's two ways side by side, then its QR code, then its file
const ACTS = [
  ["copy", "copy", tr("Copy link"), tr("Copy the link")],
  ["show", "link", tr("Show link"), tr("Show the link")],
  ["qr", "qrcode", tr("QR code"), tr("Show a QR code")],
  ["file", "download", tr("Save file"), (s) => tr("Save as a %1 file", s.fileKind)],
];

export function createShareMenu({ button, menu, scopes, clipboard, ready = null, save = saveFile }) {
  // what the links need (share.js loadShareCodec), fetched as a pointer or the focus reaches the button: in long
  // before a tap lands, and the menu opens once it is (its link is written as it opens)
  for (const type of ["pointerover", "pointerdown", "focus"]) button.addEventListener(type, () => { ready?.()?.catch?.(() => {}); }, { passive: true });
  let scope = "buffer", body = null, view = null;
  // a phone's: the panel as About is there, a dialog over the page dimmed and blurred behind it (style.css); a tap on
  // the page behind closes it, as a click outside the menu does
  const backdrop = document.createElement("div");
  backdrop.className = "sm-backdrop";
  backdrop.hidden = true;
  menu.before(backdrop);
  const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };
  const glyph = (name) => { const s = el("span", "sm-glyph"); s.innerHTML = icon(name); return s; };

  function open() {
    scopes.buffer.link();   // the buffer's link in the address bar as the panel opens, to copy from there too
    render();
    const r = button.getBoundingClientRect();
    menu.style.setProperty("--picker-top", `${Math.round(r.bottom) + 6}px`);
    menu.style.setProperty("--menu-left", `${Math.round(Math.max(12, Math.min(r.left, window.innerWidth - 352)))}px`);
    menu.hidden = false;
    backdrop.hidden = false;
    button.setAttribute("aria-expanded", "true");
    menu.querySelector(".sm-what [aria-checked=true]").focus();
  }
  // what to share (the buffer or the set, two tabs), its panel (what it is, what it's called), then the four ways
  function render() {
    const s = scopes[scope];
    unlarge();
    menu.innerHTML = "";
    // its head: the word, and a dialog's close, as About's
    const top = el("div", "sm-top"), shut = el("button", "round-btn square dialog-close");
    shut.type = "button"; shut.title = tr("Close (Esc)"); shut.setAttribute("aria-label", tr("Close"));
    shut.innerHTML = icon("x");
    shut.addEventListener("click", close);
    top.append(el("div", "sm-step", tr("Save and Share")), shut);
    menu.append(top);
    const what = el("div", "sm-what");
    what.setAttribute("role", "radiogroup");
    what.setAttribute("aria-label", tr("What to share"));
    const keys = Object.keys(scopes);
    const choose = (key) => { if (scope === key) return; scope = key; render(); menu.querySelector(".sm-what [aria-checked=true]").focus(); };
    for (const key of keys) {
      const sc = scopes[key], b = el("button", "sm-what-opt");
      b.dataset.scope = key;
      b.type = "button";
      b.setAttribute("role", "radio");
      b.setAttribute("aria-checked", String(key === scope));
      b.tabIndex = key === scope ? 0 : -1;
      const words = el("span", "sm-what-words");
      words.append(el("span", "sm-what-name", sc.kind), el("span", "sm-what-sum", sc.summary));
      b.append(glyph(sc.icon), words);
      b.addEventListener("click", () => choose(key));
      b.addEventListener("keydown", (e) => {
        if (!["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown"].includes(e.key)) return;
        e.preventDefault();
        choose(keys[(keys.indexOf(scope) + (e.key === "ArrowLeft" || e.key === "ArrowUp" ? keys.length - 1 : 1)) % keys.length]);
      });
      what.append(b);
    }
    menu.append(what);
    // the chosen tab's panel, joined to it: what it is, what it's called, and a set's description or a buffer's
    // code. One height either way, so the actions under it stay where they are
    // a card as the quickstart's (ui/card.css), its bar the chosen tab: the body what it is and what it's called, the
    // foot the ways to share it
    const card = el("div", "sm-card" + (keys.indexOf(scope) === 0 ? " first" : " last"));
    const panel = el("div", "sm-panel");
    // the panel's body (what it is, its name, its code or description), and in its place, the same size, a QR code or
    // the link shown: in the card, never below it where a phone's screen would cut it off
    body = el("div", "sm-body");
    const about = el("p", "sm-about", s.about);
    about.setAttribute("aria-live", "polite");   // what was just done is said here, in the card, in the about's place (done)
    body.append(about);
    if (s.fields) body.append(fields(s.fields, what.querySelector("[aria-checked=true] .sm-what-sum"), s));
    view = el("div", "sm-view");
    view.hidden = true;
    view.setAttribute("aria-live", "polite");
    panel.append(body, view);
    card.append(panel);
    menu.append(card);
    const how = el("div", "sm-how");
    for (const [act, ic, label, tip] of ACTS) {
      const b = el("button", "sm-act");
      b.type = "button";
      b.dataset.act = act;
      b.title = typeof tip === "function" ? tip(s) : tip;
      b.setAttribute("aria-label", b.title);
      b.append(glyph(ic), el("span", "sm-act-label", label));
      b.addEventListener("click", () => act === "copy" ? copy() : act === "file" ? file() : show(act));
      how.append(b);
    }
    card.append(how);
  }
  // what it's called, and a set's description, in a box of their own: each labelled, with what it's for beside the
  // label. Saved as they are typed, the tile's line following the name.
  function fields(f, tileSum, s) {
    const box = el("div", "sm-fields");
    const row = (label, hint, id) => { const r = el("div", "sm-field-head"), l = el("label", "sm-field-label", label); l.htmlFor = id; r.append(l); if (hint) r.append(el("span", "sm-field-hint", hint)); return r; };
    const name = el("input", "sm-field");
    name.value = f.name; name.maxLength = f.nameMax; name.id = "sm-name"; name.spellcheck = false;
    box.append(row(tr("Name"), "", name.id), name);
    let about = null;
    if (f.descriptionMax) {
      about = el("textarea", "sm-field sm-field-about");
      about.rows = 3; about.id = "sm-about";
      about.value = f.description; about.maxLength = f.descriptionMax;
      about.placeholder = tr("Describe this set...");
      box.append(row(tr("Description"), tr("optional"), about.id), about);
    }
    let timer = 0;
    const keep = () => { clearTimeout(timer); timer = setTimeout(() => { f.set(name.value, about?.value); tileSum.textContent = s.summary; }, 300); };
    name.addEventListener("input", keep);
    about?.addEventListener("input", keep);
    name.addEventListener("blur", () => { if (!name.value.trim()) name.value = f.name; });   // a name can't be emptied: it keeps the one it had
    return box;
  }
  // an action done: its button a tick with the word for it a moment, and what it did said under the row
  function done(act, word, said) {
    const b = menu.querySelector(`.sm-act[data-act=${act}]`);
    for (const r of menu.querySelectorAll(".sm-act")) r.setAttribute("aria-pressed", "false");
    if (b) {
      b.classList.add("done");
      b.querySelector(".sm-glyph").innerHTML = icon("check");
      b.querySelector(".sm-act-label").textContent = word;
      clearTimeout(b.doneTimer);
      b.doneTimer = setTimeout(() => { if (!b.isConnected) return; const [, ic, label] = ACTS.find((a) => a[0] === act); b.classList.remove("done"); b.querySelector(".sm-glyph").innerHTML = icon(ic); b.querySelector(".sm-act-label").textContent = label; }, 2500);
    }
    view.hidden = true; body.hidden = false;   // the body back, what was done said in the card's own line
    const about = body.querySelector(".sm-about");
    about.textContent = said;
    about.classList.add("said");
  }
  function close() {
    unlarge();
    if (menu.hidden) return;
    const focused = menu.contains(document.activeElement);
    menu.hidden = true;
    backdrop.hidden = true;
    button.setAttribute("aria-expanded", "false");
    if (focused) button.focus();   // back where it was; focus that has moved on (another buffer shown, its editor) stays
  }
  async function copy() {
    const s = scopes[scope], url = s.link();
    try { await clipboard(url); } catch { show("show"); return; }   // no clipboard to be had: the link, to copy by hand
    done("copy", tr("Copied"), tr("Link copied"));
  }
  async function file() {
    const s = scopes[scope], name = await s.save();
    if (name) done("file", tr("Saved"), tr("Saved %1", name));
  }
  // a QR code or the link, shown in the panel in place of its body; the same one pressed again puts the body back
  function show(act) {
    unlarge();
    const s = scopes[scope];
    const again = menu.querySelector(`.sm-act[data-act=${act}]`)?.getAttribute("aria-pressed") === "true";
    for (const r of menu.querySelectorAll(".sm-act")) r.setAttribute("aria-pressed", String(!again && r.dataset.act === act));
    if (again) { view.hidden = true; body.hidden = false; return; }
    const room = body.hidden ? view.offsetHeight : body.offsetHeight;   // the body's own height: the view takes just that
    view.style.height = `${room}px`;
    view.innerHTML = "";
    body.hidden = true;
    view.hidden = false;
    const detailOf = view;
    if (act === "show") {
      const url = s.link();
      const field = el("textarea", "sm-url");
      field.readOnly = true;
      field.value = url;
      field.rows = 3;
      field.setAttribute("aria-label", tr("The link"));
      detailOf.append(field, el("div", "sm-note", scope === "buffer" ? trn("%1 character · the address bar has it too", "%1 characters · the address bar has it too", url.length) : trn("%1 character", "%1 characters", url.length)));
      field.focus();
      return;
    }
    view.style.height = "";   // a code takes the panel's width, and the card grows under it
    showQR(s.qrLink(), s);
  }
  function showQR(url, s) {
    const detailOf = view;
    const qr = qrCode(url);
    if (!qr) {
      detailOf.append(el("div", "sm-note", scope === "set" ? tr("this set is too big for a QR code a phone can read: copy the link or save it as a file instead") : tr("this program is too big for a QR code a phone can read: copy the link or save it as a file instead")));
      return;
    }
    // As wide as the panel, or larger: the whole panel, over the dimmed page, as much of the screen as it can have
    // (a big program's code is too fine to scan at the panel's width, and Larger is lit). A click on it, or
    // Larger, makes it so; Smaller, or a click again, puts it back.
    const n = qr.size;
    const draw = () => {
      detailOf.replaceChildren();
      menu.classList.toggle("sm-large", large);
      backdrop.classList.toggle("sm-dim", large);
      menu.style.width = "";
      const fine = !large && view.clientWidth / (n + 8) < SCAN_MIN;
      const bigger = el("button", fine ? "sm-save primary" : "sm-save", large ? tr("Smaller") : tr("Larger"));
      bigger.setAttribute("aria-pressed", String(large));
      bigger.addEventListener("click", () => { large = !large; draw(); menu.querySelector(".sm-qr-buttons .sm-save")?.focus(); });
      const image = el("button", "sm-save", tr("Save the image"));
      // for printing: 8 pixels a module, whatever the screen
      image.addEventListener("click", () => drawQR(qr, 8).toBlob((blob) => save(`sonic-pi-${s.title.replace(/[^\w-]+/g, "-")}.png`, blob)));
      const buttons = el("div", "sm-qr-buttons");
      buttons.append(bigger, image);
      detailOf.append(buttons);
      // larger: the height the screen leaves once the rest of the panel has its own, and the panel as wide as that
      let size = view.clientWidth;
      if (large) {
        const around = menu.offsetWidth - view.clientWidth;
        size = Math.floor(Math.min(window.innerHeight * 0.96 - menu.offsetHeight - 8, window.innerWidth * 0.96 - around));
        menu.style.width = `${size + around}px`;
      }
      const canvas = fitQR(qr, size);
      canvas.title = large ? tr("Make it smaller") : tr("Make it larger");
      canvas.classList.toggle("large", large);
      canvas.addEventListener("click", () => { large = !large; draw(); });
      detailOf.prepend(canvas);
    };
    draw();
  }
  let large = false;   // the QR code the size of the screen, and the panel around it
  const unlarge = () => { large = false; menu.classList.remove("sm-large"); backdrop.classList.remove("sm-dim"); menu.style.width = ""; };

  button.addEventListener("click", () => {
    if (!menu.hidden) return close();
    Promise.resolve(ready?.()).then(open, (e) => console.error("the share links could not load:", e));
  });
  document.addEventListener("pointerdown", (e) => { if (!menu.hidden && !menu.contains(e.target) && !button.contains(e.target)) close(); }, true);
  document.addEventListener("keydown", (e) => { if ((e.key === "Escape" || (e.key === "g" && e.ctrlKey)) && !menu.hidden) { e.stopPropagation(); e.preventDefault(); close(); } }, true);   // Escape, or Emacs's Ctrl-G
  return { open, close };
}

// A code (share.js qrCode) drawn modulePx pixels a module, in white with its quiet zone of 4 modules.
function drawQR(qr, modulePx) {
  const n = qr.size, quiet = 4, px = modulePx * (n + quiet * 2);
  const canvas = document.createElement("canvas");
  canvas.className = "sm-qr";
  canvas.width = canvas.height = px;
  canvas.setAttribute("role", "img");
  canvas.setAttribute("aria-label", tr("QR code of the link"));
  const ctx = canvas.getContext("2d");
  ctx.fillStyle = "#fff";
  ctx.fillRect(0, 0, px, px);
  ctx.fillStyle = "#000";
  for (let r = 0; r < n; r++) for (let c = 0; c < n; c++) if (qr.isDark(r, c)) ctx.fillRect((c + quiet) * modulePx, (r + quiet) * modulePx, modulePx, modulePx);
  return canvas;
}
// A code to show, up to cssSize across: drawn at the size it is shown, a whole number of the screen's pixels a module.
// Drawn at one size and shown at another, the browser scales it, and a module comes out a pixel wider or narrower
// here and there: an uneven grid, which a camera reads badly.
function fitQR(qr, cssSize) {
  const dpr = window.devicePixelRatio || 1, n = qr.size;
  const canvas = drawQR(qr, Math.max(1, Math.floor((cssSize * dpr) / (n + 8))));
  canvas.style.width = canvas.style.height = `${canvas.width / dpr}px`;
  return canvas;
}
