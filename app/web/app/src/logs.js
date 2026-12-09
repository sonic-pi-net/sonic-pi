// SPDX-License-Identifier: AGPL-3.0-or-later
// Logs, as native's Logs tab (LogPanel): what each part of Sonic Pi says as it
// runs, side by side, for finding out what happened when something did not
// sound right. Native tails its log files (GUI, Spider, Daemon, SuperSonic);
// the web has none, so each source here is fed as things happen, from the
// moment the page loads: the page itself (GUI), the language runtime, the
// host that boots and feeds the engine, and SuperSonic. Each is a live tail
// with the time of every line, the last 5000 lines kept, following the end
// unless scrolled back.
//
// A pane made hidden (the Debug pane's OSC logs) records from the start too,
// so what happened before it was opened is there to read when it is: while
// hidden its lines wait in memory, the last MAX_LINES of them (a rolling
// window, never the whole session), and nothing is drawn until it is shown.
import { userScrolling } from "./user-scroll.js";

const MAX_LINES = 5000;
const TRIM_AT = MAX_LINES + 500;   // waiting lines are trimmed in batches, not one shift per line

const el = (tag, cls, text) => {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text != null) e.textContent = text;
  return e;
};

const pad = (n, w = 2) => String(n).padStart(w, "0");
const stamp = (d) => `[${pad(d.getHours())}:${pad(d.getMinutes())}:${pad(d.getSeconds())}.${pad(d.getMilliseconds(), 3)}]`;

/**
 * @param root the pane the sources sit in, left to right
 * @param names the sources, as their titles
 * @param shown whether the pane shows from the start (false: its lines wait, see the top, until shown())
 * @returns {{add(name, text), shown(), hidden(), recent(name, n)}} add: a line (or lines) to a source;
 *   shown: the pane has just been shown, so what waited is drawn and the tails that follow the end go there;
 *   hidden: the pane is hidden, so from here its lines wait;
 *   recent: a source's last n lines, each with its time, as text (what a restart carries over: audio-trail.js)
 */
// A message as SuperSonic writes one (/s_new "sonic-pi-beep", 1001, …; a blob by its size); a bundle its messages,
// one a line, the first marked with how far ahead of `now` it is to sound, on the clock its time stamp is on (the
// engine's): "+0.045s", "-0.010s" when it came after its time, nothing for one to play at once. A hair either side of
// now reads +0.000s.
export function oscText(p, now = 0) {
  const arg = (a) => (typeof a === "string" ? JSON.stringify(a) : a instanceof Uint8Array ? `<${a.length} bytes>` : Array.isArray(a) ? `[${a.map(arg).join(", ")}]` : typeof a === "number" && !Number.isInteger(a) ? String(Math.round(a * 1e4) / 1e4) : String(a));
  if (Array.isArray(p)) return `${p[0]}${p.length > 1 ? " " + p.slice(1).map(arg).join(", ") : ""}`;
  const lead = p.timeTag - now, shown = Math.abs(lead).toFixed(3);
  const ahead = p.timeTag > 1 && now ? `${lead < 0 && Number(shown) > 0 ? "-" : "+"}${shown}s ` : "";
  return p.packets.map((q, i) => (i === 0 ? ahead : " ".repeat(ahead.length)) + oscText(q, now)).join("\n");
}

export function createLogs(root, names, { shown = true } = {}) {
  const sources = new Map();
  let frame = 0;
  let visible = shown;

  names.forEach((name, i) => {
    if (i > 0) root.appendChild(divider());
    const pane = el("section", "logs-source");
    pane.appendChild(el("div", "logs-title", name.toUpperCase()));
    const body = el("div", "logs-body");
    body.tabIndex = 0;
    // native binds Copy and Select All to each tail: select all is this pane's lines, not the page
    body.addEventListener("keydown", (e) => {
      if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === "a") {
        e.preventDefault();
        // selectAllChildren, not a range added: the pane is in a shadow root (shadow.js), and WebKit adds no range
        // from inside one to the page's selection (it takes this, and a drag, as Chromium does)
        getSelection().selectAllChildren(body);
      }
    });
    const source = { pane, body, pending: [], lines: 0, following: true, byPlayer: userScrolling(body) };
    // The log follows its newest line until the player scrolls it back, and follows again once scrolled to its end.
    // A scroll that is not the player's (user-scroll.js: the browser putting a hidden log's position back as it is
    // shown again, a log made shorter by the panes around it) does not let go of the end: the log is put back there.
    body.addEventListener("scroll", () => {
      if (!body.clientHeight) return;   // hidden
      const atEnd = body.scrollTop + body.clientHeight >= body.scrollHeight - 4;
      if (!atEnd && source.following && !source.byPlayer()) { body.scrollTop = body.scrollHeight; return; }
      source.following = atEnd;
    }, { passive: true });
    // A following log made shorter (the panes round it resized, the Debug pane's metrics loading above it) stays on
    // its newest line: the browser leaves the scroll position as it was, with no scroll event, and the log may get no
    // new line to move it.
    new ResizeObserver(() => { if (source.following && !source.byPlayer()) body.scrollTop = body.scrollHeight; }).observe(body);
    pane.appendChild(body);
    root.appendChild(pane);
    sources.set(name, source);
  });

  // Dividers invisible at rest that show a grab line on hover, as native's
  // splitter: dragging one moves the room between the sources either side.
  function divider() {
    const d = el("div", "logs-divider");
    d.addEventListener("pointerdown", (e) => {
      const left = d.previousElementSibling, right = d.nextElementSibling;
      if (!left || !right) return;
      d.setPointerCapture(e.pointerId);
      d.classList.add("dragging");
      // from here the sources share the row by their widths now, so a resized window keeps the proportions
      for (const s of sources.values()) {
        s.pane.style.flexGrow = String(s.pane.getBoundingClientRect().width);
        s.pane.style.flexBasis = "0";
      }
      const x0 = e.clientX, lw = left.getBoundingClientRect().width, rw = right.getBoundingClientRect().width;
      const move = (m) => {
        const dx = Math.max(80 - lw, Math.min(rw - 80, m.clientX - x0));
        left.style.flexGrow = String(lw + dx);
        right.style.flexGrow = String(rw - dx);
      };
      const up = () => {
        d.classList.remove("dragging");
        d.removeEventListener("pointermove", move);
        d.removeEventListener("pointerup", up);
        d.removeEventListener("pointercancel", up);
      };
      d.addEventListener("pointermove", move);
      d.addEventListener("pointerup", up);
      d.addEventListener("pointercancel", up);
    });
    return d;
  }

  function flush() {
    frame = 0;
    if (!visible) return;   // hidden between the frame's asking and its coming: the lines keep waiting
    for (const s of sources.values()) {
      if (!s.pending.length) continue;
      // Not while the player scrolls the log (a wheel, touch, key or press in it, user-scroll.js): a line put in then
      // moves the end from under the scroll the browser is animating to it, which stops short of the new end, and the
      // log took that for the player letting go of it. A log wheeled back to its end as a busy program's lines came in
      // stayed where it stopped (2026-12-09). The lines wait until the player has stopped.
      if (s.byPlayer()) { frame ||= requestAnimationFrame(flush); continue; }
      const lines = document.createDocumentFragment();
      for (const [at, text] of s.pending) {
        text.split("\n").forEach((part, i) => {
          const line = el("div", "logs-line");
          if (i === 0) line.appendChild(el("span", "logs-time", `${stamp(at)} `));
          else line.classList.add("logs-more");
          line.appendChild(document.createTextNode(part));
          lines.appendChild(line);
          s.lines++;
        });
      }
      s.pending = [];
      s.body.appendChild(lines);
      for (; s.lines > MAX_LINES; s.lines--) s.body.firstChild.remove();
      if (s.following) s.body.scrollTop = s.body.scrollHeight;
    }
  }

  return {
    add(name, text) {
      const s = sources.get(name);
      if (!s) return;
      s.pending.push([new Date(), String(text)]);
      if (visible) frame ||= requestAnimationFrame(flush);
      else if (s.pending.length > TRIM_AT) s.pending.splice(0, s.pending.length - MAX_LINES);   // the window rolls
    },
    shown() {
      visible = true;
      flush();   // what waited, now: shown() is called as the pane comes into view
      for (const s of sources.values()) if (s.following) s.body.scrollTop = s.body.scrollHeight;
    },
    hidden() {
      visible = false;
    },
    recent(name, n = 100) {
      const s = sources.get(name);
      if (!s) return [];
      const drawn = [...s.body.children].slice(-n).map((l) => l.textContent);
      const waiting = s.pending.map(([at, text]) => `${stamp(at)} ${text}`);
      return [...drawn, ...waiting].slice(-n);
    },
  };
}
