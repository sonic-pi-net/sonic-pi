// SPDX-License-Identifier: AGPL-3.0-or-later
// Logs, as native's Logs tab (LogPanel): what each part of Sonic Pi says as it
// runs, side by side, for finding out what happened when something did not
// sound right. Native tails its log files (GUI, Spider, Daemon, SuperSonic);
// the web has none, so each source here is fed as things happen, from the
// moment the page loads: the page itself (GUI), the language runtime, the
// host that boots and feeds the engine, and SuperSonic. Each is a live tail
// with the time of every line, the last 5000 lines kept, following the end
// unless scrolled back. The lines are kept in memory and the DOM holds only the
// rows near the scroll position (line-window.js), so adding a line to a full
// log costs the same as adding one to an empty log.
//
// A pane made hidden (the Debug pane's OSC logs) records from the start too,
// so what happened before it was opened is there to read when it is: while
// hidden its lines wait in memory, the last MAX_LINES of them (a rolling
// window, never the whole session), and nothing is drawn until it is shown.
import { lineWindow } from "./line-window.js";

const MAX_LINES = 5000;
const IN_PAGE = 300;   // rows of one log in the DOM at once; the pane at full size shows about 100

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
 * @returns {{add(name, text), shown(), hidden(), recent(name, n), counts()}} add: appends a line (or lines) to a source;
 *   shown: call when the pane is shown: draws the pending lines and scrolls each log that was at its end back to its end;
 *   hidden: call when the pane is hidden: lines added after this stay pending until shown();
 *   recent: returns a source's last n lines as text, each with its time (audio-trail.js copies them across a restart);
 *   counts: returns, for each source, { lines: lines kept (at most MAX_LINES), waiting: lines not yet drawn because
 *     the pane is hidden or scrolled by the user, inPage: rows in the DOM (at most `window`), added: total lines
 *     passed to add() since the page loaded }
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
        all = true;
      } else if (!["Meta", "Control", "Shift", "Alt"].includes(e.key) && !((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === "c")) all = false;
    });
    // Select all then Copy copies every line in source.rows, not only the rows in the DOM (line-window.js)
    let all = false;
    body.addEventListener("pointerdown", () => { all = false; });
    body.addEventListener("copy", (e) => {
      if (!all || !e.clipboardData) return;
      e.clipboardData.setData("text/plain", source.rows.map((r) => r.text).join("\n"));
      e.preventDefault();
    });
    // The log follows its newest line until the player scrolls it back, and follows again once scrolled to its end
    // (line-window.js). A scroll that is not the player's (user-scroll.js: the browser putting a hidden log's
    // position back as it is shown again, a log made shorter by the panes around it) does not let go of the end.
    const source = lineWindow(body, body, { max: MAX_LINES, window: IN_PAGE, endWithin: 4 });
    source.pane = pane;
    source.added = 0;   // total lines passed to add()
    source.body = body;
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
      s.take();
    }
  }

  // One row per line of text. Only the first line of an add() call shows the time; the others are indented (.logs-more)
  const row = (at, part, i) => {
    const time = i === 0 ? `${stamp(at)} ` : "";
    return { text: time + part, make: () => {
      const line = el("div", i === 0 ? "logs-line" : "logs-line logs-more");
      if (time) line.appendChild(el("span", "logs-time", time));
      line.appendChild(document.createTextNode(part));
      return line;
    } };
  };

  return {
    add(name, text) {
      const s = sources.get(name);
      if (!s) return;
      const at = new Date();
      String(text).split("\n").forEach((part, i) => { s.add(row(at, part, i)); s.added++; });   // while the pane is hidden the rows stay in s.pending, capped at MAX_LINES
      if (visible) frame ||= requestAnimationFrame(flush);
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
      return [...s.rows.slice(-n), ...s.pending].slice(-n).map((r) => r.text);
    },
    counts() {
      return Object.fromEntries([...sources].map(([name, s]) => [name, { lines: s.rows.length + s.pending.length, waiting: s.pending.length, inPage: s.shown.length, added: s.added, window: IN_PAGE }]));
    },
  };
}
