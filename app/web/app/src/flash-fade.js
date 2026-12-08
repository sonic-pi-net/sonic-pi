// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// A line's flash fading after its sound (editor.js flashLine; main.js flashPrefs): its wash over the code and its dot
// in the gutter, at their brightest as the line sounds and fading together over Flash fade, in FADE_STEPS steps, a
// hit on a line still fading starting it again. Both are at the step their line's latest hit says, so they never
// part, and the lines that sounded at one moment (main.js flashLine) share a hit and fade as one.
// Stepped each frame without touching the editor's state: CodeMirror hears of a flash only when its line lights and
// when it goes out (editor.js flashField, lit-lines.js), as before there was a fade. A step moves a wash's range from
// one step's highlight to the next and draws the dots again; nothing else. Stepped through the editor's updates
// instead, a busy piece at a phone's speed spent 5% of the main thread on them (2026-12-08).
// The wash: a CSS highlight for each step (style.css ::highlight(sp-flash) as the line sounds, sp-flash-15 down to
// -1), each lit line's range in the one for its step. The ranges are made again after each of the editor's updates,
// as a redraw replaces the text they were in (editor.js codeRange), and only moved between those.
// The dot: drawn on a canvas over the line numbers, where it was the gutter's mark, as bright as its wash, and in the
// colour of what lit it (DOT_COLOURS). The gutter still marks its line (sp-flash-dot) for what reads it.
// With Reduce animations on, a lit line is at its brightest for as long as it is lit (native's hold).
import { EditorView, ViewPlugin } from "@codemirror/view";

export const FADE_STEPS = 16;
// The dot's size, in the line numbers' ems, at most: it sits in the middle of the gap before the number, and where
// that is narrower (a narrow window's, style.css: 0.45em, not 1.2em) it is smaller, to keep clear of the number.
const DOT_SIZE = 0.4;
// a dot's colour by what lit its line (scheduler.rb record_flash): a block's as its do and end are coloured, a sound's
// and a control's the accent, a message's (MIDI, OSC) as numbers are
const DOT_COLOURS = { block: "--KeywordForeground", midi: "--NumberForeground", osc: "--NumberForeground" };
const DOT_COLOUR = "--HighlightedBackground";

/** How bright a flash is at t (0 as it sounds, 1 at the end of Flash fade): 1 to 0, eased at both ends. It leaves its
 *  top slowly, so a loop that goes round faster than the fade glows with a small dip at each sound rather than
 *  flickering, and a slow one pulses from full to nothing (at the default 700 ms: a dip of 2% at 62 ms a round, 8% at
 *  125, 28% at 250, 81% at 500). */
const fade = (t) => (1 + Math.cos(Math.PI * t)) / 2;

/**
 * The fade's extension and plugin.
 * @param codeRange  codeRange(view, line): a StaticRange over a line's code, or null where there is none on screen
 * @param lit        lit(state): the lit lines, line -> { wash, dot } (editor.js flashField)
 * @param still      still(): Reduce animations is on
 * @param fadeMs     fadeMs(): Flash fade, in ms
 */
export function flashFade({ codeRange, lit, still, fadeMs }) {
  const able = typeof CSS !== "undefined" && !!CSS.highlights;
  const washes = [];   // by step, 1 to FADE_STEPS
  if (able) for (let k = 1; k <= FADE_STEPS; k++) CSS.highlights.set(k === FADE_STEPS ? "sp-flash" : `sp-flash-${k}`, (washes[k] = new Highlight()));

  const plugin = ViewPlugin.fromClass(class {
    constructor(view) {
      this.view = view;
      this.hits = new Map();     // line -> when it last sounded
      this.by = new Map();       // line -> what lit it last ("sound", "control", "midi", "osc", "block")
      this.washed = new Map();   // line -> { range, step }: its wash as painted
      this.dots = new Map();     // line -> the step its dot was drawn at
      this.frame = 0;
      this.redraw = false;       // the dots drawn again on the next frame, whether or not a step moved
      this.canvas = null;
      this.onScroll = () => { if (this.dots.size) this.soon(true); };   // the dots go with their lines
      view.scrollDOM.addEventListener("scroll", this.onScroll, { passive: true });
    }
    /** Lines that sounded at `at` (line -> what lit it): their flashes start again, their dots in its colour. */
    hit(lines, at) {
      for (const [n, by] of lines) { this.hits.set(n, at); this.by.set(n, by); }
      this.soon(true);
    }
    soon(redraw = false) {
      this.redraw ||= redraw;
      if (!this.frame) this.frame = requestAnimationFrame(() => this.step());
    }
    stepOf(n, now, held) {
      const at = this.hits.get(n);
      if (held || at == null) return FADE_STEPS;
      return Math.max(1, Math.ceil(FADE_STEPS * fade(Math.min(1, (now - at) / fadeMs()))));
    }
    /** After each of the editor's updates: every lit line's wash made again, at its step, and the dots left for the
     *  next frame to draw (step). Not drawn here: this runs after every update while anything is lit, and drawing reads
     *  the layout. The browser shows nothing before that frame, so the wash and the dot appear together. */
    paint() {
      const view = this.view, now = performance.now(), held = still();
      if (able) for (let k = 1; k <= FADE_STEPS; k++) if (washes[k].size) washes[k].clear();
      this.washed.clear();
      for (const [n, f] of lit(view.state)) {
        if (!f.wash || !able) continue;
        const range = codeRange(view, n);
        if (!range) continue;
        const step = this.stepOf(n, now, held);
        washes[step].add(range);
        this.washed.set(n, { range, step });
      }
      this.soon(true);
    }
    /** Each frame while anything is lit: the washes moved to their steps, and the dots drawn if any has moved. */
    step() {
      this.frame = 0;
      const view = this.view, lines = lit(view.state);
      if (!lines.size) {   // all gone out (paint has taken their washes off): nothing of theirs kept
        if (this.dots.size) { this.dots.clear(); this.draw(); }
        this.hits.clear();
        this.by.clear();
        this.redraw = false;
        return;
      }
      const now = performance.now(), held = still();
      for (const [n, w] of this.washed) {
        const step = this.stepOf(n, now, held);
        if (step !== w.step) { washes[w.step].delete(w.range); washes[step].add(w.range); w.step = step; }
      }
      let moved = this.redraw, dotted = 0;
      for (const [n, f] of lines) if (f.dot) { dotted++; if (this.dots.get(n) !== this.stepOf(n, now, held)) moved = true; }
      if (moved || dotted !== this.dots.size) {
        this.dots.clear();
        for (const [n, f] of lines) if (f.dot) this.dots.set(n, this.stepOf(n, now, held));
        this.draw();
      }
      this.redraw = false;
      this.frame = requestAnimationFrame(() => this.step());
    }
    /** The dots, on a canvas over the line numbers as tall as the code's room: made the first time there is one. */
    draw() {
      const view = this.view, numbers = view.dom.querySelector(".cm-lineNumbers");
      if (!this.canvas) {
        if (!this.dots.size) return;
        this.canvas = document.createElement("canvas");
        this.canvas.className = "sp-flash-dots";
        this.canvas.setAttribute("aria-hidden", "true");
        view.dom.appendChild(this.canvas);
      }
      const c = this.canvas, g = c.getContext("2d");
      if (!this.dots.size || !numbers) { g.clearRect(0, 0, c.width, c.height); return; }
      const box = view.dom.getBoundingClientRect(), room = view.scrollDOM.getBoundingClientRect(), nb = numbers.getBoundingClientRect();
      const cell = getComputedStyle(numbers.querySelector(".cm-gutterElement") ?? numbers);
      const em = parseFloat(cell.fontSize) || 14, gap = parseFloat(cell.paddingLeft) || DOT_SIZE * em;
      const dpr = window.devicePixelRatio || 1, w = Math.ceil(gap) + 2, h = Math.ceil(room.height);
      if (c.width !== Math.round(w * dpr) || c.height !== Math.round(h * dpr)) {
        c.width = Math.round(w * dpr);
        c.height = Math.round(h * dpr);
        c.style.width = `${w}px`;
        c.style.height = `${h}px`;
      }
      c.style.left = `${nb.left - box.left}px`;
      c.style.top = `${room.top - box.top}px`;
      g.setTransform(dpr, 0, 0, dpr, 0, 0);
      g.clearRect(0, 0, w, h);
      const style = getComputedStyle(view.dom), colours = {};
      const colourOf = (name) => (colours[name] ??= style.getPropertyValue(name).trim() || "#e8318a");
      const doc = view.state.doc, r = Math.min(DOT_SIZE * em, Math.max(3, gap - 3)) / 2, x = gap / 2, top = view.documentTop - room.top;
      for (const [n, step] of this.dots) {
        if (n < 1 || n > doc.lines) continue;
        const block = view.lineBlockAt(doc.line(n).from), y = top + block.top + block.height / 2;
        if (y < -em || y > h + em) continue;
        g.globalAlpha = step / FADE_STEPS;
        g.fillStyle = colourOf(DOT_COLOURS[this.by.get(n)] ?? DOT_COLOUR);
        g.beginPath();
        g.arc(x, y, r, 0, 2 * Math.PI);
        g.fill();
      }
      g.globalAlpha = 1;
    }
    update(u) {
      if (u.docChanged) { this.hits.clear(); this.by.clear(); }   // flashField has put every line out: an edit moves lines
    }
    destroy() {
      if (this.frame) cancelAnimationFrame(this.frame);
      this.view.scrollDOM.removeEventListener("scroll", this.onScroll);
      this.canvas?.remove();
      if (able) for (let k = 1; k <= FADE_STEPS; k++) washes[k].clear();
    }
  });

  // after each of the editor's updates, while anything is lit or was
  const repaint = EditorView.updateListener.of((u) => {
    const p = u.view.plugin(plugin);
    if (p && (lit(u.state).size || p.washed.size || p.dots.size)) p.paint();
  });

  return { extension: [plugin, repaint], plugin };
}
