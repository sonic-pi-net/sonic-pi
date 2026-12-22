// SPDX-License-Identifier: AGPL-3.0-or-later
// Which column each of the Debug pane's metrics cards goes in (main.js packMetrics draws it). The cards run in an
// order that keeps those that belong together side by side, and it is cut into columns where that leaves the tallest
// shortest and the rest most even. There are two orders, and the one that comes out shorter is used (the first, if
// they are the same): the web has a card more than the plugin, AudioWorklet, and no one order suits every width of both.
const ORDERS = [
  ["OSC Out", "OSC In", "Engine Scheduler", "Buffers & SynthDefs", "Engine", "Ring Buffer Level", "Audio", "AudioWorklet", "Clock"],
  ["OSC Out", "OSC In", "Buffers & SynthDefs", "Engine Scheduler", "Clock", "Engine", "Ring Buffer Level", "Audio", "AudioWorklet"],
];

const ONE_ROW = ["OSC Out", "OSC In", "Engine Scheduler", "Engine", "Ring Buffer Level", "Audio", "AudioWorklet", "Clock", "Buffers & SynthDefs"];
const FITS = 232;   // the height the cards have at first, in a window of 1440 by 900

const inOrder = (cards, order) => {
  const at = (c) => { const i = order.indexOf(c.title); return i < 0 ? order.length : i; };   // one not named here goes last
  return [...cards].sort((a, b) => at(a) - at(b));
};

/** The cards in columns, with room for `most` of them: one row if every card fits in it; else the fewest columns that
 *  need no scrolling, as a card alone in a column is mostly empty; else as many as there is room for. */
export function layoutOf(cards, most, gap) {
  if (most >= cards.length) return inOrder(cards, ONE_ROW).map((c) => [c]);
  for (let n = 1; n < most; n++) {
    const cols = columnsOf(cards, n, gap);
    if (cols.every((col) => col.reduce((h, c) => h + c.height + gap, -gap) <= FITS)) return cols;
  }
  return columnsOf(cards, most, gap);
}

/** The cards ({ title, height }) in at most n columns, each a list from the top down; gap is the room between two. */
export function columnsOf(cards, n, gap) {
  let best = null, run;
  const cut = (from, left, cols, tallest, squares) => {
    if (best && tallest > best.tallest) return;
    if (left === 0) {
      if (from === run.length && (!best || tallest < best.tallest || squares < best.squares)) best = { cols, tallest, squares };
      return;
    }
    let h = -gap;
    for (let to = from + 1; to <= run.length - left + 1; to++) {
      h += run[to - 1].height + gap;
      cut(to, left - 1, [...cols, run.slice(from, to)], Math.max(tallest, h), squares + h * h);
    }
  };
  for (const order of ORDERS) {
    run = inOrder(cards, order);
    cut(0, Math.min(n, run.length), [], 0, 0);
  }
  return best ? best.cols : [];
}
