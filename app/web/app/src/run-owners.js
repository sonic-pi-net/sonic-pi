// SPDX-License-Identifier: AGPL-3.0-or-later
// Whose a run is, by its group (Scheduler#stop_group): a run belongs to one, and a group stops as one, with every
// group under it. A buffer's runs are its own group under the buffers', there for the session. The cards' runs are
// all in the one group, the cards': a card has none of its own, and stops by its runs (ui/deck.js,
// Scheduler#stop_run). The process table says each run's group, so a page that did not start a run (a plugin's, made
// again when its window opens while its instance plays on) knows a buffer's run for that buffer's from the table.
export const BUFFERS_GROUP = 999, BUFFER_GROUP = 1000;   // buffer n's group is 1000 + n, under 999
export const CARDS_GROUP = 2000;                          // every card's runs

/** The buffers' runs among `runGroups` (a status's: [job, group] pairs): [job, buffer] pairs. */
export const bufferRuns = (runGroups) => runGroups.filter(([, group]) => group >= BUFFER_GROUP && group < CARDS_GROUP).map(([job, group]) => [job, group - BUFFER_GROUP]);

/** The cards' runs with something of theirs live, from a status. */
export function cardRuns({ runs, runGroups }) {
  const cards = new Set(runGroups.filter(([, group]) => group === CARDS_GROUP).map(([job]) => job));
  return runs.filter((job) => cards.has(job));
}

/**
 * A live loop's scope from before this page (the instance says its record again to a page that opens) is drawn
 * once the table says its run is going: before that the page does not know the run, and would take the scope for
 * one whose run is over. `waiting`: the scopes not yet drawn, each with its run's `job`; `jobs`: a status's.
 * @returns { due: those whose run is going, waiting: the rest }
 */
export function scopesDue(waiting, jobs) {
  const going = (s) => jobs.includes(s.job);
  return { due: waiting.filter(going), waiting: waiting.filter((s) => !going(s)) };
}
