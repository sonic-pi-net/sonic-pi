// SPDX-License-Identifier: AGPL-3.0-or-later
// What every run opens with, for the player's settings (the preferences' switches): on line 1, ahead of the code, so
// every line of the code keeps its number (native puts its use_arg_checks on a line of its own).

/**
 * The calls a run opens with, each ending "; ", or "" for none.
 *   safe, warnUnknownOpts, externalSynths: the Synths and FX switches.
 *   onBeat: Run on the next beat. A buffer's run waits for the next beat of the session's count, as `link 1` at
 *     the top of its code would: in a DAW the DAW's beat while it plays, and the beat its instances share while it
 *     is stopped. A bar is the code's own to wait for, with `link`.
 *   buffer: whether the run is a buffer's (Run, and a buffer a DAW's transport starts). Only those wait: a key, a
 *     card and a sample's preview sound at once.
 */
export function runPrefix({ safe, warnUnknownOpts, externalSynths, onBeat, buffer }) {
  return `${safe ? "use_arg_checks true; " : ""}${warnUnknownOpts ? "__warn_unknown_opts true; " : ""}${externalSynths ? "use_external_synths true; " : ""}${onBeat && buffer ? "link 1; " : ""}`;
}

/**
 * Whether Run on the next beat is on before the player has set it: on in a plugin, where a run is meant to land on
 * the DAW's beat, and off on the web.
 */
export function onBeatByDefault({ inPlugin }) {
  return !!inPlugin;
}
