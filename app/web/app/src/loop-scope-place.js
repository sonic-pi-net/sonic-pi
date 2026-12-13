// SPDX-License-Identifier: AGPL-3.0-or-later
// Where a live loop's scope goes in the editor (editor.js loopScopeField): at the end of its loop's header line.

import { MapMode } from "@codemirror/state";

/** The loop's header: its live_loop :name line, or null. */
export function loopHeaderLine(doc, name) {
  const re = new RegExp("^\\s*live_loop\\s+:" + name.replace(/[^\w]/g, "\\$&") + "\\b");
  for (let i = 1; i <= doc.lines; i++) if (re.test(doc.line(i).text)) return doc.line(i);
  return null;
}

/** The line a scope at `from` goes on after an edit (`changes`, giving `doc`), or null for none. Mapped, as the
 * code is typed around it, it keeps to its line; where the edit takes away a character beside its place (its line
 * deleted, the whole buffer pasted over) it goes to its loop's header in the code as it is now, and where the loop
 * is not there, nowhere: mapped, every scope of a buffer pasted over had gone to line 1's end, and with them side by
 * side the line wrapped (Sam, 13 Dec 2026). */
export function scopeLineAfter(changes, doc, from, name) {
  const at = changes.mapPos(from, -1, MapMode.TrackDel);
  return at != null ? doc.lineAt(at) : loopHeaderLine(doc, name);
}
