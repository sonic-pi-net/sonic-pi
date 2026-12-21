// SPDX-License-Identifier: AGPL-3.0-or-later
// A set: all ten buffers saved together as one .sonicpi file, native Sonic Pi's
// format (app/gui/utils/setbundle.cpp, SetBundle), line for line, so a set
// saved by either opens in the other. Plain text with #-- marker lines: a
// header, the meta (the buffer showing, each buffer's zoom) as JSON, then one
// marker per buffer that has code, its code after it. The markers are Ruby
// comments, so the file stays readable and diffable. A line of code that
// itself starts #-- is written behind "#-- ~" and read back without it.
//
// Room to grow, as native's: the header names the format's version, and a file
// from a newer version is refused rather than misread. Anything new goes in
// the meta, whose keys this version does not know are kept (load.meta, handed
// back to serialise), so a set passed through either app loses none of them.
// The meta is written as Qt writes JSON, its keys sorted, byte for byte.
//
// The web's code has one size for every buffer, where native's buffers each
// have a zoom: a set's zooms are carried through as they came (workspace.js
// keeps them with the set), so a set passed through the web keeps them.
import { tr } from "./i18n.js";

export const MAX_BUFFERS = 10;
export const VERSION = 1;
export const DEFAULT_ZOOM = 2, MIN_ZOOM = -5, MAX_ZOOM = 20;   // native's SonicPiScintilla::kDefaultZoom and bounds
export const NAME_MAX = 80;   // a buffer's name, at most (native's SetBundle::NameMax)

const HEADER = `#-- Sonic Pi Set v${VERSION}`;
const HEADER_ANY = /^#-- Sonic Pi Set v(\d+)$/;
const META = "#-- meta ";
const ESCAPE = "#-- ~";
const BUFFER = /^#-- buffer (\d+)$/;
const BOM = "\uFEFF";

const clampZoom = (z) => Math.min(MAX_ZOOM, Math.max(MIN_ZOOM, z));
// Qt's QString::trimmed: the white space QChar::isSpace says is (not JavaScript's trim, which takes U+FEFF and leaves
// U+0085)
const trimmed = (s) => s.replace(/^[\t\n\v\f\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]+|[\t\n\v\f\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]+$/g, "");
// Qt's QJsonValue::toInt(default): a whole number an int can hold, else the default
const toInt = (v, d) => (Number.isInteger(v) && v >= -2147483648 && v <= 2147483647 ? v : d);
// QJsonDocument's compact JSON, byte for byte: an object's keys in order, at every depth, and a number's exponent
// in at least two digits (1e-07, where JSON.stringify writes 1e-7)
const qtJSON = (v) => Array.isArray(v) ? `[${v.map(qtJSON).join(",")}]`
  : v && typeof v === "object" ? `{${Object.keys(v).sort().map((k) => `${JSON.stringify(k)}:${qtJSON(v[k])}`).join(",")}}`
  : typeof v === "number" ? JSON.stringify(v).replace(/e([+-])(\d)$/, "e$10$2")
  : JSON.stringify(v);

/** The set's text: buffers (strings, up to ten), the index of the buffer showing, each one's zoom, and meta keys to keep. */
export function serialise(buffers, current, zooms = [], keep = {}) {
  const meta = { ...keep, current, zooms: Array.from({ length: MAX_BUFFERS }, (_, i) => clampZoom(i < zooms.length ? zooms[i] : DEFAULT_ZOOM)) };
  let out = `${HEADER}\n${META}${qtJSON(meta)}\n`;
  for (let i = 0; i < MAX_BUFFERS && i < buffers.length; i++) {
    if (!buffers[i].trim()) continue;
    out += `#-- buffer ${i}\n`;
    for (const line of buffers[i].split("\n")) out += (line.startsWith("#--") ? ESCAPE : "") + line + "\n";
  }
  return out;
}

/**
 * A set's text read: { ok, error, buffers (ten strings), zooms (ten), names (ten: each buffer's own name, "" for none),
 * current, meta (as read, every key) }.
 */
export function deserialise(text) {
  const load = { ok: false, error: "", buffers: new Array(MAX_BUFFERS).fill(""), zooms: new Array(MAX_BUFFERS).fill(DEFAULT_ZOOM), names: new Array(MAX_BUFFERS).fill(""), current: 0, meta: {} };
  let body = (text.startsWith(BOM) ? text.slice(1) : text).replace(/\r\n/g, "\n");
  if (body.endsWith("\n")) body = body.slice(0, -1);   // every section ends with one newline: the last buffer grows no line of its own
  let at = -1, found = false;   // a buffer marker, or the header as the first line: a set of empty buffers has only those
  const sections = Array.from({ length: MAX_BUFFERS }, () => null);
  const lines = body.split("\n");
  for (let n = 0; n < lines.length; n++) {
    const line = lines[n];
    if (line.startsWith(ESCAPE) && at >= 0) { sections[at].push(line.slice(ESCAPE.length)); continue; }
    const m = BUFFER.exec(line);
    if (m) {
      const i = parseInt(m[1], 10);
      at = i >= 0 && i < MAX_BUFFERS ? i : -1;
      if (at >= 0) { found = true; sections[at] ??= []; }
      continue;
    }
    if (at < 0) {
      const h = HEADER_ANY.exec(line);
      if (h) {
        if (parseInt(h[1], 10) > VERSION) {
          load.error = tr("it was made by a newer version of Sonic Pi (set format v%1, where this one reads up to v%2): update Sonic Pi to open it", h[1], VERSION);
          return load;
        }
        found ||= n === 0;
      }
      if (line.startsWith(META)) {
        let meta = null;
        try { meta = JSON.parse(line.slice(META.length)); } catch {}
        if (meta && typeof meta === "object" && !Array.isArray(meta)) {
          load.meta = meta;
          const c = toInt(meta.current, 0);
          load.current = c >= 0 && c < MAX_BUFFERS ? c : 0;
          const z = Array.isArray(meta.zooms) ? meta.zooms : [];
          for (let i = 0; i < MAX_BUFFERS && i < z.length; i++) load.zooms[i] = clampZoom(toInt(z[i], DEFAULT_ZOOM));
          // each buffer's name: a string, trimmed, at most NAME_MAX; anything else, none (as QJsonValue::toString)
          const n = Array.isArray(meta.names) ? meta.names : [];
          for (let i = 0; i < MAX_BUFFERS && i < n.length; i++) load.names[i] = typeof n[i] === "string" ? trimmed(n[i]).slice(0, NAME_MAX) : "";
        }
      }
      continue;
    }
    sections[at].push(line);
  }
  if (!found) { load.error = tr("not a Sonic Pi set file"); return load; }
  sections.forEach((s, i) => { if (s?.length) load.buffers[i] = s.join("\n"); });
  load.ok = true;
  return load;
}

/**
 * Whether a file holds a set rather than one buffer's code: its text starts with the header (of any version, so a
 * newer set is refused as a set rather than read as code), or its name ends .sonicpi. The one rule for every way a
 * file arrives, and native's (SetBundle::isSet).
 */
export function isSet(text, fileName = "") {
  if (/\.sonicpi$/i.test(fileName)) return true;
  let first = text.startsWith(BOM) ? text.slice(1) : text;
  const nl = first.indexOf("\n");
  if (nl >= 0) first = first.slice(0, nl);
  if (first.endsWith("\r")) first = first.slice(0, -1);
  return HEADER_ANY.test(first);
}
