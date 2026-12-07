// SPDX-License-Identifier: AGPL-3.0-or-later
// The AGPL's full text on the built License page (build-info.mjs). The AGPL asks that everyone given the program is
// given the licence too. The page carries it rather than linking to a separate file, because the plugin's web view
// opens no new window and follows no link off the page (app/plugin/lockdown): a section of the page, reached by an
// in-page link, works the same in the web app and the plugin, offline.

/** The id of the section that holds the text: LICENSE.md's links to COPYING become links to it. */
export const AGPL_ANCHOR = "agpl";

const escape = (s) => s.replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;");

/** Returns the License page's html with COPYING's text added at the end, and its links to COPYING pointed there. */
export function withAgplText(html, copying) {
  const linked = html.replaceAll('<a href="COPYING"', `<a href="#${AGPL_ANCHOR}"`);
  return `${linked}<h2 id="${AGPL_ANCHOR}">GNU Affero General Public License</h2>\n<pre>${escape(copying.trimEnd())}</pre>\n`;
}
