// SPDX-License-Identifier: AGPL-3.0-or-later
// The site's structured data (scripts/lib/site/structured-data.mjs)
import test from "node:test";
import assert from "node:assert/strict";
import { appData, pluginData, structuredDataTag } from "../../scripts/lib/site/structured-data.mjs";

const about = { origin: "https://example.org/", description: "About it", image: "https://example.org/card.png", version: "7.8.9" };
const app = appData(about);
const plugin = pluginData({ ...about, path: "plugin.html", price: 45, macos: "14.4", windows: ["10", "11"], features: ["MIDI in", "MIDI out"], screenshot: "site/shot.webp" });
const [org, software] = [0, 1].map((i) => (data) => data["@graph"][i]);

test("the plugin's facts are the ones given", () => {
  const p = software(plugin);
  assert.deepEqual(p.offers, { "@type": "Offer", price: "45", priceCurrency: "USD", url: "https://example.org/plugin.html" });
  assert.equal(p.softwareVersion, "7.8.9");
  assert.equal(p.operatingSystem, "macOS 14.4 or later, Windows 10 or 11");
  assert.deepEqual(p.featureList, ["MIDI in", "MIDI out"]);
  assert.equal(p.screenshot, "https://example.org/site/shot.webp");
});

test("the app and the plugin are two products by one organization", () => {
  assert.equal(software(app).offers.price, "0");
  assert.notEqual(software(app)["@id"], software(plugin)["@id"]);
  assert.deepEqual(org(app), org(plugin));
  for (const data of [app, plugin]) assert.equal(software(data).author["@id"], org(data)["@id"]);
});

test("nothing in the data can close its <script>", () => {
  const tag = structuredDataTag({ name: "</script><b>" });
  assert.equal(tag.split("</script>").length, 2);
  assert.equal(JSON.parse(tag.slice(tag.indexOf(">") + 1, -"</script>".length)).name, "</script><b>");
});
