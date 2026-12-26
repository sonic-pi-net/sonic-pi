// SPDX-License-Identifier: AGPL-3.0-or-later
// Structured data (schema.org, as JSON-LD): the facts of the free app and of the plugin, in the form a search engine
// or an assistant reads, on Home and on the plugin's page. The two are separate SoftwareApplications by one
// Organization. build-site.mjs gives the same values to the pages, so the data says what a visitor sees.

const software = ({ origin, path, price, ...facts }) => ({
  "@context": "https://schema.org",
  "@graph": [
    { "@type": "Organization", "@id": `${origin}#organization`, name: "Sonic Pi", url: origin, logo: `${origin}data/icon-256.png` },
    { "@type": "SoftwareApplication", "@id": `${origin}${path}#software`, applicationCategory: "MultimediaApplication", url: origin + path, ...facts,
      offers: { "@type": "Offer", price: String(price), priceCurrency: "USD", url: origin + path },
      author: { "@id": `${origin}#organization` } },
  ],
});

export const appData = ({ origin, description, image, version }) => software({
  origin, path: "", price: 0, name: "Sonic Pi", description, image, softwareVersion: version, operatingSystem: "Windows, macOS, Linux",
});

/** `price` in US dollars; `macos` the oldest it runs on, `windows` every version it runs on; `screenshot` a path on the site. */
export const pluginData = ({ origin, path, description, image, version, price, macos, windows, features, screenshot }) => software({
  origin, path, price, name: "Sonic Pi Plugin", description, image, softwareVersion: version,
  operatingSystem: `macOS ${macos} or later, Windows ${windows.join(" or ")}`, featureList: features, screenshot: origin + screenshot,
});

export const structuredDataTag = (data) => `<script type="application/ld+json">${JSON.stringify(data).replace(/</g, "\\u003c")}</script>`;
