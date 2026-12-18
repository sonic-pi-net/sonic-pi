# The site's icons

Each `<name>.svg` is the inside of a 24 by 24 svg, drawn with a 2px stroke, square ends and mitred joins.
`<name>.solid.svg` is the same icon filled, shown as a side list's row is hovered.
`scripts/lib/site/icons.mjs` takes a drawing here before the app's (`app/src/icons.js`) and before Tabler's of the same name.

## Where they come from

These are redrawn from [Tabler Icons](https://tabler.io/icons) (`@tabler/icons`, MIT License, Copyright (c) 2020-2026 Paweł Kuna;
the licence text is in `app/gui/widgets/Tabler-Icons-License.md`). Each keeps the name, the subject and the grid of the
Tabler icon it replaces, and is drawn again in the shape of the site's boxes: straight lines, and the top right and bottom
left corners cut.

The drawings here are part of Sonic Pi and under the AGPL-3.0-or-later, as the rest of `app/web/` is (`LICENSE.md`).
Tabler's originals stay under the MIT License.

The heart is Tabler's own, with its curves (and the small heart on `user-heart`): a heart cut to straight edges stopped reading as one.

Two have no Tabler original: `fx-dial` (the tutorial's Studio FX chapter) and the Debug pane's dial, which is in the app's
page (`app/src/index.html`).

Icons with no drawing here, and the brand marks, are Tabler's own, unchanged.
