# holospot, cut down

The part of [holospot](https://github.com/dmitrykurash/holospot) that draws the hologram on the home page's Plugin card
(`app/src/holo-bar.js`): the prism foil of holo.spot's card, seen from the front. holospot is by Dmitry Kurash, under the
MIT licence (`LICENSE`). This is version 0.1.0, commit `7ca9873f7834c4952df628fb26b85c78d9639c1d`.

What it draws is the same, to the pixel, as the whole kit draws. Files not named here are as they are there.

- Gone: the other six materials, 3D models, logos, paper, volumes, text, the card's back and edge, drawing over another
  scene, and depth of field. `src/holo.ts`, `src/geometry.ts`, `src/index.ts`, `src/shot.ts` and
  `engine/materials/registry.ts` have had what used them taken out, and `engine/render/dof.ts` is a stand-in.
- `src/data/params.json` has only each setting's id and default, and `src/data/looks.json` only the prism's looks.
- `engine/scene/ltcTables.ts` is new: two tables of three.js's, packed. They are Eric Heitz, Jonathan Dupuy, Stephen Hill
  and David Neubelt's (`LICENSE-ltc`). `engine/scene/uniforms.ts` reads them from there.
- `site/media/home/scratches.jpg` is rows 160 to 335 of `assets/bumps/scratches.jpg`, cut without recompressing: the rows
  the bar shows.

`scripts/build-app.mjs` takes the comments out of the shaders as it bundles them.
