// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// The 3D the hologram is drawn with (holo-bar.js): holospot's card (vendor/holospot), its settings, and what it needs of
// three.js. A file of its own so that the app loads it only when a hologram is about to be on show (build-app.mjs chunks/).
export { Holo, shotRotation } from "../../vendor/holospot/src/index.ts";
export { default as PRESET } from "../../vendor/holospot/card-prism.json";
export { PerspectiveCamera, Scene, Vector3, WebGLRenderer } from "three";
