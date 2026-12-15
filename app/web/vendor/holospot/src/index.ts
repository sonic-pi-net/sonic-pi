// holospot: the holographic materials of holo.spot for your own three.js scenes.
//
//   import * as THREE from "three";
//   import { Holo } from "holospot";
//
//   const holo = new Holo(renderer);
//   scene.add(holo.card({ settings }));
//   renderer.setAnimationLoop(() => holo.render(scene, camera));
//
export { Holo, HoloObject } from "./holo.ts";
export type { ApplyOptions, CardOptions, Compose, HoloOptions, Quality, RenderOptions } from "./holo.ts";
export { shotRotation } from "./shot.ts";
