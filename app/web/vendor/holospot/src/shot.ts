// The shot: holo.spot's framing and tilt for a look, in your scene's units.
//
// A shipped look is more than its material values: the site also poses the object and places the camera. These two
// helpers reproduce that, for callers who want the picture holo.spot opens with rather than their own composition.
import * as THREE from "three";
import type { Pose } from "./settings.ts";

/** The tilt holo.spot rests a look at, as a rotation for your object: `mesh.rotation.copy(shotRotation(obj.pose))`. */
export function shotRotation(pose: Pose): THREE.Euler {
  const d = Math.PI / 180;
  return new THREE.Euler(pose.rx * d, (pose.ry + (pose.flip ? 180 : 0)) * d, pose.rz * d, "XYZ");
}
