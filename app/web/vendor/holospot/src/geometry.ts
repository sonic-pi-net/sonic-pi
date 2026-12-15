import type * as THREE from "three";

export interface Prepared {
  /** Positions in metres, centred on the object's bounding-box centre; normal, uv, tangent; indexed. */
  geometry: THREE.BufferGeometry;
  /** The object's bounding-box centre in the source object's own frame, and its largest side there. */
  centerLocal: THREE.Vector3;
  sizeLocal: number;
  /** Half extents and bounding radius of the prepared geometry [m]. */
  halfM: THREE.Vector3;
  radiusM: number;
  /** The surface coordinate's span [mm]: p = uv · domainMm. */
  domainMm: { x: number; y: number };
  mapping: string;
  doubleSided: boolean;
  triangles: number;
  note: string | null;
}

/** The source meshes under `root` (what the kit hides while it draws the holographic version). */
export function meshesOf(root: THREE.Object3D): THREE.Mesh[] {
  const out: THREE.Mesh[] = [];
  root.traverse((o) => { if ((o as THREE.Mesh).isMesh) out.push(o as THREE.Mesh); });
  return out;
}
