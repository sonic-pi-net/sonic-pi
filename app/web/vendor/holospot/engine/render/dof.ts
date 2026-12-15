// Depth of field, which this copy does not have: what pipeline.ts asks of it, never reached, as holo.ts gives it no
// depth of field to draw (`dof: null`).
import type * as THREE from "three";

export type DofFrame = never;
export type DofInfo = never;
export class Dof {
  readonly info: DofInfo | null = null;
  readonly target: THREE.WebGLRenderTarget | null = null;
  readonly materials: THREE.ShaderMaterial[] = [];
  readonly memoryMB = 0;
  constructor() { throw new Error("holospot: this copy has no depth of field"); }
  allocate(_w: number, _h: number): void {}
  release(): void {}
  plan(_w: number, _h: number, _samples: unknown): never[] { return []; }
  render(..._: unknown[]): void {}
  dispose(): void {}
}
