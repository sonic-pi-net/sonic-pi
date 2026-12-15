// Material registry (spec §6.2 WP-G): MaterialId → MaterialDef of the three materials (§3), imported by their
// contract paths (§6.4 WP-C/WP-D). The registry is the only place that knows the full set; the app looks every
// material up here by the scene panel's `material` value.
import type { MaterialDef, MaterialId } from "../types.ts";
import { prism } from "./prism.ts";

/** Every material: here only the one this copy keeps. */
export const MATERIALS: Readonly<Partial<Record<MaterialId, MaterialDef>> & { prism: MaterialDef }> = { prism };

/** The MaterialDef of an id, or of the default material (`prism`) for anything unknown. */
export function materialOf(id: string): MaterialDef {
  return MATERIALS[id as MaterialId] ?? MATERIALS.prism;
}
