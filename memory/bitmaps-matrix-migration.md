---
name: bitmaps-matrix-migration
description: bitmaps now uses maths vector.ts instead of its own matrix.ts (done 2026-09-28); what maths gained for it
metadata:
  type: project
---
bitmaps (`/Volumes/DevSSD/dev/vscode-extensions/bitmaps`) has its own plain-object `webview/matrix.ts` (~360 call sites, mostly `src/scad/sdf.ts`, `evaluate.ts`, `adaptive.ts`). Goal: migrate it to `@isopodlabs/maths/vector`.

Done 2026-09-28: vector.ts slimmed to runtime deps linear+core; float2/3/4 set fields directly; fixed-size mat*vec as single-allocation formulas; added float3x3 transpose/adjoint/closed-form inverse, float3x4 inverse/to4x4, float3.rotateX/Y/Z/rotate/mirror, float4x4.perspective(focal,...), mat.flat(), linear.eigenSymmetric.

Also done 2026-09-28: fixed-size mats construct positionally (matClass base), matmul keeps the fixed class when columns match (typed via matmulResult), scale/add return `this`, approx_equal is norm-relative.

Step 3 done 2026-09-28: bitmaps migrated (see bitmaps/memory/maths-migration.md). Maths gained for it: `mulDir`, affine `det` (linear part), `mat.eq`, `./linear` export, a slerp fix (acos(|cos|)), and an in-place `eigenSymmetric` (a general-n version that allocated per rotation made bitmaps' mesher 40% slower).

**Why:** the user wants vector.ts light and fast enough to reuse in other projects.
**How to apply:** check hot-path perf with the benchmark before/after touching vector construction; see [[vector-perf-v8]].
