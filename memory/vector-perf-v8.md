---
name: vector-perf-v8
description: V8 performance traps found in vector.ts (Object.assign construction, chained helper allocations, factory-wrapper call depth)
metadata:
  type: project
---
Measured 2026-09-28 with 5M-iteration loops:
- Building a vector via `new C({x,y,z})` + `Object.assign` was ~16x slower than a constructor setting fields.
- mat*vec written as nested helpers of chained `scale().add()` was ~4x slower than one `float3(...)` built from scalar products (allocation elimination fails once inlining gives up), even for plain objects.
- Methods calling the `float3(...)` factory were ~2.5x slower than `new _float3(...)` directly (5x the scavenges: allocation elimination fails). Inlining is identical either way. It depends on how the factory binding is declared: `const`/`var`/function declaration/`let f = ...` are slow; `let f; f = ...` is fast (V8 const-tracking-let quirk; too fragile to rely on). Object.create and plain constructor functions are no better. It is NOT the CJS `exports` lookup. Callers using the factory in their own loops are fine; only calls from inside the vector methods matter.
- Benchmark one variant per process (`assistant/bench-float3-ops.js <op>`): variants sharing a closure pollute type feedback and give misleading numbers.

**Why:** these made maths vectors unusable in hot SDF loops.
**How to apply:** keep fixed-size ops as single-allocation formulas; benchmark ESM, one variant per process. Related: [[bitmaps-matrix-migration]].
