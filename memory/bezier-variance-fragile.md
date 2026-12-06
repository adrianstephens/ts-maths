---
name: bezier-variance-fragile
description: bezier3<bezier3<X>> passing as bezier<bezier<X>> (bezierPatch rows) type-checks only by tsc check order; the this-gates make shapes invariant
metadata:
  type: project
---

`bezierPatch(rows: bezier<bezier<T>>)` needs `bezier3<bezier3<float2>>` to be assignable to `bezier3<bezier<float2>>`, i.e. bezier3 covariant in T. It is not reliably: `this:` gates that name T (bezier `bounds`/`closestParam`, spline `lengthTo`/`bounds`/`closestParam`) are compared contravariantly, and `spline(): polynomialOf<T>` is a conditional type (invariant). Whether tsc accepts the nesting depends on the order it measures variance in: a standalone file doing it fails even at a commit whose tests pass, and making spline's `piece` protected (2026-12-05) flipped the tests to failing.

**Why:** a harmless-looking change to any class reachable from bezier2/3 (e.g. spline via `split()`) can break test-geometry.ts:57 with TS2345 "bezier3<bezier3<float2>> is not assignable to bezier<bezier<float2>>".

**How to apply:** if that error appears, it is this; don't chase the trigger. Root fixes considered: gates with their own type parameter (`bounds<V extends vops<V>>(this: {control: V[]})`) plus `out T`, but polynomialOf<T> and the base class's abstract gates also block covariance; or patch rows typed as one degree (`bezier<bezier2<T>> | bezier<bezier3<T>>`), which needs degree-preserving map/slice inside bezierPatch. Undecided — ask the user.
