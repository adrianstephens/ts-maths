---
name: bezier-variance-fragile
description: shapes are invariant in T (their this-gates name it), so code must not need bezier3<A> to pass as bezier3<B>; bezierPatch takes its row type as a parameter for that reason
metadata:
  type: project
---

`this:` gates naming T (bezier `bounds`/`closestParam`, spline `lengthTo`/`bounds`/`closestParam`) are compared contravariantly, and `spline(): polynomialOf<T>` is a conditional type, so bezier2/3 and the splines are invariant in T. tsc's variance measurement for them is order-dependent: `bezierPatch(rows: bezier<bezier<T>>)` taking `bezier3<bezier3<float2>>` once type-checked or not depending on unrelated changes (making spline's `piece` protected flipped it, 2026-12-05).

Resolved for patches by making the row type a parameter: `bezierPatch<T, R extends patchRow<R, T>>(rows: bezier<R & patchRow<R, T>>)` — R is inferred exactly, so no widening and no variance. Gated patch methods (`map`, `transform`) take their own row parameter `S`, never `bezierPatch<T, bezier<T>>`, which would need the variance again.

**Why:** an `out T` annotation was tried and is rejected by tsc because of those gates; rewriting the gates also hits polynomialOf and the base class's abstract gates.

**How to apply:** when a signature would need `X<A>` to pass as `X<B>` for a shape class, take the element type as an inferred type parameter instead.
