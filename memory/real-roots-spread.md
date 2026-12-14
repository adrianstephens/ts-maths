---
name: real-roots-spread
description: realRoots of cubics/quartics with one huge root (tiny lead coefficient) — closed forms lost the small roots; fixed 2026-12-09 by polishing the largest root and deflating; h = 0 cubic branch fixed
metadata:
  type: project
---
**The failure.** `realRoots` strips leading coefficients only below an absolute 1e-9. A cubic or quartic whose top coefficients are small but above that, so that it has one huge root, lost its small roots in the closed forms:
- Cardano: h = g² − f³ cancels.
- Ferrari: the resolvent cubic's largest root (~1e-15 beside p ~ 1e5) rounded to 0, so u = q/√(8m) was infinite and realRoots returned ±Infinity.

Planar's arc–arc quartic, and `rationalBezier2.closestParam`, give exactly such polynomials for a sliver arc (w → 1). Crossings were missed, and closestParam came back 6e-6 off.

**Fix (2026-12-09), in polynomial.ts `normPolyRealRootsN`:**
- `cubicFormula` and `quarticFormula` are the old closed forms, moved out.
- Case 3 and case 4 take the formula's real root farthest from 0, polish it with Newton (up to 8 steps), and divide it out. The division works from the low coefficients when x^n ≥ |k0|, which is backward and stable for a big root, and from the high ones otherwise. The remainder goes to the stable quadratic, or to the now-stable cubic. A root the remainder repeats is not added twice.
- Ferrari's resolvent root is also polished (3 Newton steps), and u = 0 when m = 0.
- The cubic's h = 0 branch used to return ∛(−k0), which is right only for a triple root. It now gives the double root and the single one (2g/f − e and −g/f − e), or −e when f = 0.

**Not a fix:** stripping relatively. That would move the roots in [0, 1] by about 1e-6, far beyond planar's tol.

**Tests.** tests/test-poly.ts has "a quartic whose top coefficients are tiny keeps its roots" and "a cubic with one root huge beside the others, or a double root, has them all". The test runner (`npm test`) doesn't type-check (no node types), so run `npx ts-node -T tests/test-poly.ts`. Its "roots of big" test crashes in big-float rationalRoots (Infinity to BigInt). That predates this work and is unrelated.
