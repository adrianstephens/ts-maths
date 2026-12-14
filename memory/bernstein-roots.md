---
name: bernstein-roots
description: bernstein() + unitIntervalRoots() in polynomial.ts (2026-12-12) for roots in [0, 1]; Sturm realRoots hang fixed same day (plus a residual/sign check); what is still wrong with Sturm; measurements; where planar uses it
metadata:
  type: project
---
**Added 2026-12-12** (user's call: "belongs in maths/polynomial"): `bernstein(p)` gives Bernstein coefficients on [0, 1], and `unitIntervalRoots(p)` gives the sorted roots in [0, 1]. It halves the coefficients by de Casteljau until each piece has at most one sign change, then runs bracketed Newton on the piece's own coefficients. Halving stops at depth 50, where a root is reported (this covers double roots). It needs no special care for a tiny leading coefficient. Tests are in tests/test-poly.ts ("Bernstein coefficients bound…").

**Why: Sturm `realRoots` at degree ≥ 5 had problems:**
- **Hang (fixed 2026-12-12).** `while (count > 1)` halved forever between adjacent floats. Rounding in the Sturm sequence had counted 2 roots near a complex pair close to the axis (planar's fold polynomial of random cubic #1693; seed 7, 1000-box, d = 10).
  - Both the N and T versions now stop when the midpoint is no longer strictly between the ends, and report one root there.
  - The N path also keeps a polished root only if p changes sign across its interval, or |p(x)| ≤ 4n·ε·Σ|cᵢ||x|ⁱ. Without that check the hang case gave 2 false roots.
  - Checked by building the previous polynomial.ts in the scratchpad: old and new agree exactly on 5999 fold polynomials and on double-root products. Only the hanging case changed.
  - The test is "Sturm isolation ends where halving cannot split a cluster…".
- **Still open:**
  - It misses roots on ill-conditioned polynomials. One case gave 4 roots, unsorted, where exact arithmetic found 6 (Halley leaves its interval).
  - Double roots are poor: (t−.2)²(t−.4)²(t−.6)² gives only 0.6 twice. This predates the work.
  - Roots that rounding leaves ill-conditioned are about 2e-6 off in both Sturm and Bernstein, so neither is wrong there.
- **Pre-existing test-runner failures**, unrelated: `npm test` needs TS_NODE_TRANSPILE_ONLY=1 (no node types). test-factors/test-prime (../src imports can't find ./core.js), test-vec (e.mul) and test-poly's "roots of big" fail.

**Speed.** planar's degree-12 fold polynomials: Sturm took ~20 µs; Bernstein takes ~0.6–2 µs on glyph cubics, with a median of 1 µs and 125 µs worst on random cubics. On degree ≤ 2 it is slightly faster than the closed forms.

**planar** (boolean.ts `within01`) uses it in foldsOf and rationalTurns. lineBezier and the arc–arc quartic keep `realRoots`: they accept roots slightly outside [0, 1] within a slack, and they are closed forms anyway.
