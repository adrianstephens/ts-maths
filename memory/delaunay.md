---
name: delaunay
description: delaunay.ts (re-exported from geometry) — sweep-hull Delaunay with exact orientations via a 2^22 grid; why; test; speed
metadata:
  type: project
---
`delaunay(coords)` (src/delaunay.ts, exported through geometry.ts, 2026-11-27): sweep-hull + flips, half-edge arrays, anticlockwise (y up) triangles, hull. Points are snapped to a 2^22 grid over their extent so `cross` is exact in doubles (2*23+1 bits): collinear runs (sampled straight outline edges) never make slivers or wrong hull walks; points within a step are one (the later is left out). inCircle stays in doubles: rounding only picks between cocircular points.
Written for binary_fonts' glyphStrokes (Voronoi = circumcentres). The bitmaps extension's scad code has its own convexHull2 (monotone chain) and ear-clipping face triangulation — different jobs (faces need their edges kept: a constrained triangulation would be needed to replace ear clipping); convexHull2 could move here.
Test: tests/test-delaunay.ts (random, grid, circle + duplicates, sampled outlines; validity, tiling, empty circles within grid steps). 2k points 3 ms, 200k 150 ms.
