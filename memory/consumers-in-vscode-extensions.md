---
name: consumers-in-vscode-extensions
description: maths/planar exports are used across all of vscode-extensions (modules, bitmaps, ...); search them all before removing or renaming one
metadata:
  type: project
---

Exports of maths and planar are consumed by several projects under `/Volumes/DevSSD/dev/vscode-extensions/`, not just bitmaps: `modules/webview/Network.ts` uses `distanceToPoint`, used `shapeSlice` and `extent()`.

**Why:** removing `shapeSlice` (2026-12) broke the modules extension because only bitmaps was searched.

**How to apply:** before removing or renaming any export, `grep -r` the whole of vscode-extensions (excluding node_modules), not one extension. Don't commit there; it holds the user's WIP.
