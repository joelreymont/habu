---
title: Share one 3-vector dot product
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T17:32:13.984865+01:00"
---

Problem: src/lib/bspline.f, src/lib/triangle.f and src/lib/browser/studio.f:42 each define a private DOT over three floats; Habu has no public 3-vector dot (trifold-report.md, maki .jj-ws.noindex/tim/.out/lane). Acceptance: one public word in the package that owns 3-vector arithmetic, used by all three, each private DOT deleted, their tests passing. Depends: none. Claim: unassigned.
