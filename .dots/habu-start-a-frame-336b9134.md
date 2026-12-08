---
title: "Start a frame's leaf stack without a whole block"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:38:27.501681+01:00"
---

Problem: GROUP-FRAME's REGION-IN (src/lib/sparql/emit-item.f:271) opens the leaves' own stack with NEW-REGION, which takes a whole CHUNK-BYTES block (src/lib/sparql/region.f:238) however little the leaves need, and emit-test.f's framed union k=505 maps +64 KiB for it. Acceptance: the leaves' stack takes a block only as large as they need, or the outermost frame keeps no stack of its own; framed union 505's peak no higher than master's at bc1a7dd7; statements unchanged. Depends: none.
