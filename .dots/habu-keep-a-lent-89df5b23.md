---
title: "Keep a lent region's side bytes in its block"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.252390+01:00"
---

Problem: src/lib/sparql/region.f gives each open region a partly filled block, and each lent level a side block (SIDE-ROOM :136, BUMP-SIDE :156, SUB-REGION :245, END-REGION :257) at 4.5 times the bytes its record needs, so nests of unions and OPTIONALs map one chunk more than their bytes need where a chunk end falls near (a 40-level union nest after 41 branches: 327,680 to 393,216 bytes). Acceptance: a lent level's side bytes live in the lent block or in one side stack nested regions share; the emit-test heavy families' peaks no higher, the 40-level nest back to 327,680; statements unchanged. Depends: none.
