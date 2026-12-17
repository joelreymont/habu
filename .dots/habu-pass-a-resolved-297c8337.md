---
title: Pass a resolved row to the words that resolve it again
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T03:32:02.051213+01:00"
---

Problem: on the Zen load (master 8877a2c2, /tmp/jb-prof28/out) 20% of R-RES's 29.37M calls repeat the previous call's argument, by caller: NZ-CELL 100%, WAIT-NODE 99%, E-RES 94%, OCC-WALK* 91%, R-UNSTALE 90%, VALUE-REST 55%, LIN-DELTA-ABOVE 50% (src/core/checker.f). Acceptance: each of these takes the row its caller already resolved where no bind lies between; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
