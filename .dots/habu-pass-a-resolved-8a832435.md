---
title: Pass a resolved type to the words that resolve it again
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T03:32:02.065426+01:00"
---

Problem: on the Zen load (master 8877a2c2, /tmp/jb-prof28/out) 38% of T-RES's 12.28M calls repeat the previous call's argument, by caller: LIN-FREE? 82%, LOGICAL-KNOWN? 61%, CALL-RUNS 51%, U-TYPE 48% (src/core/checker.f). Acceptance: each takes the type its caller already resolved where no bind lies between; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
