---
title: "Find a hit among a step's linear taints without scanning them all"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T01:18:25.169424+01:00"
---

Problem: LIN-TAINT-HIT? (src/core/checker.f near :10457) walks every entry of the step's taint list, running LIN-TYPE-COUNT and T-RES (which compresses) on each entry's chain, and runs twice per level of a stored value nested n levels over type variables (/tmp/jerry-bugs/okeyB/vs*.f), while LIN-TAINT-CELL (near :11653) adds one entry per level, so the check is quadratic in n on master; with dot habu-check-a-stored-dd1c8c59's walks made linear (unlanded stack uuzxzvqr, vxzpmzsr, mypkwkzk, rnwozqyx) the reproducer still grows 7.8x from n = 80 to 320 above its n = 0 base (709.5 / 734.7 / 803.6M) from this scan alone. Acceptance: a design (adversarial review before any build) under which a hit is found without walking every entry at each check, every verdict and message unchanged on the 9351 programs, the reproducer's taint work flat per level, and the Zen load not rising. Depends: none.
