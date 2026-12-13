---
title: "Count linear values only above the step's cut"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:04:05.237742+01:00"
---

Problem: LIN-DELTA (src/core/checker.f:10067), 1.36% of tenderd's instructions, counts linear values over both full rows, though the cells at and below STEP-LINEAGE's cut (:10882) are the same nodes counted at the same moment; the cut already lives in CHECKER-STEP-UNJ. Measured on Zen, tender, tenderd loads, master 0fc87715 (/tmp/jb-real3/out). Acceptance: the count covers only the cells above the cut, exactly as before; instructions fall by about that share; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
