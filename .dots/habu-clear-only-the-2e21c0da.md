---
title: Clear only the variable cells a check wrote
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T10:42:31.841239+01:00"
---

Problem: ARENA-CELLS-ZERO (src/core/arena-pages.f:68) is 1.90% of the Zen load: 3.31M calls read 31.5M cells, of which 4.6% were non-zero; TV-CLEAR-FROM (src/core/checker.f near :9705) sweeps 12 arrays (5.8% non-zero) and SG-ROWS-RESET (near :13503), CHECK-RESET and FRESH-CLAIM found none non-zero. Measured on the Zen load, master dde1a38f (/tmp/jb-real6m/out). Acceptance: each reset clears only the cells written since the last clear (for example up to a high-water mark the writers raise), with every later read seeing zero as now; the Zen load's instructions fall by about that share; output and the 9351 programs unchanged; warm equals cold; the nine suites pass. Depends: none.
