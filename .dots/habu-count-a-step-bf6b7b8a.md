---
title: "Count a step's linear change without walking whole rows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T10:42:45.748241+01:00"
---

Problem: LIN-DELTA (src/core/checker.f near :10111) counts the linear values in all four rows (DCUR, pre, RCUR, rpre) for the six return-stack words (near :11219-11292), XPORT-APPLY (near :27660), LOC-BIND-GROUPS (near :28090) and RSEXEC (near :29534), so on a deep stack each such step costs time proportional to depth (a run of literals at depth 128 spends 32.09M instructions, 29.60M once LIN-DELTA counts above the merge; /tmp/jb-rowsb). Counting above two ROW-COMMON merges instead adds about 15M instructions on the Zen load, whose rows are about 4 nodes, so that rewrite was not landed. Acceptance: LIN-DELTA's cost does not grow with stack depth and the Zen load's instructions do not rise (/tmp/jb-real6/run.sh zen); every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
