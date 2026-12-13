---
title: "Save a buffer structure's constructor record as a run of cells"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:04:30.716258+01:00"
---

Problem: src/core/structure-make.f:18-24 gives a BUFFER field one n per cell, so -make/-unmake records of buffer structures hold one PUSH node per cell (80 B, 6 of 9 fields zero) and one PARAM node per hidden slot, each copying the structure's name: walk-make (tender/tenderd/archive.f:161) is 260 KB for 1048 cells; walk-unmake repeats its row chains but its row-variable numbering (row0 vs row2) stops E-INTERN sharing them; the 28 records with 64+ cell rows take 1.27 MB, 15.9% of tenderd's USIGS (/tmp/jb-real3/out). Acceptance: a run of like cells saved as one node with a count, and row variables numbered canonically so equal rows intern once; the records shrink accordingly; the saved format changes by hard cutover; warm equals cold; every verdict and message unchanged on the 9351 checker programs; the nine suites pass. Depends: none.
