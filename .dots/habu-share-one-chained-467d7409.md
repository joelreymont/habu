---
title: "Share one chained hash table for the checker's memos"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T21:58:53.810378+01:00"
---

Problem: CAST-SEEN, MEMBERS and STORED-HITS (src/core/checker.f) each hand-copy the same chained hash table (entry i's head is bucket i, links are entry+1, ARENA-ENTRIES-ENSURE doubling, rehash on growth), as the spelling tables did before they were merged. Acceptance: one table mechanism serves the three (instances with their own entry width), with the Zen load's instructions not rising (/tmp/jb-real6/run.sh zen) and every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
