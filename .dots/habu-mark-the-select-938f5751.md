---
title: "Mark the SELECT's names once per query node"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.927296+01:00"
---

Problem: the select level's names are kept with the lower marks, in two records (src/lib/sparql/emit-reads.f KEEP-LOWER ~:597, LOWER-NEEDED ~:632) that any walk replaces; after a nest of child groups (an OPTIONAL in an OPTIONAL), a sub-SELECT or an EXISTS, a fold finds both ended and walks from level 0, reading the names again through +NAMES-READ (~:535). By reading, star60 plus one sub-SELECT reads them twice (/home/joel/carl-briefs/zen-load/rwrv-report.txt F1). Acceptance: the select level's names marked once per query node and the marks copied, as LOWER-MARKS does; statements identical. Depends: none.
