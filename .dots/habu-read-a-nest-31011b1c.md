---
title: "Read a nest's FILTERs once per level"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:42:16.747339+01:00"
---

Problem: NAME-SUBSTITUTED (src/lib/sparql/emit-fold.f) scans r's FILTER reads with +FILTER-READS, and +NODE-READS (src/lib/sparql/emit-reads.f ~127) descends into every EXISTS group below, so a nest of k EXISTS levels that each name a merge walks every deeper level again at each level: 8.5k^2 node visits, compile quadratic in k (np4a's reproducer: each level FILTER EXISTS { OPTIONAL { ?o0 t:20 ?x } FILTER(?x != 5) ... }, k = 21, 42, 63; /home/joel/carl-briefs/zen-load/np4a-report.txt). Acceptance: that nest's compile instructions linear in k; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
