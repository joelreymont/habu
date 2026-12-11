---
title: "Close a level's head before its fences"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T06:14:25.841119+01:00"
---

Problem: a level past WIDEST-WINDOW (src/lib/sparql/emit-plan.f:1451) writes its first 8 scans as the head and later scans in CROSS JOIN LATERAL (... OFFSET 0) fences of FENCE-TABLES (emit-fold.f OPEN-FENCE, CLOSE-FENCE). Each head scan is an inlined sparql_fact_rows subquery PostgreSQL pulls up, and each pull-up copies every lateral fence (prepjointree.c:2537 replace_vars_in_jointree, :2977 pullup_replace_vars_subquery): 8 x 41 copies of about 60 KB at star-169, 32.3 MB of its 117.8 MB plan (hunt pscan, spark /tmp/carl-pscan). Hand form: the head closed into one OFFSET 0 derived table the fences read, star-169 117,765 -> 85,469 KB, star-64 40,473 -> 33,527. The comment at emit-plan.f:1452 (a star of 254 plans in 11 MB) does not hold for this store. Acceptance: copies no longer grow with head scans x fences: each fence is copied once, by the head's own pull-up (the head stays unfenced so tests outside it reach its scans), so star-169 by EXPLAIN (MEMORY) on a copy of carl_load36 with quad_shown dropped plans in master's figure less 7/8 of the fence copies (spark: 121,522 -> at most 93,400 KB); no HEAVY-FAMILY accepted size down; no corpus statement reads more rows or answers differently, within the reference time plus a tenth. Depends: none.
