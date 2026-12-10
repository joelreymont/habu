---
title: Cut the search of spares that do not fit
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:54:36.153630+01:00"
---

Problem: REUSE-ALLOC (src/lib/sparql/region.f) searches the spare list for each lasting request its fill block does not serve; LEAST-FIT walks every spare, a call each, also when none fits, and TAKE-FIT compares its `large` case by calls even where the size has decided. Acceptance: the allocation decisions, SQL and peaks stay the same; a request no spare serves does not cost a walk of every spare, or the walk's share of each corpus case is measured and below 1 in 1,000; no corpus case slower. Depends: none.
