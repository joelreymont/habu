---
title: "Read a SELECT's names and cells once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.343509+01:00"
---

Problem: ONE-NAME? (src/lib/sparql/syntax.f:892) compares names through NODE-NAME (4.6-6.5 PART@ calls per distinct); QUERY-INFO (syntax.f:662) is read by every QUERY-AGGREGATES/NAMES/VALUES@ call (5-23 per distinct); VALUES cells are read again by ROW-CELL from UNDEF-AT?, COLUMN-KEYS, ALL-CELLS? and +DATA-CELLS (emit-binding; q953 8 per distinct) and by EACH-CELL (emit-item, 2.0) (/home/joel/carl-briefs/zen-load/prd-table.txt). Acceptance: each read once per compile where its answer cannot change; statements identical; compile instructions not up. Depends: none. Claim: unassigned.
