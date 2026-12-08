---
title: "Count a joined sub-SELECT's columns in its level"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.139455+01:00"
---

Problem: LEVEL-KB (src/lib/sparql/emit-plan.f) counts a level's tables but not the columns of a joined sub-SELECT, about 0.9 KB per table and column of PostgreSQL's planning memory, so nested sub-SELECTs of 3x62 to 3x64 (66,235-70,821 KB) and 4x50 (65,815 KB) are accepted and plan over the 64 MB SEARCH-BUDGET. Acceptance: no accepted statement plans over 64 MB in those shapes; the window of every Zen corpus statement unchanged. Depends: none.
