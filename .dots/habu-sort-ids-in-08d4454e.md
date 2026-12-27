---
title: "Sort ids in place in SORT:SORT!"
status: open
priority: 3
issue-type: task
created-at: "2026-12-27T09:36:27.460531+01:00"
---

Problem: Zen's engine keeps a heapsort of its own over cells (SORT-CELLS, src/engine.f), as SORT:SORT! takes scratch room as large as what it sorts, which a query's memory limit counts. Acceptance: SORT:SORT! sorts cells in place at no more comparisons than twice today's, and Zen's own goes. Depends: none. Claim: unassigned.
