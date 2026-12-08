---
title: "Check DISTRIBUTE's count of an inlined lone scan"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.176503+01:00"
---

Problem: DISTRIBUTE (src/lib/sparql/emit-arms.f) counts an inlined CTE of a lone scan as one table even where that scan's FROM has lookup LEFT JOINs, found by reading only; if so the level's table count, and so its join window, is too low. Acceptance: a reproducer shows the count for a lone scan with lookup joins and the window it gives, and either the count includes the joins or the dot closes with the statement showing it does. Depends: none.
