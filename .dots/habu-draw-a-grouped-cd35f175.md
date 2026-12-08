---
title: Draw a grouped or sorted volatile call per EXISTS
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:47:24.319453+01:00"
---

Problem: in a sub-select inside an EXISTS, ORDER BY RAND() and GROUP BY (RAND() AS ?r) draw once for the whole statement, since nothing in that SELECT reads the enclosing row, and so does an EXISTS with a volatile call inside a GROUP BY key or an aggregate's argument, such as SUM(IF(EXISTS { ... FILTER(RAND() < 0.5) }, 1, 0)); SAMPLE(RAND()) draws again only by the plan PostgreSQL happens to take. Acceptance: each draws again for each enclosing solution, by the condition a volatile FILTER in an EXISTS already reads the enclosing row with; statements without a volatile call unchanged; held by a test beside sparql-test's volatile ones. Depends: d891e868.
