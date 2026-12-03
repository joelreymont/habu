---
title: "Write a union group's deferred tables"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:42:10.629193+01:00"
---

Problem: since 9c623e23 a UNION of plain groups joined as one table (not by arms, not grouped per branch) writes an empty table for a source union inside a group (src/lib/sparql/emit-union.f:213-226 PART-READ? defers it; emit-fold.f:524-529 UNION-STEP joins UNION-CHILD's text by TABLE-STEP without writing it): SQL 'FROM  AS t1', 42601 at src/lib/sparql-test.f asserts 1961, 1965, 1969, 3975, 6886. Acceptance: bin/hb --load test/db/pg-cluster.f -- src/lib/sparql-test.f rc 0; an emit-test.f case of that union holds no 'FROM  AS'. Depends: none.
