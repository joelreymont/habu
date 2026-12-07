---
title: Number a sorted slice by its keys
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:38:25.873911+01:00"
---

Problem: src/lib/sparql/emit.f PLACED numbers the rows of the sorted, sliced derived table with row_number() OVER (), and PostgreSQL leaves the order a window without ORDER BY reads its rows unspecified, so a document's order rests on the executor reading the subquery as sorted. Acceptance: the numbering is ordered by the slice's keys (the derived table carries them as columns, so EXPLAIN shows PostgreSQL adds no sort for it); documents and peaks unchanged. Depends: cc63bdc0.
