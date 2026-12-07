---
title: Bound a nest of unions by its variables
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:02:04.248505+01:00"
blocks:
  - habu-keep-a-250-84e45ced
  - habu-write-an-unbound-e9c8da2b
  - habu-flatten-a-union-f94586d4
---

Problem: a union level holds its branches after its table is written (src/lib/sparql/emit-fold.f GROUP-UNION-STEP, KEEP-BRANCHES), every column's text until the compile ends (emit-binding.f) and a NULL list of its own (emit-table.f), so memory grows with levels times variables, where the 512 reads bound only their sum, and src/lib/sparql/syntax.f promises at most 1 MiB for a query of at most 16,384 characters: `FILTER(?A!=5){}UNION{` 120 times around 200 variables (3,706 characters) maps 15.5 MiB. Acceptance: a level keeps only its own relation once its table is written; such nests and their neighbours compile in at most 1 MiB or are never built; statements unchanged; a heavy family in emit-test.f holds each shape. Depends: 84e45ced, e9c8da2b, f94586d4.
