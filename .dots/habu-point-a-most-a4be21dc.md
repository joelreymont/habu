---
title: Point a MOST rejection at the read past it
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:40:26.236500+01:00"
---

Problem: SELECT * over 510 objects of a predicate no source holds (TEST-MOST's OBJECT-LINES, src/lib/sparql/emit-test.f, store many) is rejected 'expected at most 512 patterns, sources they match and variables' at 1:1, the query's start, though 1 read and 511 names make exactly 512; 511 and 512 objects point at ?m510. Acceptance: the cause found and fixed; past MOST the rejection points at the read that crosses it for every count, 510 included, pinned by a case. Depends: none.
