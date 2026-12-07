---
title: Reject a compile past 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:02:04.248505+01:00"
---

Problem: src/lib/sparql/syntax.f promises that a query of at most 16,384 characters compiles in at most 1 MiB, but the compiler keeps the promise by counts of single constructs, each sized alone, so a query near several of them, or one that repeats what none counts, maps more: `FILTER(?A!=5){}UNION{` 120 times around 200 variables (3,706 characters) 6 to 15 MiB, a UNION of 1,402 branches beside a VALUES of 480 variables 1,458,176 bytes, 84 UNIONs side by side over a VALUES of 250 variables 3,473,408. Acceptance: a compile never maps more than 1 MiB, whatever the query: src/lib/arena.f checks a limit before it maps, and a compile that would pass it is rejected at the part of the query being compiled, its output as it was; no count of choices, items or branches stands for that bound; no query whose compile maps at most 1 MiB is rejected for memory; accepted statements unchanged. Depends: none.
