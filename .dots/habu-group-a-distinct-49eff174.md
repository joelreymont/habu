---
title: Group a DISTINCT over a grouped sub-select once
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.080266+01:00"
---

Problem: SELECT DISTINCT ?x ?c over a sub-select grouped by ?x that projects ?x and its aggregate ?c groups the rows a second time (src/lib/sparql/emit.f DISTINCT-SQL), though the sub-select's groups are already distinct on ?x; written without the second grouping (form U) it ran 31-33 ms against 49.5-51.7 ms backend CPU on 100,000 subjects. Acceptance: a DISTINCT whose projection holds every grouping key of the one grouped sub-select it reads writes no second grouping; answers unchanged; other statements byte-identical. Depends: none.
