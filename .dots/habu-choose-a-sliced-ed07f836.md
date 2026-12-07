---
title: "Choose a sliced group's sort by its data"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:38:25.852288+01:00"
---

Problem: src/lib/sparql/emit-aggregate.f KEYS-GROUPED? numbers sliced groups by a window whenever ORDER BY's keys lead the grouping columns, which sorts every solution or group where hashing and a top-N heap may cost less; the query text does not give the compiler the counts that decide it. Backend CPU ranked against top-N on 100,000 subjects: GROUP BY ?y ?x ORDER BY ?y ?x LIMIT 10 with 100 values of ?y, 166-170 ms against 111-118; a DISTINCT over a grouped sub-select ordered by its count, 247 against 111; SELECT DISTINCT ?c ?x over the query's own groups ordered by their count ?c, 128-169 against 68-69; SELECT DISTINCT ?x ?t over a UNION whose branches each bind ?t to a constant, ORDER BY ?x with ?x nearly unique, 103-110 against 75-82. Acceptance: the four take the faster form while GROUP BY ?x ?y ORDER BY ?x ?y keeps the ranked form's gain (71 against 104 ms), with no runtime check. Depends: none.
