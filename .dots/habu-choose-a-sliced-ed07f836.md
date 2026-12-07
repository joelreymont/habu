---
title: "Choose a sliced group's sort by its data"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:38:25.852288+01:00"
---

Problem: src/lib/sparql/emit-aggregate.f KEYS-GROUPED? numbers sliced groups by a window whenever ORDER BY's keys lead the grouping columns, but when the leading key has few distinct values the window's full sort costs more than hashing: on /tmp/carl-sl3's bench, GROUP BY ?y ?x ORDER BY ?y ?x LIMIT 10 (100 values of ?y) 166-170 ms ranked against 111-118 top-N, and a DISTINCT over a grouped sub-select ordered by its count 247 against 111; the query text does not give the compiler the counts (/home/joel/carl-briefs/zen-load/sl-rereview2-report.md finding 3). Acceptance: both take the faster form while GROUP BY ?x ?y ORDER BY ?x ?y keeps the ranked form's gain (71 against 104 ms), with no runtime check. Depends: cc63bdc0.
