---
title: Fold rows unions without comparing record pairs
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T17:03:45.308717+01:00"
closed-at: "2026-11-30T17:14:26.116850+01:00"
---

Problem: src/lib/sparql/emit.f ROWS-APART? compares every two live records of a rows union, and SAME-ROW? (through ROW-PAIR?) every live record of one with every live record of the other; at 400 description sources the two took 63% of a 5-pattern compile on one subject. Acceptance: the fold's checks grow as n log n in a union's live records, with no pair loop; every statement unchanged. Depends: none. Claim: unassigned.
