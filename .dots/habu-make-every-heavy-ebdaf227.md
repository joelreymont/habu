---
title: Make every heavy family measure what it names
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:24:12.441106+01:00"
---

Problem: src/lib/sparql/emit-test.f heavy families that measure no compile of their construct: 400 own rows walks and walks-and (k=50) give each walk a WHERE false recursive step; 400 cols, cols negated and keyed cols negated accept only size 0 (SELECT * WHERE{}); opt-nested, opt-nested-bind, opt-nested-sum and opt-sibling are rejected at every size, 0 included; sources join is rejected at its fixed check of 100 (largest accepted 4). Acceptance: each family's largest accepted size compiles a live query of the construct its label names, within HEAVY-MAP; any rejection left is one the query's size or the 1 MiB rule calls for, with its cause stated in the test. Depends: none. Claim: unassigned.
