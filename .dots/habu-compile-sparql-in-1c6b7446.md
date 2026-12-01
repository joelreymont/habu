---
title: Compile SPARQL in time linear in its patterns
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T18:38:54.223541+01:00"
---

Problem: a SPARQL compile's CPU time grows faster than its patterns: SELECT * of k triples ?s<i> <urn:p:0> ?o<i> over a 4-source store takes about 810, 1,860, 3,520 and 5,480 us at k = 25, 50, 75 and 100 (about 0.4 us per pair of patterns), so a query near the 512 read limit spends most of its compile on work that grows with the square of its size. Cause not yet found; FIND-IN (src/lib/sparql/emit.f) scans every variable of the plan for each lookup. Acceptance: compile time per pattern of that family stays within 20% from k = 25 to the largest k the read limit admits, statements unchanged, every compile within 1 MiB. Depends: none. Claim: unassigned.
