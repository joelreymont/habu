---
title: "Test a store record's fit once per pattern"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:45:42.723441+01:00"
---

Problem: HOLDS-PARTS? (via IRI-FITTING, src/lib/sparql/emit-candidate.f:430, from TRIPLE-ITEM :449) runs 2,281 times on corpus query zq-tender:1381 for 298 distinct (record, parts, graph) keys and 1,637 times for 299 on :1081; a trial that tests each key once cuts compile CPU 5.6% on 1381 and 5.7% on 183, but kept its lists for the plan's life and raised 23 peaks by 32-64 KiB. Acceptance: each key tested once per compile, a compile peak higher by at most one 64 KiB chunk and none above 1 MiB, statements unchanged, a test with one constant triple in two graphs. Depends: none.
