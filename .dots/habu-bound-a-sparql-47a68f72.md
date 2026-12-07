---
title: "Bound a SPARQL test's plan by its reads"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:25:56.811672+01:00"
---

Problem: src/lib/sparql-test.f UNMET-ROWS-IN (optional union of an underestimated outer set) shows the outer set is not scanned once per node by a wall-time limit on its statement, so it fails on a loaded host though its SQL and plan are right: at load about 160 the statement took 116 ms to 5.3 s of wall for 100-130 ms of CPU and hit the timeout 3 times in one run. Acceptance: the case fails where PostgreSQL scans the outer set once per node and passes at any load; nothing else in the file depends on wall time. Depends: none.
