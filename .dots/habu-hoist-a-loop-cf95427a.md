---
title: "Hoist a loop's float constants into registers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:35:55.967486+01:00"
---

Problem: MAT-AS (src/habu/t0.f:540-549) builds a K-FCONST entry at each use and SETTLE (t0.f:1124) materializes it only at joins, so a loop rebuilds its invariant float constants every iteration (Maki lane/fgap-report.md cause 4, 37 ms of the Horner bench; the shares depend on landing order: causes 3 and 4 pay only after s>f is inlined). Acceptance: invariant float constants of a loop are materialized once before its head in float registers; the bench (/tmp/tim-van/fgap/bench.f) with causes 1-4 fixed runs near its asm variant's 110 ms, same result; Habu's suite passes. Depends: none. Claim: unassigned.
