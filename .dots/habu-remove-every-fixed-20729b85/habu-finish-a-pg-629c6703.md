---
title: Finish a PG connection without visiting all results
status: open
priority: 2
issue-type: task
blocks:
  - habu-grow-pg-s-2fa90213
created-at: "2026-12-04T20:59:19.641937+01:00"
---

Problem: src/lib/pg.f FINISH-SLOT (:1217) visits every result row (RESULT-CAP 0 ?do) to find the closing connection's, so closing n connections with n results out costs about n^2 visits. Acceptance: closing a connection visits only its own results; closing costs the same with 1 and with 10,000 results held by other connections, measured; the pg tests pass against a scratch cluster. Depends: Grow PG's registry and readers without a configured count. Claim: unassigned.
