---
title: Finish a PG connection without visiting all results
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T20:59:19.641937+01:00"
closed-at: "2026-12-08T10:02:42.319158+01:00"
close-reason: no one shown to meet it
---

Problem: src/lib/pg.f FINISH-SLOT (:1072) visits every entry of the RESULTS pool (RESULTS POOL:BOUNDS ?do) to find the closing connection's, so closing n connections with n results out costs about n^2 visits. Acceptance: closing a connection visits only its own results; closing costs the same with 1 and with 10,000 results held by other connections, measured; the pg tests pass against a scratch cluster. Depends: none. Claim: unassigned.
