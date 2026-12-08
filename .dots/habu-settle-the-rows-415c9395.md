---
title: Settle the rows a rejected is leaves
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:43:15.349693+01:00"
---

Problem: a definition rejected at `is` infers an effect with a detached output row: with `defer DX ( [ -- ] -- )  : RUN2 ( n -- ) drop ;`, `: INST2 ( -- ) 5 ['] RUN2 is DX drop ;` is rejected at `is` and prints `inferred: A -- B`; so does `: RUN ( [ -- ] -- ) execute ;  defer DX ( [ -- renders ] -- )  : INST ( -- ) ['] RUN is DX ;`. `is` takes the xt whatever its verdict, as a rejected call takes its declared inputs (CALL-SETTLE, src/core/checker.f). Acceptance: both infer `--`; a test holds each. Depends: none. Claim: unassigned.
