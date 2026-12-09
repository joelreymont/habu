---
title: "Trace a run's throw to the quotation it runs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:55:28.062176+01:00"
---

Problem: a word that only runs a quotation input counts as throwing whatever any quotation may throw, since CTL-THROW is not inherited from the quotation run (src/core/checker.f, RSEXEC and CTL-INHERITED). So with : APPLY ( R [ R -- R ] -- R ) execute ; a caught : W ( ^n -- ^n ) [: drop BUF ;] APPLY ; leaves the caller's cell stale and p @ after catch is rejected E-STALE-READ, though nothing throws; the same with [: APPLY ;] execute (test/catch-stale-suite.f T46). Acceptance: a run's throw and kept cells come from the quotation it runs; T46 and the direct-call form are accepted, and a run of a throwing quotation stays rejected. Depends: none. Claim: unassigned.
