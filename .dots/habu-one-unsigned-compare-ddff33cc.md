---
title: One unsigned compare for the engine and library
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T19:51:32.825814+01:00"
---

Problem: three private copies compare cells unsigned by flipping the sign bit: src/habu/interpreter.f:55 U>, src/habu/profiler.f:442 U-BELOW?, src/lib/fmath.f:1421 SUM-CARRY's inline compare. Acceptance: one public U< ( n n -- bool ) in src/lib/prelude.f serves all three; the private copies are gone; the suites that run them pass. Depends: none. Claim: unassigned.
