---
title: "Stop the stored bind's linear spread walking shared parts again"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T21:58:53.798148+01:00"
---

Problem: a stored bind's check is exponential in a type whose argument appears twice: with `STRUCTURE rvsp<a,b> FIELD x ^a FIELD y ^b ;STRUCTURE`, `defer RV-SP2 ( a -- ^rvsp<a,a> )`, `defer RV-BOX ( a -- a ^a )` and `: RV-GO ( -- ) 0 RV-SP2 ...n times... RV-BOX ! ;`, tools/check.f --verify-only takes 0.15 s at n=12, 0.63 s at 20, 2.1 s at 22, 8.2 s at 24 on the installed engine (time doubling per level). Suspected cause, from reading code: NLINEAR-SPREAD* (src/core/checker.f near :6493), which TV-HOLD! runs with stored set, walks with no per-walk stamps. Acceptance: the cause confirmed by a profile or counts, and the walk made linear in the term graph (visiting each node once per walk); the reproducer's time grows linearly in n; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
