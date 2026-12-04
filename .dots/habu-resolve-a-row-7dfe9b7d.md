---
title: "Resolve a row variable before a walk's stale arm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T22:46:12.908492+01:00"
---

Problem: row walks whose head ends `THEN drop t T-RES` (src/core/checker.f, e.g. HOLDS? and TYPE-VAR-WALK) test the unresolved t: T-RES does not resolve a row variable, so a row variable bound to a stale row (a row value, checker.f:2304) passed directly to such a walk never reaches its T-STALE arm, and the walk answers as if the stale row held nothing. Acceptance: a program whose check passes such a bound row variable to these walks gets the answer the stale row's inner gives, or no such program exists and the census shows every caller resolves first; the checker suites pass. Depends: none. Claim: unassigned.
