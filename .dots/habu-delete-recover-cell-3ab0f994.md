---
title: Delete RECOVER-CELL, which always holds -1
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:45:50.868982+01:00"
---

Problem: RECOVERING? (src/core/definition.f about :139) tests MULTI-ERR? and RECOVER-CELL, but RECOVER-CELL is set to -1 by DEF-END (src/habu/interpreter.f :2197-2204) before every path that reads it (t0.f COMPILE, installed only in COMP-CELL, called only from DEF-COMPILE under DEF-END), so RECOVERING? equals MULTI-ERR?. Acceptance: RECOVER-CELL (src/habu/layout.f :573-579, data-claims.f :78), DEF-END's save, set and restore of it and its comment are deleted and callers use MULTI-ERR?; DEF-END still catches E-COMP-RECOVERY; the multi-error suites pass unchanged. Depends: the does> definer fix (change wzzywvlo) lands first. Claim: unassigned.
