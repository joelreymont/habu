---
title: MATCH over a logical cell resolved later is rejected as unresolved
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T14:02:13.558451+02:00"
---

Problem: MATCH rejects a scrutinee whose type argument is already resolved: `require src/lib/adt/option.f  : N2 ( -- option<a> option<a> ) OPTION:NONE OPTION:NONE ;  : E ( option<n> -- ) drop ;  : M ( -- n ) N2 E MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH ;` is E-MATCH-OPEN-ARGS, although E has made `a` n. Likely place, not proven: MATCH-SCRUT-DIAG (src/core/checker.f:24607) tests the cell with HIDDEN-PARAM? (:24614) without expanding a resolved logical cell first, as LOC-BIND (:22980) and CWIN-LIVE (:7721) do. Acceptance: the program loads and M answers 0; a scrutinee whose arguments stay open is still E-MATCH-OPEN-ARGS; both are cases of test/checker-soundness-suite.f. Depends: none. Claim: unassigned.
