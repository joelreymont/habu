---
title: Walk a shared type part once in the occurs check
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:42:31.117302+01:00"
---

Problem: TYPE-VAR-WALK (src/core/checker.f, under TY-OCC?, TYPE-CLOSED?, TYPE-REP-CLOSED?, SCOPE-INPUT?) walks a type once per path, so a type that reuses one quotation part at every level costs 2^n: `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : Z ( -- ) [: ;] W W W W W W W W W W W W W W W W W W W W drop ;` spends 98% of its check in TYPE-VAR-WALK, and its time grows about 2.5x per two more W. Acceptance: that program's check time grows linearly with the count of W; every answer of the walk's callers unchanged. Depends: none. Claim: unassigned.
