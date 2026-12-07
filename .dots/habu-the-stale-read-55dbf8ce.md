---
title: "Fix the stale-read advice in a locals capture"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T19:25:35.119069+02:00"
---

Problem: a locals capture that fails for another reason is reported as a stale read. With `STRUCTURE rvbox<a> FIELD v a ;STRUCTURE`, `: X ( rvbox<a> -- ) {: x :} ;` is E-MISMATCH, but `: IDB ( rvbox<a> -- rvbox<a> ) ;  : X ( rvbox<a> bool -- ) [: ( rvbox<a> bool -- rvbox<a> bool ) >r IDB r> dup if 1 throw then ;] catch drop drop {: x :} ;` is E-STALE-READ, whose advice (bind it to an untyped local) fails too. `{: x:rvbox<a> :}` and `{: x:n :}` do the same. U-TYPE (src/core/checker.f:5896) notes a stale read on any blocked layout pairing. Decision: the stale read is named only when the pairing would hold without the stale wrapper. Acceptance: at a locals capture a fresh and a stale open layout give the same code, help, expected and found; a stale cell whose pairing would hold keeps E-STALE-READ; TEST-OPEN-LAYOUT-XPORT (test/diag-position-test.f:1825, its stale capture at :1843) tests both. Depends: none. Claim: unassigned.
