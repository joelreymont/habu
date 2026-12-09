---
title: "Judge a call's arguments the same in any order"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:30:46.967397+01:00"
---

Problem: a call whose type variable is met by quotations taking different facts answers by argument order. With `: W ( a [ a -- ] a -- ) 2drop drop ;`, /tmp/jerry-dord9/p/w1.f (`[: T1 ;] [: RUNRW ;] [: T2 ;] W`, T1 taking [ -- ], T2 taking [ -- renders ], RUNRW passing a rendering quotation) is rejected E-MISMATCH and w2.f (T1 and T2 swapped) loads; w3.f and w6.f likewise. RUNRW would pass a rendering quotation to a quotation of the met type, which takes only what both take, so every order must be rejected. Acceptance: w1, w2, w3, w6 are rejected; a test holds two orders. Depends: none. Claim: unassigned.
