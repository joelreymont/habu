---
title: "Judge a call's arguments the same in any order"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:30:46.967397+01:00"
---

Problem: a call whose type variable is met by quotations taking different facts answers by argument order. With `: W ( a [ a -- ] a -- ) 2drop drop ;`, /tmp/jerry-dord9/p/w1.f (`[: T1 ;] [: RUNRW ;] [: T2 ;] W`, T1 taking [ -- ], T2 taking [ -- renders ], RUNRW passing a rendering quotation) is rejected E-MISMATCH and w2.f (T1 and T2 swapped) loads; w3.f and w6.f likewise. Each literal alone takes RUNRW's quotation (`[: T1 ;] RUNRW` loads): T1 only runs its parameter, and a parameter the callee only runs takes any quotation (docs/forth-card.md "a parameter the callee only runs"), so their meet takes it too. Acceptance: w1, w2, w3 and w6 load in every argument order; a test holds two orders. Depends: none. Claim: unassigned.
