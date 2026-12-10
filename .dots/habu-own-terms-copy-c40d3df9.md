---
title: Pair two copies of a nested shared type without walking every path
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:13:37.047434+01:00"
---

Problem: a pair of two own copies of one type (src/core/checker.f QUOT-PAIR-AS, Q-OPEN, RENEW* under COPY-OWN) opens and pairs them at every depth, each place with a term of its own, so a type that holds another type twice at each of n levels costs 2^n: `: PICK2 ( a a -- a ) drop ;  : W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : Z ( -- ) [: ;] W W W W W W W W W W W W W W W W dup PICK2 drop ;` `... W W FL @ if dup else dup then 2drop ;`, and two values built apart (`[: ;] W ... W [: ;] W ... W PICK2 drop`). With 16 W the first takes 7 s and 670 MB, where pairing one term per type took 0.07 s and 19 MB. U-TERMS has no repeat check for a quotation pair, as PARAM-REPEAT? gives a param pair. Copies nobody reads deeper need no flows there until one is opened. Acceptance: the check's time grows linearly with the count of W in the three programs; every answer unchanged. Depends: none. Claim: unassigned.
