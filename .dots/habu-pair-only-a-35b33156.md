---
title: "Keep two quotations a callee only runs apart"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:37:23.348887+01:00"
---

Problem: a word that only runs its two quotations is recorded as if they were one, so what its caller does with the first is charged to the second. With `TYPED-VARIABLE KV [ -- ]`, `TYPED-VARIABLE FL bool` and `: RUN2 ( [ -- ] [ -- ] -- ) FL @ IF swap THEN execute execute ;`, each of these is rejected, and loads when RUN2 has no `IF swap THEN`: `: B ( [ -- ] -- ) {: own :} [: parse-name drop ;] own RUN2 own KV ! ;` and `: B ( [ -- ] -- ) {: own :} own KV ! [: parse-name drop ;] own RUN2 ;` (E-MISMATCH 'kept here'), and `: B ( [ -- ] n -- ) {: own x :} [: x . ;] own RUN2 own KV ! ;` (E-LOCAL-ESCAPE). The join in RUN2 gives both inputs one block variable and the effect record (src/core/checker.f E-ADD-EFFECT) keeps it as one. Acceptance: the three load, signed or inferred; a quotation the callee stores, or returns to a caller that stores it, is still judged by the place that keeps it; a recursive definition that keeps the literal is still rejected, also where another callee typed the literal's input first (`[: over RUN1 RECURSE ;] execute`) and where RECURSE is in one arm of a join. Depends: none. Claim: unassigned.
