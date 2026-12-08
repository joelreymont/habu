---
title: "Pair only a recursive call's inputs as kept"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:37:23.348887+01:00"
---

Problem: a call is rejected for a quotation the callee only runs, when its two quotation inputs share a block: after `TYPED-VARIABLE KV [ -- ]  TYPED-VARIABLE FL bool  : RUN2 ( [ -- ] [ -- ] -- ) FL @ IF swap THEN execute execute ;`, `: B ( [ -- ] -- ) {: own :} [: parse-name drop ;] own RUN2 own KV ! ;` is E-MISMATCH 'kept here', and the same with RUN2's arguments swapped loads. OWN-INPUT? (src/core/checker.f, used in QUOT-PAIR-AS) takes any callee instance whose block merged with an own input for an instance of the definition itself. Acceptance: B loads; a recursive definition that keeps the literal is still rejected. Depends: none. Claim: unassigned.
