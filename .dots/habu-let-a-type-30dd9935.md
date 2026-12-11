---
title: Let a type-variable join leave quotation blocks apart
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:32:25.316589+01:00"
---

Problem: two type variables a loop's back edge or a call meets become one, so the quotations they later become share a block, and a reader handed with a parameter to a word that only runs both is rejected E-LOCAL-ESCAPE though nothing keeps it. INPUTS-APART patches this at the record step by giving each only-run input its own block. Shapes: a loop's back edge, : W 3 0 DO swap LOOP RUN1 RUN1 ; and a call meeting two type variables, : W SAME2 RUN1 RUN1 ; with SAME2 ( a a -- a a ), and : W 2dup SAME1 drop RUN1 RUN1 ; with SAME1 ( a a -- a ); each with a caller : T ( [ -- ] n -- ) {: own x :} [: x . ;] own W own KV ! ;. Acceptance: those programs load with the blocks apart without INPUTS-APART; INPUTS-APART, BLOCK-RUN?, BLOCK-IN-INPUT? and BLOCK-IN? deleted; every program rejected for a real escape stays rejected. Depends: none.
