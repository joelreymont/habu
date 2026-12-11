---
title: Let a type-variable join leave quotation blocks apart
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:32:25.316589+01:00"
---

Problem: a join of two type variables binds the quotation blocks of what stands there into one, so a reader joined that way with a parameter is rejected E-LOCAL-ESCAPE though nothing keeps it. Two shapes: a call meeting its inputs through one type variable (a QK-JOIN pair under UK-CALL), as : SAME ( a a -- a ) drop ; ... [: x drop ;] c SAME drop; and an inferred word whose branches join two type variables that later become quotations, as RUN2 in test/diag-position-test.f run-apart-inferred.f (: RUN2 FL @ IF swap THEN RUN1 RUN1 ;), which INPUTS-APART now patches by giving each only-run input its own block in the record. Acceptance: both shapes leave the blocks apart, with the flow direction of the type-variable pair confirmed; the SAME program loads; run-apart-inferred.f still loads; INPUTS-APART and its helpers (BLOCK-RUN?, BLOCK-IN-INPUT?, BLOCK-IN?) deleted; every program rejected for a real escape stays rejected. Depends: none. Claim: unassigned.
