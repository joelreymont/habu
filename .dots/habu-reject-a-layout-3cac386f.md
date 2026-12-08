---
title: Reject a layout value of the wrong arity, not die
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:52:37.221327+01:00"
---

Problem: : L {: v3 :} [: ;] {: v4 :} v3 BOX:MAKE {: v5 :} if v3 else v4 then {: :} ; with STRUCTURE box<a> FIELD item a ;STRUCTURE, STRUCTURE fn<a,b> FIELD run [ -- ] ;STRUCTURE and a SUMTYPE opt<a> ends the load with 89 and 'tfam: layout members need the family's arity' (src/core/type-family.f TFAM-MEMBERS), an internal stop with no place. Acceptance: the program loads or gets a rejection at its place, as a test; no checked source reaches the stop. Depends: none. Claim: unassigned.
