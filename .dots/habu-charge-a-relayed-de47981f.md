---
title: Charge a relayed hand to the code that hands it
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T20:44:07.026594+01:00"
---

Problem: a quotation kept in a cell and returned through a call's type variable, then handed a quotation by the caller, charges the cell's keeper with the caller's hand: with `defer RW ( -- renders )  defer RP ( -- parses )  TYPED-VARIABLE XRR [ [ -- renders ] -- renders ]  TYPED-VARIABLE KZ [ -- renders parses ]  : PICK2 ( a a -- a ) drop ;  : WR ( [ -- renders ] -- ) execute ;`, `: U dup XRR ! [: WR ;] PICK2 ;  : Z ( -- ) [: [: WR ;] U [: RP ;] swap execute ;] KZ ! ;` is rejected 'this quotation does more than the type that keeps it states', and so is the same inline in Z; `: Z ( -- ) [: [: RP ;] WR ;] KZ ! ;` loads. Only Z hands RP, and KZ states parses. Acceptance: both programs load; a caller handing the result a quotation XRR's input does not allow is still rejected; a test holds both. Depends: none. Claim: unassigned.
