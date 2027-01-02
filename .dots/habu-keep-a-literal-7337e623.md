---
title: "Keep a literal's open row in an unsigned helper's input"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:39:20.831720+01:00"
---

Problem: an unsigned definition that joins its input with a literal records the input as the literal's closed type, so a call the same body inline takes is rejected, on the installed engine too. With `: PICK2 ( a a -- a ) drop ;`: `: H [: ;] PICK2 1 swap execute ;  : Z ( -- n ) [: 1 + ;] H ;` is rejected at H (`H` takes [ -- ]; the stack holds [ n -- n ]), while `: Z ( -- n ) [: 1 + ;] [: ;] PICK2 1 swap execute ;` and H declared `( [ n -- n ] -- n )` load. A quotation that reads a local shows the same: `: H ( -- ) 5 {: x:n :} [: [: x drop ;] PICK2 drop ;] drop ;` is rejected E-LOCAL-ESCAPE, as the outer literal's input takes the inner one's type and its reader with it, and with `( [ -- ] -- )` stated on the outer one it loads. Acceptance: the helper form loads as the inline form does; a quotation whose effect the body's run does not fit is still rejected at the call; no word a consumer loads today is rejected; a test holds the three forms. Depends: none. Claim: unassigned.
