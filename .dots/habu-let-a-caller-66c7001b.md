---
title: Let a caller pay for the stated facts of a quotation inside an input
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T11:45:57.070978+01:00"
---

Problem: a word that runs a quotation its own input states as parsing is charged with parses itself when the quotation is inside a record, so a caller that hands one that does nothing is rejected; as a plain input the same word loads. With TYPED-VARIABLE KZ [ -- ] and STRUCTURE qbox<a> FIELD v a ;STRUCTURE: ': D ( qbox<[ -- parses ]> -- ) QBOX:UNMAKE execute ;  : W ( -- ) [: ;] QBOX:MAKE D ;  : K ( -- ) ['] W KZ ! ;' is rejected at K's store, and ': D ( [ -- parses ] -- ) execute ;  : W ( -- ) [: ;] D ;' with the same K loads. The installed engine rejects it too. Acceptance: the record form, an enum form and a form that hands the box on to another such word load; each with a parsing quotation in the box is rejected at K's store; a word that keeps the quotation is judged as before; a test holds them. Depends: the flows feature (Judge quotation facts along flows) on master. Claim: unassigned.
