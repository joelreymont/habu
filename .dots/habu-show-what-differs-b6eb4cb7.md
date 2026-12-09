---
title: Show what differs in a mismatch of quotation types
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:06:53.522567+01:00"
---

Problem: `: APPLY ( R [ R -- R ] -- R ) execute ;  : T ( -- n ) [: 1 die ;] [: drop [: ;] ;] APPLY execute 0 ;` is rejected E-MISMATCH at APPLY with expected and found both printed `[ -- ] [ [ -- ] -- [ -- ] ]` (and inferred `str -- str` for a word declared `-- n`), so the record does not show what to fix; the same holds when T takes that quotation from a local: `: T ( [ [ -- ] -- [ -- ] ] -- n ) {: u :} [: 1 die ;] u APPLY execute 0 ;  [: drop [: ;] ;] T .` Acceptance: the record's expected and found show the difference that rejects it, or, if none rejects it, the program loads; a test holds the case. Depends: none. Claim: unassigned.
