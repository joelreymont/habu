---
title: Charge no entry for a quotation never run
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:52:37.234806+01:00"
---

Problem: a build rejects a program that only takes a record apart: after : MAIN ( -- ) ." x" ; and STRUCTURE pr<a,b> FIELD x a FIELD y b ;STRUCTURE, the call of : R ( -- ) [: ;] [: MAIN ;] PR:MAKE PR:UNMAKE 2drop ; at top level is E-ENTRY-AT-LOAD, though nothing runs MAIN; with PR:MAKE drop it builds. Acceptance: it builds, and a word that does run the quotation it took out of the record is still rejected at its top-level call. Depends: none. Claim: unassigned.
