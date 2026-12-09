---
title: "Count what a check's run reads after a skip as unknown"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:30:00.265475+01:00"
---

Problem: hb --check's LOOSE state models a skipped word's effect on stack cells only, not on memory, so a value a later run reads from memory the skipped word would have written is taken as known: variable V / : FIX ( -- ) s" /tmp/P/x" s" a" FS:WRITE-ALL 1 V ! ; / FIX / V @ [if] : Q ( -- n ) 1 2 ; [then] gives check rc 0 and load rc 70 (if3); with 0= the reverse (if4); a program word that creates or reads source by V (mk1) gives check 70 E-UNDEFINED, load 0. Acceptance: in LOOSE the cells a word's run leaves count unknown, and a word the program loaded whose type does not tell what it does stops the check; if3, if4 and mk1 stop; check-run, main-routing and program-diagnostics pass. Depends: none. Claim: unassigned.
