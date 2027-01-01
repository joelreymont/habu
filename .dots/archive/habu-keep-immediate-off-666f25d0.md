---
title: Keep immediate off the word before a rejected one
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:31:48.860469+01:00"
closed-at: "2027-01-01T21:44:16.317226+01:00"
---

Problem: in a check, `immediate` after a rejected definition marks the newest record, the word defined before it (src/habu/interpreter.f KEYWORD?, KW-IMMEDIATE): `: Z ( -- n ) 5 ; : A ( -- n ) nope ; immediate : C ( -- n ) Z ;` adds a false E-UNMODELED-IMMEDIATE at Z. Acceptance: that program's check reports A's E-UNDEFINED alone; `keep-call` after a rejected definition adds no record either. Depends: none. Claim: unassigned.
