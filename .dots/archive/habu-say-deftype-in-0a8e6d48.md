---
title: "Say deftype in forth.md's DEFTYPE rejections"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T18:35:04.827459+01:00"
closed-at: "2027-01-01T21:18:04.839746+01:00"
---

Problem: docs/forth.md:1498-1503 says that a rejected DEFTYPE reads `bad newtype declaration '…': reserved name` and that tools/check.f reports it with `decl` `newtype`. Today `DEFTYPE n` is E-BAD-DECLARATION with "bad deftype declaration `n`", and the record has no `decl` field. :1504-1507 and docs/forth-card.md:59-60 quote the same old form for NEWTYPE, where the word is right and the form is not. Acceptance: the three passages give the code and the reason that the load and the check print for the example beside them, and name no field the record lacks. Depends: none. Claim: unassigned.
