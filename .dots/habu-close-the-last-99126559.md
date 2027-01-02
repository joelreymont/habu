---
title: Close the last ways a number becomes a pointer
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T12:42:11.325072+01:00"
---

Problem: three ways are left in which a value of an undeclared cell certifies as a pointer or addr with no CAST: (docs/forth.md, "launders remain open"): ptr-field's result pointee is free where the base's pointee is no pointer at the token (TYPED-VARIABLE T n, then ( -- ^u8 ) T 0 ptr-field @; a create'd cell; a quotation literal's input); a scalar stored through a view of a declared pointer cell (V BYTE-VIEW CELL-VIEW !); and PTR-VARIABLE PV, whose pointee is free at each mention, so V PV ! PV @ @ gives a raw number as an addr. Acceptance: each program is rejected at the token that gives the pointer, a test holds each, the corpora of Habu, Tender, Zen, Maki and Ondo show no new rejection that is no mistake, and the docs passage goes. Depends: none. Claim: unassigned.
