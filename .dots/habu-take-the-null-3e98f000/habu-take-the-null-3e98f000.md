---
title: Take the null out of ptr
status: open
priority: 2
issue-type: task
created-at: "2026-11-12T08:10:50.987746+02:00"
---

Problem: a `^t` may be null, so checked code reads address 0: `: T ( -- n ) NULL-PTR BYTE-VIEW c@ ;  T drop` and `NULL-PTR @ drop` pass the check and stop with E-MEMORY-FAULT. Goal: a `^t` the checker admits always names memory, and a value that may be null has the type `nullable<t>` (src/lib/adt/nullable.f), rejected for a read or write until it is tested. Acceptance: both programs are rejected at the read with a reason that says to test the value first, each a test; NULL-PTR, a C result that may be NULL and a pointer cell that starts as zero have the maybe-null type; the cutover is hard, with no second spelling kept, and the consumers build after it. Depends: none. Claim: unassigned.
