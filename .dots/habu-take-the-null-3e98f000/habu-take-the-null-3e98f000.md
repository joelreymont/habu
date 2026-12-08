---
title: Take the null out of ptr
status: open
priority: 2
issue-type: task
created-at: "2026-11-12T08:10:50.987746+02:00"
---

Problem: a `^t` may be null, so checked code reads address 0: `: T ( -- n ) NULL-PTR BYTE-VIEW c@ ;  T drop` and `NULL-PTR @ drop` pass the check and stop with E-MEMORY-FAULT. Goal: a `^t` the checker admits always names memory, and a value that may be null has the type `nullable<t>` (src/lib/adt/nullable.f), rejected for a read or write until it is tested. Acceptance: both programs are rejected at the read with a reason that says to test the value first, each a test; NULL-PTR, a C result that may be NULL and a pointer cell that starts as zero have the maybe-null type; the cutover is hard, with no second spelling kept, and the consumers build after it. Depends: none. Claim: unassigned.

Plan (design 2026-12-08): Habu's nulls are four kinds, each with its own form. (A) absence as a value (a lookup miss, a list end, an optional field, a C NULL): `nullable<t>`, tested by MATCH. (B) a number that is an address: rebuilt from its object's base, never from zero; no public word turns a number into a pointer. (C) storage not yet made or released: made where first read (a getter whose none arm makes it), or, for a growable table's base paired with a capacity, a private kernel cell whose base is unreachable at capacity 0. (D) zero-filled storage typed as a pointer: rejected unless zero is a value of its type. Order: A1-A4 (children), then lane 2's owners and answering words, then its file groups, then lane 3 and f64084d6. Out of reach, by the reach rule this goal does not close: an index into a DYNAMIC-BUFFER never reserved, and STR:DATA c@ of an empty str from zeroed storage. Joel 2026-12-08 (interview): NULL-PTR is deleted; PTR-VARIABLE, PERSISTED-PTR-VARIABLE, PTR-U8-TABLE, PTR-U8-TABLE-VARIABLE, PERSISTED-PTR-U8-TABLE and PERSISTED-PTR-U8-TABLE-VARIABLE are deleted.
