---
title: "Withhold a does> definer whose head is rejected"
status: open
priority: 2
issue-type: task
created-at: "2026-10-30T23:33:22.905972+02:00"
---

Problem: a multi-error load mishandles a `does>` definer it rejects, between `CHECK:MULTI-ERR-BEGIN` and `CHECK:MULTI-ERR-END`.

- A rejected head is published. `: DEFR ( n -- ) drop drop create 0 , does> ( -- n ) @ ;`, `: USER ( -- ) 3 DEFR ;`, `CHECK:MULTI-ERR-END .`, one to a line, prints one E-INPUT-UNDERFLOW record and 1; DEFR can then be found and USER cannot, with no report of USER.
- A rejected clause ends the load. `: DQ4 ( -- ) create 0 , does> ( -- n ) drop ;` prints E-MISMATCH at `drop` and stops with rc 70, so no later definition is read.

Cause: in src/compiler/native/definition.f, CHECK-DOES-HEAD (:174) does not stop for a rejected head in such a load and keeps only M-HEAD-RECOVERY; the clause's verdict then replaces the head's, and VERDICT-CK (:223) throws E-COMP-VERDICT, not E-COMP-RECOVERY, for any rejected body that has a `does>`.

Acceptance: the head's verdict is kept, so a definer whose head or clause is rejected is reported once, counted once and not published, and the load goes on to the next definition; USER is reported as E-UNDEFINED at `DEFR`, and the count is 2, the number of records printed; a good definer after a rejected one is published; a test holds these through the real multi-error load.

Depends: none. Claim: unassigned.
