---
title: "Withhold a does> definer whose head is rejected"
status: open
priority: 2
issue-type: task
created-at: "2026-10-30T23:33:22.905972+02:00"
---

Problem: in a multi-error load, a `does>` definer whose head is rejected is still published, and the word that uses it is withheld with no report. `CHECK:MULTI-ERR-BEGIN`, `: DEFR ( n -- ) drop drop create 0 , does> ( -- n ) @ ;`, `: USER ( -- ) 3 DEFR ;`, `CHECK:MULTI-ERR-END .`, one to a line, prints one E-INPUT-UNDERFLOW record and 1; DEFR can then be found and USER cannot. In src/compiler/native/definition.f, CHECK-DOES-HEAD (:174) does not stop for a rejected head in such a load and keeps only M-HEAD-RECOVERY; the clause's verdict then replaces the head's, and VERDICT-CK (:223) does not recover a rejected definer. Acceptance: the head's verdict is kept, so a definer whose head or clause is rejected is not published; USER is reported as E-UNDEFINED at `DEFR`, and the count is 2, the number of records printed; a definer rejected in its clause alone, and a good definer after a rejected one, behave the same way; a test holds these through the real multi-error load. Depends: none. Claim: unassigned.
