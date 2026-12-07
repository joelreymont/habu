---
title: "The check rejects a definer's clause where the load rejects its head"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T18:18:51.046480+02:00"
---

Problem: the check and the load report different first errors for a defining word and for what follows it. (a) `: MK ( n -- ) create does> ( -- ) ;`: the load and --verify-only report the head, E-MISMATCH at `create`; the plain check reports the clause, at `;`. (b) `: MK ( -- ) create ;  parses: MK 1`, `MK MADE`, then `: P ( n -- ) MADE drop if ;` twice: the check gives E-DUPLICATE-DEFINITION at the second P, the load E-CONTROL-OPEN at the first P's `;`. (c) `s" : MADE ( -- ) ;" evaluate  : D ( -- ) create MADE does> ( -- ) drop ['] MADE drop ;` under --verify-only gives one W-CHECK-DEFERRED, for the head, and none for the clause. Decision: the two are made to agree by removing the second reader, not by teaching it each case. Acceptance: for (a) and (b) the check's first record is the load's, with its code, token and place; in (c) each body whose check is deferred has its own record, if deferral still exists; each is a case of test/diag-position-test.f. Depends: habu-check-src-through-1198f4ed. Claim: unassigned.
