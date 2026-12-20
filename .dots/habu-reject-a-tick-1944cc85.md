---
title: Reject a tick of no word in a structure body
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T23:24:32.302797+01:00"
---

Problem: a structure body judges its tokens with its own partial copy of the top-level resolution (STRUCTURE-USE, src/habu/verify-source.f), so check.f says verified where the run rejects E-UNDEFINED: (1) `BEGIN-STRUCTURE S10 ' NOPE10 drop CELL +FIELD S10.A END-STRUCTURE` (a tick of no word; at top level TOP-OPERAND rejects it); (2) an unbound token a rendering mark covers (TOP-VERDICT's answer 3), e.g. after `generates: DEFX ( -- )  DEFX FOO9`, `BEGIN-STRUCTURE S9 NOPE9 CELL +FIELD S9.A END-STRUCTURE` (at top level it defers W-CHECK-DEFERRED). Both on master too (round-3 review of change zxrlxsky, 2026-12-21). Acceptance: a structure body's tokens and tick operands go through the one top-level resolution (TOP-RESOLVE/TOP-DUE/TOP-OPERAND), no partial copy, so each case defers or rejects as at top level; tests for both, failing before. Depends: change zxrlxsky landed. Claim: unassigned.
