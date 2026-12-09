---
title: Reject a callback binder at the does> clause
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:03:37.309209+01:00"
---

Problem: a does> clause's signature may bind a callback scope and the definer loads; only a word it makes is rejected, at the made word, and a later does> hides even that from the check: `: DF ( -- ) create 0 , does> ( forall<p,[ a -- ]> -- ) drop drop ;  : R ( -- ) DF does> ( -- n ) drop 3 ;  R F` passes tools/check.f and is E-BAD-SIGNATURE in the load. Cause: CLAUSE-START (src/core/check-walk.f) takes any signature that parses, so SRC-DOES-BODY and USIG-ADD-AS each test for the binder afterwards. Acceptance: DF is rejected at the binder in its clause's signature, by load and check alike, with one record; SRC-DOES-BODY tests no binder. Depends: none. Claim: unassigned.
