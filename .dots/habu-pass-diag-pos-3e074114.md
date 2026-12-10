---
title: Pass diag-position on master
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.890935+01:00"
---

Problem: test/diag-position-test.f:2540 TEST-PARSES-BODY-COUNT fails on master 8b9761f1 (asserts 1516-1541): `parses: W 11` on a word whose body reads two tokens gives E-MISMATCH, then W-CHECK-DEFERRED, where E-PARSES-DECL at the declaration is expected. Acceptance: the suite passes on master's engine, the cause fixed where it lies. Depends: none. Claim: unassigned.
