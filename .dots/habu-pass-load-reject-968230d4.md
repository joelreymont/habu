---
title: Pass load-reject-diag on master
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.873186+01:00"
---

Problem: test/load-reject-diag-test.f:528 TEST-RAW-CELL-BINDS fails on master 8b9761f1 (assert 98): `variable LRD-RV : LRD-RX ( -- ) s\" hi\" LRD-RV ! ;` no longer prints expected `a ^a` and found `str ^a`. Acceptance: the suite passes on master's engine, the cause fixed where it lies. Depends: none. Claim: unassigned.
