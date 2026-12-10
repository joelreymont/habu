---
title: Open a chain of quotation copies in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T21:01:17.142388+01:00"
---

Problem: Q-OPEN (src/core/checker.f) on a chain of copies of one shared quotation type opens every term between a copy and its origin: the single-input chain : W ( a -- [ a -- ] ) ... opens 10, 136 and 2080 terms at 4, 16 and 64 levels. Copying straight from the nearest open origin is not exact: the chain's copy links alternate direction at each level and a link of the other direction cuts the path, so an exact open can pass none of them. Acceptance: opens grow linearly with the levels on that chain; every verdict and message unchanged on test/quotation-facts-test.f's generated programs and the Zen load. Depends: none. Claim: unassigned.
