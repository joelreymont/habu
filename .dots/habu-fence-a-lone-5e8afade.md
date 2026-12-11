---
title: Fence a lone union in an EXISTS level once
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:01:48.414333+01:00"
---

Problem: a group whose only item is a union triple joined on a bound variable, inside a kept EXISTS level, compiles to two fences: SELECT 1 FROM (SELECT * FROM (arm WHERE u.s = t1.v1 UNION ALL arm ...) AS t3 OFFSET 0) AS t2 OFFSET 0 (master f9d2ccb4; /tmp/carl-unre/q/nsp1.rq). PostgreSQL plans the inner fence as a set-operation query, a Subquery Scan over each arm, and the outer as one more Subquery Scan, once per outer row; the same group written as a sub-SELECT (nss1.rq) has no fence and its arms are scanned directly. On uf10 NS-6 and NS-8 written that way read the same rows and buffers but run ~5% slower (NS-8 median 866 ms -> 917 ms, 485,892 loops), which blocks commit uurmyqrw (Splice a sub-SELECT that only hides variables). Acceptance: such a level writes at most one fence and its arms scan without a Subquery Scan; NS-4..8 spliced run no slower than master's sub-SELECT form with equal rows; no corpus statement reads more rows or answers differently. Depends: none. Claim: unassigned.
