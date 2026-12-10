---
title: "Write a nested EXISTS's link inside its fenced union"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:06:57.140726+01:00"
---

Problem: under a kept level, a whole positive EXISTS (an EDGE-SEMI level) whose group holds a fenced union writes its link to the enclosing rows outside the fence: (SELECT * FROM (... f.a AS u WHERE u.s IS NOT NULL ... UNION ALL ...) AS t10 OFFSET 0) AS t10 WHERE t10.v3 = t9.v3, so each probe reads every arm's table whole (/tmp/carl-nest2/p/out-review.txt review-1491, and on master an EXISTS nested under BIND, /tmp/carl-nest2/p/x-bind.rq). A MINUS's link is written inside its fence by the union stack (muxlyppn, +FENCE-LINK in MINUS-STEP, src/lib/sparql/emit-fold.f). Acceptance: such a link is written inside each fenced union of the level's group, as a MINUS's is; every arm shows an Index Cond on it; answers equal; an emit-test.f test that fails on master. Depends: the union stack (muxlyppn, quovkyrt, unqrwyzp, uf6) landed. The keyed nest lane (lnzzmqzr) lands after this. Claim: unassigned.
