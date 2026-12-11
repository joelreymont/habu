---
title: "Write a nested EXISTS's link inside its fenced union"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:06:57.140726+01:00"
---

Problem: under a kept level, a whole positive EXISTS whose group holds a union writes the union's link to the enclosing rows outside the union: on master the nested EXISTS's union t4 has no fence and t4.v3 = t2.v3 stands outside its arms, so each probe reads every arm's table whole (/tmp/carl-nest2/p/x-bind.rq, an EXISTS nested under BIND: 5,342,525 rows over 5,999 runs on uf10; the same rows on the union stack). Kept-level links reach the arms today only through EXISTS-LEVEL? and UNION-SQL (src/lib/sparql/emit-union.f:1225, :1308). Acceptance: such a link is written inside each union arm of the level's group; every arm shows an Index Cond on it; answers equal; an emit-test.f test that fails on master. Depends: none. Claim: unassigned.
