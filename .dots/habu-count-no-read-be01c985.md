---
title: "Count no read for a hoisted or walk CTE's name"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T08:21:47.732612+01:00"
---

Problem: HOIST (src/lib/sparql/emit-arms.f), SET-CTE (emit-triple.f) and the walk's node CTE and WALK-NAME (emit-walk.f) name only a CTE with NEXT-ALIAS, so MOST (syntax.f) counts a read no FROM item makes and rejects queries that fit; uncounted, HOIST lets emit-test's "2 own rows values unions" family accept k=25, whose compile peaks at 1,081,344 bytes, over the 1 MiB rule MOST was hiding. Acceptance: every word that names only a CTE takes NAMING-ALIAS; every HEAVY family's largest accepted query compiles within 1 MiB; MOST's comment says CTE names count no read. Depends: none.
