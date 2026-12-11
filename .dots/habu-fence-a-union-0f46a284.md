---
title: "Fence a union a FILTER's EXISTS reads"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:02:19.524749+01:00"
---

Problem: UNION-SQL (src/lib/sparql/emit-union.f) fences a union only for a kept EXISTS's own conditions (JOIN-LATERAL, emit-table.f: fence = kept and gated or many). A group FILTER calling EXISTS over a union, { { A } UNION { B } FILTER (EXISTS { ... } || ?x = c) } nested 24 deep (corpus GP-24), becomes the WHERE of the pulled-up UNION ALL; PostgreSQL copies it into each arm, so one subplan has 3 references per level (EXPLAIN VERBOSE of GP-4: SubPlan 3 at three Filters). At query end ExecShutdownNode walks every reference and checks no interrupt: about 3^24 visits. GP-24, GP-25 and GP-26 ran 4.5 h past an 8 s statement_timeout on spark's uf10, and every DROP DATABASE on that server waited on them. Acceptance: GP-4 and GP-8 plans reference each SubPlan once; GP-20 to GP-40 end within statement_timeout on uf10; answers equal master's at GP-1 to GP-8; each differing corpus statement reads master's rows or fewer with an equal answer within master's time plus a tenth. Depends: none.
