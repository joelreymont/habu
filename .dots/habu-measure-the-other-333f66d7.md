---
title: Measure the other WITHs nested in derived tables
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T04:28:09.255285+01:00"
---

Problem: PostgreSQL copies a subquery holding its own WITH at each level it plans it (prepjointree.c is_simple_subquery, allpaths.c set_subquery_pathlist, subselect.c SS_process_ctes), so n nested levels plan in memory quadratic in n: a by-branch OPTIONAL's WITH (src/lib/sparql/emit-arms.f JOIN-MET) planned in about 78*n^2 KB. THROUGH-CTE (src/lib/sparql/emit-table.f), a walk's own WITH (src/lib/sparql/emit-walk.f) and OFFSET 0 fences also write a WITH or a fence inside a derived table and are unmeasured. Acceptance: each form's planning memory measured at four depths up to what the 1 MiB compile limit allows; each that grows faster than linear gets a dot for its fix. Depends: none.
