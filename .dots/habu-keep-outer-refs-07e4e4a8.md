---
title: "Keep outer references out of a joined EXISTS's derived tables"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T08:02:22.448724+01:00"
---

Problem: inside an EXISTS that PostgreSQL would join (a whole WHERE conjunct or its NOT, no WITH or OFFSET), JOIN-TABLE's other callers (emit-fold.f near :158 and :257, emit-walk.f near :1447) still meet the enclosing scope inside their derived tables, UNION-SQL's UNJOINED exit (emit-union.f near :1298) writes a union BRANCHES-READ? leaves unjoined, such as an OPTIONAL union read by branch, with the enclosing level still visible (TEST-IN-REBUILD expects u.s = t1.v1 inside its branches), and a BIND whose value holds such an EXISTS carries the union's meet inside its CTE (sparql-test.f, the BIND-under-EXISTS case), so PostgreSQL keeps the EXISTS a SubPlan (subselect.c:1504); over a pulled-up UNION ALL its qual is copied into both arms and nested ones walk 2^K plan states without an interrupt check (zen-load/nest69/). Acceptance: in an EXISTS Habu writes joined, no FROM item refers to the enclosing level; answers equal; no Zen corpus statement slower. Depends: the union meet lane (lwsmzozn) landed.
