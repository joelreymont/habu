---
title: Fence every union a kept EXISTS joins
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:12:04.514612+01:00"
---

Problem: under an EXISTS PostgreSQL keeps as a SubPlan (one that is not a whole WHERE conjunct, e.g. inside `||`), an explicit SPARQL UNION ({ ?x <urn:a> ?y } UNION { ?y <urn:b> ?x }) and a GRAPH ?g over two or more graphs are written unfenced by GROUP-UNION-STEP (src/lib/sparql/emit-fold.f, +UNION-TEXT and +UNION-OF with fence false) and WHOLE-OF (emit-union.f), so PostgreSQL copies each nested SubPlan qual into every arm: planning visits at K = 2/4/6/8 nested levels are 121/1921/30701/491181 for the UNION and 41/173/701/2813 for the GRAPH, against 201 and 73 with OFFSET 0 on each union by hand. The UNION ALL of gate branches +GATED writes (emit-binding.f) for JOIN-TABLE (emit-table.f) and the gated triple join (emit-triple.f) is unfenced under a kept level too. A MINUS level's own unions, neither joined nor kept, are unfenced as well, so a MINUS nest can plan 2^K. A FILTER on a fenced source union's column (`WHERE t2.v2 = f.id($2)`) and a constant meet on an explicit union's column are written outside the union, so under a fence the arms lose the index condition (Index Cond (s, o) only with the condition moved inside). Acceptance: each such union under a kept level is fenced with these conditions inside its arms, planning visits linear in K, index probes kept, answers equal; tests that fail on master. Depends: none.
