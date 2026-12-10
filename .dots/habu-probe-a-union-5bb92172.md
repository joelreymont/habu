---
title: Probe a union an EXISTS joins to a sibling
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T12:31:16.502472+01:00"
---

Problem: in an EXISTS PostgreSQL keeps as a SubPlan, a group union joined to a sibling pattern on a variable the outer row does not bind has its arms scanned for each outer row. PostgreSQL flattens a UNION ALL only where no arm has a WHERE (is_safe_append_member, prepjointree.c), and every arm has one, so the join condition stays above the scans and no index probe exists to choose. GROUP-UNION-STEP (src/lib/sparql/emit-fold.f) joins through JOIN-TABLE, which puts nothing inside the union; UNION-SQL (emit-union.f) puts a kept level's join inside a source union's arms. FILTER (EXISTS { ?o0 <urn:a> ?m . { ?m <urn:a> ?o1 } UNION { ?o1 <urn:b> ?m } } || ?o0 = <urn:n:1>) reads 5.3M rows over 5,999 outer rows, 18,018 with the condition inside, and two nested levels pass 20 s; on a Zen store a query over 5 lots reads 16.6M rows in 15 s, 828 with it inside. Acceptance: such a level's rows read grow with the sibling's matches, not with the arms' tables, to three nested levels; answers equal; no Zen corpus statement slower; a test fails on today's SQL. Depends: habu-fence-every-union-7489f428, whose change writes the same unions.
