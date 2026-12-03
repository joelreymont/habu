---
title: "Keep a slot's key through a derived table"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T00:59:51.465190+01:00"
closed-at: "2026-12-03T10:42:30.599536+01:00"
---

Problem: a binding read through a derived table loses its key: SET-COLUMN (src/lib/sparql/emit-table.f) sets its SQL with SET-SQL, whose UNKEYED drops BINDING-KEY. So a GROUP BY variable bound inside a one-triple OPTIONAL (`{ ?x ?p2 ?y OPTIONAL { ?y ?p ?o } } GROUP BY ?p`, joined as `LEFT JOIN (SELECT … t1.p AS v3 …) AS t3`) groups on the value column, and a key with a `value` f (Zen's predicate label) computes the value per row instead of once per group. Acceptance: such a GROUP BY groups on the key column and calls f once per group; answers equal. Depends: none. Claim: unassigned.
