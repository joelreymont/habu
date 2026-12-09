---
title: "Meet a bound variable inside a union's branches"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T04:03:15.165195+01:00"
---

Problem: a union of sources joined to a variable an earlier table binds meets it in the WHERE (src/lib/sparql/emit-union.f UNION-SQL), so PostgreSQL finds no index path into branches that hold their own tests: a flat EXISTS chain over a predicate read from two tables, on data with about 3 out-edges a node, runs k=8 8,368 ms against 85 ms nested (master writes the hand-flattened chain alike). Acceptance: such a chain uses an index on the bound column at every level and runs no slower than the nested form, measured at k=8 and 69; answers equal; no Zen corpus statement slower. Depends: none.
