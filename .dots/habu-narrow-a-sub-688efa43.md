---
title: Narrow a sub-select by its outer type
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.197491+01:00"
---

Problem: a subquery is narrowed alone (src/lib/sparql/emit-narrow.f NARROW), so a type or kind its shared variable has outside is not tested inside: Zen corpus query 1627 builds 15,392 fact rows where 7,792 are joined. Acceptance: a test the outer pattern makes on a variable a sub-select projects is applied inside it wherever that cannot change the answer (no LIMIT, OFFSET or aggregate over more than the variable); answers unchanged. Depends: none.
