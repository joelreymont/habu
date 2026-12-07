---
title: "Join an evaluated BIND's column without a lateral"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:54:51.511389+01:00"
---

Problem: once an OPTIONAL group with BINDs joins as it is (LATERAL-BINDS, LATERAL-PICKS, src/lib/sparql/emit-item.f), a BIND whose value +ALIAS (emit-alias.f) already made a column of the group's FROM, a lateral's or a volatile run's CTE's, still gets a lateral that only renames it: OPTIONAL { ?s <urn:p> ?o BIND(REPLACE(?o, "a", "b") AS ?r) } writes ... AS t6 CROSS JOIN LATERAL (SELECT t6.v4 AS v4) AS t7, about 35 bytes and an alias per evaluated BIND (REPLACE, STRUUID, a value past MOST-COPIED); the column is already NULL on the rows the LEFT JOIN extends. Acceptance: such a BIND is read as the FROM's column with no lateral, answers unchanged. Depends: none. Claim: unassigned.
