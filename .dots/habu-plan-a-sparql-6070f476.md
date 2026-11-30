---
title: "Plan a SPARQL OPTIONAL's union by index probes"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T12:03:41.184530+01:00"
---

Problem: sapd's catalogue query times out (over 60 s): an OPTIONAL whose group holds a union of several description sources compiles to a derived table that does not depend on the outer row, its union hoisted AS MATERIALIZED (src/lib/sparql/emit.f DISTRIBUTED? and UNION-SQL), so PostgreSQL rescans it per outer row when it estimates one. Acceptance: that query plans by index probes or a hash, well under 1 s, with or without Zen's base clause, its answers unchanged; an emit-test case shows the meet inside each branch. Depends: none.
