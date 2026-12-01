---
title: "Plan a SPARQL OPTIONAL's union by index probes"
status: open
priority: 2
issue-type: task
blocks:
  - habu-join-a-sparql-5a2ec26f
created-at: "2026-11-30T12:03:41.184530+01:00"
---

Problem: sapd's catalogue query times out (over 60 s): an OPTIONAL whose group holds a union of several description sources compiles to a derived table that does not depend on the outer row, its union hoisted AS MATERIALIZED (src/lib/sparql/emit.f DISTRIBUTED? and UNION-SQL), so PostgreSQL rescans it per outer row when it estimates one. Acceptance: that query plans by index probes or a hash, well under 1 s, with or without Zen's base clause, its answers unchanged, and the large tenders query no slower: a source's `rows` (Joel 2026-11-30: `"rows": {"from": F, "where": c}`, F one table PostgreSQL flattens, c its true/false column for the source's rows) lets a union whose sources all give it read one plain table per branch with no WHERE, so PostgreSQL chooses probe or hash; Zen's description gives `rows` on its node, type and fact sources; an emit-test case shows the form. Depends: 5a2ec26f.
