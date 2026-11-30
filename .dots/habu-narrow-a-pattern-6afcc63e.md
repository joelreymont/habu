---
title: Narrow a pattern by the terms VALUES or BIND fix
status: active
priority: 2
issue-type: task
created-at: "2026-11-30T07:51:23.070058+01:00"
---

Problem: src/lib/sparql/emit.f NARROW (:3085) narrows a triple's candidate sources only by constants written in it; a variable a joined VALUES (its column GENERIC, DATA-COLUMNS :4432) or a BIND of a constant fixes keeps every candidate, so Zen's query e's ?s a ?kind keeps the fact source's rdf:Statement branch and compiles to a union over a materialized CTE that PostgreSQL rescans per row (321-9,945 ms; Zen dot zen-plan-a-sparql-35c2273e). Acceptance: a VALUES or BIND input narrows the group's candidates as the same constant written in the pattern does, with every SPARQL test's answers unchanged. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/sq-narrow.
