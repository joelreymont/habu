---
title: "Free a projection's spreads no late join reads"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:20:46.982537+01:00"
---

Problem: SELECT-SQL (src/lib/sparql/emit.f) relabels the projection's bindings onto its derived table (RELABEL, src/lib/sparql/emit-table.f), and SET-PARTS (src/lib/sparql/emit-binding.f) stores each spread binding's COLUMN-SPREAD in the binding. After that, +OBJECT reads only BINDING-SQL and the shape; the stored spread is read again only when a late OPTIONAL joins (SELECT-SQL's late items). On emit-test's HEAVY-OPT-NESTED-SUM (k=4164, peak 1,015,808) those spreads hold 50,096 bytes at the peak with no late item, in the plan's allocator until the statement ends. Acceptance: with no late item, no spread the write does not read is held at that reproducer's peak; every emit-test compile's SQL unchanged; no heavy family's peak rises. Depends: a5ddb133. Claim: unassigned.
