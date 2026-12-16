---
title: Compile any 16,384-character query within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T00:12:41.458874+01:00"
blocks:
  - habu-compile-a-union-e5203c3d
---

Problem: nearly every repeated construct costs 5 to 28 times its SQL in compile arena bytes, because each temporary string of the statement is a lasting record (src/lib/sparql/emit.f EMIT-PLAN's lasting texts, NEW-SQL in emit-plan.f): joined triples, OPTIONAL, MINUS, path steps and alternatives, sub-SELECTs, GRAPH and union branches are rejected at 1 MiB well below 16,384 characters. Acceptance: emit-test holds one 16,384-character query per repeated construct, each accepted within 1 MiB, except those whose SQL alone passes 1 MiB (SELECT * over a union binding one variable per branch, ?s ?p ?o over many sources) or whose SQL and syntax tree together leave less room than one repeated unit holds (an object list of about 2,500 comma-separated objects; about 2,000 alternatives of a starred path), which stay rejected with today's message. Depends: habu-compile-a-union-e5203c3d. Claim: unassigned.
