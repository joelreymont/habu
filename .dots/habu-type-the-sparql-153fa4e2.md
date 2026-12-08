---
title: "Hand back SPARQL's parameters as PostgreSQL records"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:16:07.391860+01:00"
---

Problem: SPARQL:COMPILE and COMPILE-SETS (src/lib/sparql.f:128-151, src/lib/sparql/emit.f EMIT) run a caller's quotation `[ str n -- ]` once per `$k` with the parameter's text, valid only during the call, and its pg_type OID typed `n` though an OID is a u32. Zen's one caller (zen src/sparql.f COMPILED+) copies the text into its arena and pushes a PG:parameter, converting with `>U32`. Acceptance: the caller passes a `^VEC:vector<PG:parameter>` and SPARQL pushes one record per `$k` in order, its text in the vector's allocator; PG's parameter record loads without the PostgreSQL client; the sparql and pg tests pass; Zen calls COMPILE with its parameter vector and has no COMPILED+. Depends: none. Claim: unassigned.
