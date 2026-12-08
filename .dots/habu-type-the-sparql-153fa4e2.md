---
title: "Type the SPARQL parameter callback's OID u32"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:16:07.391860+01:00"
---

Problem: SPARQL:COMPILE, COMPILE-WITH and COMPILE-SETS (src/lib/sparql.f:128-151) and emit.f (:469, :554, :566, :576) hand the callback a parameter's pg_type OID as `[ str n -- ]`, though an OID is a u32 and PG's parameter holds one, so Zen converts with `>U32` (zen src/sparql.f:204). Acceptance: the callback is `[ str u32 -- ]` from the OID's source to the call; a callback taking `n` still fits; the sparql tests pass and Zen's src/sparql.f checks with its `>U32` removed. Depends: none. Claim: unassigned.
