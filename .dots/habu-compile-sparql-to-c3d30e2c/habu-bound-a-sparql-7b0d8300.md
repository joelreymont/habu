---
title: "Bound a SPARQL compile's choices by the read limit"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T15:44:19.754437+01:00"
closed-at: "2026-11-29T16:35:39.321450+01:00"
---

Problem: src/lib/sparql/emit.f TRIPLE-ITEM, TRY-EACH and TRY-MERGED build a choice for every record a pattern fits before any read counts them; BRANCHES counts sources only when a run folds. 100 repeated `?s?p?o.` (716 characters) over a description of 100 sources of one table map 1,064,960 B, 500 map 4,734,976 B, and emit-test.f's seeded family at k=255 over 400 sources maps 1,687,552 B before its rejection. Acceptance: each of those compiles maps at most 1 MiB; accepted queries' statements unchanged. Depends: none.
