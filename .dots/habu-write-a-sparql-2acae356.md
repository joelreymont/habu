---
title: Write a SPARQL STR of a many-typed value once
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T21:35:55.687429+01:00"
---

Problem: src/lib/sparql/emit-expression.f STR-SPREAD+ (:611) writes an 8-arm CASE of 670 bytes at every STR of a value that can be any of eight types (Zen corpus 1627: 36 of 39 CASEs in one 36 KB expression); computed once behind a fence it planned about 2 ms faster. Acceptance: a value's STR read more than once is computed once; answers unchanged; no Zen corpus statement slower. Depends: none. Claim: unassigned.
