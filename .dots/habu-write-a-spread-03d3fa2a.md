---
title: "Write a spread's text once per call"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:00:36.507725+01:00"
blocks:
  - habu-write-a-concat-a213a3bd
---

Problem: STR of a variable read from several columns writes every column's text each time (src/lib/sparql/emit-expression.f STR-SPREAD+): CONCAT of 2,000 STR(?o) over `?s <zen:text> ?o` on test/sparql/wide-store.json writes 3.67 MB of SQL and maps 10,944,512 bytes. Acceptance: a spread's text a statement reads more than once is written once, or its SQL grows by a name per use; such a query of at most 16,384 characters compiles in at most 1 MiB; answers unchanged; no Zen corpus query slower. Depends: a213a3bd.
