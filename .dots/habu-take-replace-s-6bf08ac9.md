---
title: "Take REPLACE's per-row subtransaction out"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.875513+01:00"
---

Problem: sparql.replaced (src/lib/sparql/runtime.sql:1588) opens an EXCEPTION block (:1607, invalid_regular_expression) on every row, a subtransaction per row, though replace_operand (:1617) already trial-compiles the pattern with and without captures (:1639-1641); probe /tmp/carl-rpw/probe2.sql on spark. Acceptance: no subtransaction per row; answers, SQLSTATEs and messages of sparql-test's REPLACE cases unchanged; rows per ms before and after. Depends: none.
