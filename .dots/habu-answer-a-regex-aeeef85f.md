---
title: Answer a REGEX a one-row VALUES makes constant
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:37:08.244923+01:00"
---

Problem: a COALESCE arm never taken that reads a BIND of IF(REGEX(?x, ?x2), ...) fails the statement with 0A000 from sparql.regex (src/lib/sparql/runtime.sql:832-878) when VALUES gives ?x2 one row such as '*', typed and untyped alike; with two rows it answers. Acceptance: such a query answers as SPARQL says, on one row as on two, held by a test; the cause measured. Depends: none.
