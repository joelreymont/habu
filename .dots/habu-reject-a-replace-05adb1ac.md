---
title: Reject a REPLACE pattern PostgreSQL cannot compile while planning
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:38:25.834160+01:00"
---

Problem: src/lib/sparql/runtime.sql rejects a REGEX pattern PostgreSQL's compile cannot take while planning (regex_operand calls regex_limit, IMMUTABLE), but REPLACE checks regex_limit per row inside replaced (:1598-1632), so a constant REPLACE pattern within regex_pattern's 4 MiB bound that PostgreSQL's compile rejects would be rejected at a row, or not at all where no row reaches it; whether such a pattern exists is not known. Acceptance: such a pattern is shown or shown impossible; if it exists, a constant REPLACE pattern is rejected while planning as REGEX's is, held by a sparql-test case. Depends: none.
