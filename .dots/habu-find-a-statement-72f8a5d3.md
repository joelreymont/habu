---
title: "Find a statement's CTE reads by its rope"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T23:58:43.378183+01:00"
---

Problem: EMIT (src/lib/sparql/emit.f) writes the statement once to lex which CTEs it reads (MARK-READS, READ-STATEMENT), then writes it again: 5-10% of a Zen compile. Acceptance: each rel records the CTEs its text names, the statement is written once, and every accepted statement is byte-identical. Depends: none.
