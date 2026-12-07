---
title: "Write a CONCAT's text once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.285770+01:00"
---

Problem: src/lib/sparql/emit-expression.f TEXT+ writes each CONCAT three times (its length test, its plain form, its generic form), multiplied by every IF it nests in: one column of Zen corpus query 1627 is 30 KB of SQL and half the statement's planning time. Acceptance: a CONCAT's arguments are written once, SQL linear in the query's size for nested IF and CONCAT; answers, errors and the text limit unchanged. Depends: none.
