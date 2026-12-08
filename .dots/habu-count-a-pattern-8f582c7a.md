---
title: "Count a pattern's colours as PostgreSQL does"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:46:38.126453+01:00"
---

Problem: regex_operand's token pass (src/lib/sparql/runtime.sql) counts B+2 intervals for B bracket ends and never merges intervals of one membership signature, so its colour count is an upper bound (abc with . counts 7 colours, PostgreSQL makes 5); the arc bound and the 4 MiB matcher rule built on it reject patterns PostgreSQL compiles within them (a 33,155-arc pattern, 3.2 MB measured, is counted 49,667 arcs and rejected). Acceptance: the pass counts the colours PostgreSQL makes, so rgx-handoff section 1's patterns count the model's A and none PostgreSQL compiles within a bound is rejected. Depends: habu-bound-a-regex-58eaeda3.
