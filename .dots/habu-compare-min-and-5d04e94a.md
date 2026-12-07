---
title: Compare MIN and MAX with case-converted text
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:14:15.131135+01:00"
---

Problem: an = of a subquery's MIN or MAX of strings and another's LCASE or UCASE fails with SQLSTATE 42P22, as in ASK { t:2 t:60 ?x . { SELECT (MAX(?q4) AS ?g) { t:3 t:60 ?q4 } } { SELECT (LCASE(?q5) AS ?l) { t:3 t:60 ?q5 } } FILTER(?g = ?l) } on sparql-test's typed store: max's column carries COLLATE "C" (src/lib/sparql/emit-aggregate.f EXTREME-SQL) and lower's "pg_unicode_fast" (emit-expression.f). Acceptance: every two computed or stored texts that meet in a comparison, a join, a merged column, DISTINCT, GROUP BY or ORDER BY answer as the untyped store does; an index on a stored text column serves what it serves today. Depends: none.
