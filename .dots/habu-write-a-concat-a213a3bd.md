---
title: "Bound a text nested in SUBSTR or a test once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.285770+01:00"
---

Problem: a CONCAT, LCASE or UCASE in an IF's test, in SUBSTR, in STR of a COALESCE of strings and other values, or in a COALESCE over a variable bound by a UNION, two OPTIONALs or a BIND has a text bound of its own (src/lib/sparql/emit-expression.f), so each level of a nest through those writes its operands three times: SQL grows threefold a level until the compile is rejected for size. Acceptance: SQL linear in the query's size for those nests; answers, errors and the text limit unchanged; no Zen corpus query slower. Depends: none.
