---
title: Test a volatile FILTER once per solution of a scan
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.241477+01:00"
---

Problem: PostgreSQL tests a condition that reads one table's columns at that table's scan, volatile or not, so a FILTER calling RAND, UUID or STRUUID that reads one triple's variables is tested once per row of that triple, shared by every solution joining it: SELECT (COUNT(*) AS ?c) WHERE { ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() * STRLEN(?m) < 2) } counts only multiples of 12 on sparql-test's store. SPARQL tests a FILTER per solution. A FILTER that can raise for a row (a REGEX or REPLACE whose pattern PostgreSQL rejects, through the VOLATILE sparql.regex_rejected and sparql.replaced) raises the same way on rows the join would discard: `SELECT ?s WHERE { ?s t:79 ?b . ?s rdfs:label 'nope' FILTER(?b = REGEX('a', '*')) }` fails with 0A000 on sparql-test's typed store where no solution reaches the FILTER, as do its VALUES ?p { '*' }, `' *'` with flag x and REPLACE('a', '*', 'b') forms. Acceptance: such a FILTER, volatile or raising, is tested over its group's solutions, e.g. `(SELECT … OFFSET 0) AS t WHERE <test>`, which PostgreSQL neither pulls up nor pushes a volatile condition into; the count is no longer stuck to multiples; a test fails on master. Depends: d891e868.
