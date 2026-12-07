---
title: Let HAVING EXISTS read a computed group key
status: open
priority: 1
issue-type: task
created-at: "2026-12-07T16:59:03.151899+01:00"
---

Problem: HAVING(EXISTS { ... ?k }) where ?k is a computed GROUP BY key fails with SQLSTATE 42803: HAVING-SQL (src/lib/sparql/emit-aggregate.f) writes the key's expression inside the EXISTS sub-select of the grouped query, where PostgreSQL matches only plain columns with GROUP BY. SELECT ?k (COUNT(?s) AS ?n) WHERE { ?s rdfs:label ?l } GROUP BY (SUBSTR(?l,1,2) AS ?k) HAVING(EXISTS { ?z id:key ?k }) shows it, and so does GROUP BY ?k of a BIND. Acceptance: both answer, with result cases in src/lib/sparql-test.f that fail today; statements without such a HAVING unchanged. Depends: none.
