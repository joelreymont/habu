---
title: Compile a thousand SUBSTR arguments in 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:31:44.792724+01:00"
---

Problem: SELECT (CONCAT(SUBSTR(?o,1), SUBSTR(?o,2), .. 1,022 of them) AS ?x) WHERE { ?s ?p ?o }, under 16,384 characters, peaks at 1,343,488 bytes, about 1.2 KB an argument, in COALESCE too (src/lib/sparql/emit-expression.f). Acceptance: at most 1 MiB, its heavy family in src/lib/sparql/emit-test.f; statements unchanged; no other family's peak up. Depends: none.
