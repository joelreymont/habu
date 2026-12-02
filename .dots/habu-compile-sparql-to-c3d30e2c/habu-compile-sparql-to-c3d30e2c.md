---
title: "Compile SPARQL to PostgreSQL for Zen's query tool"
status: open
priority: 2
issue-type: task
created-at: "2026-11-24T21:32:20.084615+01:00"
---

Problem: Joel 2026-11-24: replace Zen's ad hoc SQL interface to ChatGPT with SPARQL; make it rock-solid, efficient, tightly written and working. Acceptance: Zen's query tool answers through SPARQL:COMPILE on the installed Habu. On Zen's sized fixture (test/fixtures/sized.sql: 531,000 quads, 50,000 machines, base sized-a reading two bases), planning plus execution: `<urn:zen:N> ?p ?o` <= 20 ms (planning <= 10 ms); docs/sparql.md's example (4 patterns, 3 OPTIONAL, LIMIT 100) <= 100 ms; two joined patterns LIMIT 100 <= 50 ms; COUNT(*) over all facts <= 500 ms; `?m rdfs:label "Machine 5" . ?m ?p ?o` <= 50 ms; OPTIONAL, UNION, MINUS and FILTER NOT EXISTS over a 5,000-row left side each <= 250 ms; `p+` and `p*` from a bound end reaching 1,000 nodes <= 100 ms; `?f rdf:object 100` returns the stored 100 <= 50 ms; every query's rows equal a hand-written SQL statement's; a base that does not read the fixture returns nothing. Every vendored W3C case returns its expected result or rejection; one rejection test per rejection rule asserts its text. Every compile of a query up to 16,384 characters, rejected ones included, maps at most 1 MiB (ARENA:PEAK) (Joel: "we should be using 1mb max here"). Depends: none.
