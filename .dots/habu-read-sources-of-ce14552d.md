---
title: Read sources of one table in one SPARQL scan
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:13:49.964412+01:00"
---

Problem: SPARQL emits one UNION branch per source, so sources reading one table are planned and scanned once each. On Zen's test/fixtures/sized.sql (base sized-a): SELECT * WHERE { <urn:zen:F> ?p ?o } for a fact F plans its 11 fact-column branches at 0.3-0.4 ms each, each planning knowledge.sparql_fact twice; and SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o } scans the quad table about five times (choice, direct, fact, vetting and the evidence recheck, about 30 ms each) and computes 12 counts per fact row, 8 of them plain count(*). Acceptance: sources one store description says read one table are planned and scanned once per query, measured on those two queries, with every answer unchanged. Depends: none.
