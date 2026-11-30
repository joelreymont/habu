---
title: "Compare SPARQL xsd:time values"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T12:03:41.587478+01:00"
---

Problem: Zen answers a time of day as an xsd:time term; FILTER (?t >= "07:00:00"^^xsd:time) returns no row, since sparql.compare has no xsd:time case and no native class covers a time column. Acceptance: xsd:time compares, equals and orders as its instant on 1972-12-31, 24:00:00 after 23:59:59; a time column compares natively against UTC literals, alike with the generic call, shown end to end in sparql-test.f. Depends: none.
