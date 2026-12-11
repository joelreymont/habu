---
title: "Emit a FILTER's test once per compile"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.318547+01:00"
---

Problem: on q953 each FILTER test (isIRI, isNumeric, datatype) is written once per part of ?value's spread (about 9 parts, as the SQL needs) but about 3 times per compile, so NATIVE-ARGUMENT (src/lib/sparql/emit-expression.f:400) and its readers run 90 times on 3 call nodes (hunt rd5: 30-41 PART@ calls per distinct); which emission passes repeat the test is not known. Acceptance: the passes that write a FILTER's test named; each test written once per compile where its text cannot differ between passes; statements identical; no case's compile instructions up. Depends: none.
