---
title: "Flag a SPARQL query's calls in one walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.589533+01:00"
---

Problem: src/lib/sparql/parse.f PARSE-IN walks the parsed query three times (QUERY-SCOPE, then FLAG-CALLS twice), 34% of a 240-BIND parse. Acceptance: both flags are set in one walk, parse measured lower, SQL byte-identical. Depends: none.
