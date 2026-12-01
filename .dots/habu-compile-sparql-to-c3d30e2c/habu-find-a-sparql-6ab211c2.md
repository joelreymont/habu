---
title: Find a SPARQL variable without copying its name
status: closed
priority: 2
issue-type: task
created-at: "2026-12-01T08:05:49.623383+01:00"
closed-at: "2026-12-01T08:21:32.928320+01:00"
---

Problem: src/lib/sparql/emit.f VAR, FOUND-VAR, SAME-NODE? and CONJUNCT-IN build a blank node's name (VAR-NAME JOIN$s `_:label` into the syntax arena) on every lookup, so each build of a pattern copies it again: `SELECT * WHERE{_:<1000-character label> ?p ?o}` over 400 sources peaks at 1,507,328 B, past the 1 MiB every compile of a query up to 16,384 characters maps. Acceptance: a lookup allocates nothing; that query peaks at what the same query with a variable does; statements unchanged; an emit-test sweep family of blank nodes stays within 1 MiB. Depends: none.
