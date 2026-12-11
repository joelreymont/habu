---
title: "Find a query's info node without a read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:53:53.701077+01:00"
---

Problem: QUERY-INFO (src/lib/sparql/syntax.f:662) reads a link NEW-QUERY (:664) writes, though NEW-QUERY, the only maker of queries, adds the info node right after the query; every QUERY-AGGREGATES, QUERY-NAMES and QUERY-VALUES@ call reads it again (5-23 PART@ calls per distinct, hunt rd7). Acceptance: QUERY-INFO is the query's index plus one, NEW-QUERY writes no link and the query layout's unused value slot goes; statements identical; no case's instructions up. Depends: none.
