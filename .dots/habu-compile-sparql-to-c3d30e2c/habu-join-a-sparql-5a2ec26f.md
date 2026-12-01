---
title: Join a SPARQL OPTIONAL after the slice it does not change
status: closed
priority: 2
issue-type: task
created-at: "2026-12-01T08:17:49.099722+01:00"
closed-at: "2026-12-01T10:08:42.868603+01:00"
---

Problem: a query's OPTIONAL is joined before ORDER BY and LIMIT even when it binds only variables the ordering, filters and later patterns never read. sapd's catalogue query (OPTIONAL { ?fact id:vetting ?vetting } ... ORDER BY ?id LIMIT 500) computes vetting for all 7,519 rows, 428 of its 562 ms, to keep 500. Acceptance: an OPTIONAL that adds at most one row per solution and whose variables only the projection reads joins after the slice; the catalogue query calls the vetting function for at most 500 rows; every SPARQL test's results unchanged. Depends: none. Claim: unassigned.
